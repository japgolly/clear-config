package japgolly.clearconfig

import cats.Applicative
import com.typesafe.config._
import java.io.File
import java.net.URL
import java.util.Properties
import scala.annotation.tailrec
import scala.jdk.CollectionConverters._
import scala.util.control.NonFatal

object Hocon {

  private val AllowUnresolved =
    ConfigResolveOptions.defaults().setAllowUnresolved(true)

  private val ProbeKey =
    "__clearconfig_hocon_probe__"

  /** [[ConfigDef]] for system properties read in [[load()]]. */
  def loadConfigDef: ConfigDef[Unit] =
    ConfigDef.external(
      "config.resource",
      "config.file",
      "config.url",
    )

  /** This is similar behaviour to [[ConfigFactory.load()]]. */
  def load[F[_]]()(implicit F: Applicative[F]): ConfigSources[F] = {
    val resProp  = sys.props.get("config.resource")
    val fileProp = sys.props.get("config.file")
    val urlProp  = sys.props.get("config.url")
    val setProps = List(
      resProp.map(v => s"config.resource='$v'"),
      fileProp.map(v => s"config.file='$v'"),
      urlProp.map(v => s"config.url='$v'"),
    ).flatten

    val main: Seq[(ConfigSourceName, () => Config)] =
      if (setProps.size > 1) {
        val msg = s"More than one HOCON config override property is set: ${setProps.mkString(", ")}."
        Seq(ConfigSourceName("HOCON") -> (() => throw new IllegalStateException(msg)))
      } else
        resProp.map { r =>
          val name = normaliseResourceName(r)
          val opts = ConfigParseOptions.defaults().setAllowMissing(false)
          Seq(ConfigSourceName(name) -> (() => ConfigFactory.parseResources(name, opts)))
        }
          .orElse(fileProp.map { f =>
            val file = new File(f)
            val opts = ConfigParseOptions.defaults().setAllowMissing(false)
            Seq(ConfigSourceName(file.getName) -> (() => ConfigFactory.parseFile(file, opts)))
          })
          .orElse(urlProp.map { u =>
            try {
              val url  = new URL(u)
              val opts = ConfigParseOptions.defaults().setAllowMissing(false)
              Seq(sourceName(url) -> (() => ConfigFactory.parseURL(url, opts)))
            } catch {
              case NonFatal(e) =>
                Seq(ConfigSourceName(u) -> (() => throw e))
            }
          })
          .getOrElse(defaultAppLayers())

    val layers = main :+ (ConfigSourceName("reference.conf") -> (() => ConfigFactory.parseResources("reference.conf")))
    resolveLayers[F](ConfigSource.system[F], () => systemPropertiesConfig(), layers)
  }

  private[clearconfig] def defaultAppLayers(baseName: String = "application"): Seq[(ConfigSourceName, () => Config)] = {
    var app = Seq.empty[(ConfigSourceName, () => Config)]
    for (ext <- List("conf", "json", "properties")) {
      val filename = s"$baseName.$ext"
      try {
        val config = ConfigFactory.parseResources(filename)
        if (!config.root.entrySet.isEmpty) {
          app :+= (ConfigSourceName(filename) -> (() => config))
        }
      } catch {
        case NonFatal(e) =>
          app :+= (ConfigSourceName(filename) -> (() => throw e))
      }
    }
    if (app.isEmpty) {
      // No resources found — show an empty blah.conf
      val default = s"$baseName.conf"
      Seq(ConfigSourceName(default) -> (() => ConfigFactory.parseResources(default)))
    } else
      app
  }

  private def systemPropertiesConfig(): Config = {
    val src  = System.getProperties
    val copy = new Properties
    src.synchronized {
      for (e <- src.entrySet.asScala) {
        // This is what Typesafe config does
        if (!e.getKey.toString.startsWith("java.version.")) {
          copy.put(e.getKey, e.getValue)
          ()
        }
      }
    }
    ConfigFactory.parseProperties(copy)
  }

  private[clearconfig] def resolveLayers[F[_]](
    systemSource: ConfigSource[F],
    systemConfig: () => Config,
    layers: Seq[(ConfigSourceName, () => Config)],
  )(implicit F: Applicative[F]): ConfigSources[F] = {
    val parsedSystem: Either[String, Config] =
      try Right(systemConfig())
      catch { case NonFatal(e) => Left(errorMessage(e)) }

    val parsedLayers: Vector[(ConfigSourceName, Either[String, Config])] =
      layers.iterator.map { case (name, mkConfig) =>
        val res =
          try Right(mkConfig())
          catch { case NonFatal(e) => Left(errorMessage(e)) }
        (name, res)
      }.toVector

    val allValid: Vector[Config] =
      parsedSystem.toOption.toVector ++ parsedLayers.collect { case (_, Right(c)) => c }

    val mergedResult: Either[String, Config] =
      try Right(allValid.foldRight(ConfigFactory.empty())(_.withFallback(_)).resolve(AllowUnresolved))
      catch { case NonFatal(e) => Left(errorMessage(e)) }

    val mergedClean: Config =
      mergedResult.fold(_ => ConfigFactory.empty(), r => stripUnresolved(r.root).toConfig)

    val mergedMap: Map[String, Option[String]] =
      configToMap(mergedClean)

    var higherKeys: Set[String] =
      parsedSystem.toOption.map(configToMap(_).keySet).getOrElse(Set.empty)

    val resolvedLayers: Vector[(ConfigSourceName, Either[String, ConfigStore[F]])] =
      parsedLayers.zipWithIndex.map { case ((name, parsed), idx) =>
        val result: Either[String, ConfigStore[F]] =
          parsed.flatMap { layerCfg =>
            try {
              val layerPaths                         = collectPaths(layerCfg)
              val layerWithMerged                    = layerCfg.withFallback(mergedClean).resolve()
              val (layerWithMergedMap, layerAllDeps) = collectLeafValuesAndDeps(layerCfg.root, layerWithMerged, layerPaths)
              val layerKeys                          = layerWithMergedMap.keySet

              val shadowedKeys = layerKeys & higherKeys
              val selfMap: Map[String, Option[String]] =
                if (shadowedKeys.isEmpty)
                  Map.empty
                else {
                  val lowerConfigs = layerCfg +: parsedLayers.drop(idx + 1).collect { case (_, Right(c)) => c }
                  val lowerMerged  = lowerConfigs.foldRight(ConfigFactory.empty())(_.withFallback(_))
                  try configToMap(lowerMerged.resolve(AllowUnresolved))
                  catch { case NonFatal(_) => Map.empty }
                }

              val layerMap: Map[String, Option[String]] =
                layerKeys.iterator.flatMap { k =>
                  val v =
                    if (higherKeys.contains(k))
                      selfMap.get(k).orElse(layerWithMergedMap.get(k))
                    else
                      mergedMap.get(k).orElse(layerWithMergedMap.get(k))
                  v.map(k -> _)
                }.toMap

              val layerDeps: Map[String, Set[String]] =
                layerAllDeps.iterator.filter { case (k, _) => !higherKeys.contains(k) }.toMap

              higherKeys ++= layerKeys
              Right(ConfigStore.ofOptionMap[F](layerMap, layerDeps))
            } catch {
              case NonFatal(e) => Left(errorMessage(e))
            }
          }
        (name, result)
      }

    val finalLayers: Vector[(ConfigSourceName, Either[String, ConfigStore[F]])] =
      mergedResult match {
        case Left(err) if resolvedLayers.nonEmpty && resolvedLayers.forall(_._2.isRight) =>
          resolvedLayers.updated(0, (resolvedLayers(0)._1, Left(err)))
        case _ =>
          resolvedLayers
      }

    val fileSources: Vector[ConfigSource[F]] =
      finalLayers.map { case (name, res) => ConfigSource(name, F.point(res)) }

    val all = systemSource +: fileSources
    ConfigSources.highToLowPri(all: _*)
  }

  private def stripUnresolved(obj: ConfigObject): ConfigObject = {
    val entries =
      try obj.entrySet.asScala
      catch { case _: ConfigException.NotResolved => return ConfigFactory.empty().root }

    var res = ConfigFactory.empty().root
    for (e <- entries) {
      val cleaned: Option[ConfigValue] = e.getValue match {
        case child: ConfigObject =>
          val c = stripUnresolved(child)
          if (c.isEmpty) None else Some(c)
        case v =>
          try {
            v.unwrapped
            Some(v)
          } catch {
            case _: ConfigException.NotResolved => None
          }
      }
      cleaned.foreach(v => res = res.withValue(e.getKey, v))
    }
    res
  }

  private def collectPaths(root: Config): Vector[Vector[String]] = {
    val b = Vector.newBuilder[Vector[String]]

    def visitObject(path: Vector[String], obj: ConfigObject): Unit = {
      val entries =
        try obj.entrySet.asScala
        catch {
          case _: ConfigException.NotResolved =>
            if (path.nonEmpty) {
              b += path
              ()
            }
            return
        }
      for (e <- entries) {
        val nextPath = path :+ e.getKey
        e.getValue match {
          case child: ConfigObject => visitObject(nextPath, child)
          case _ =>
            b += nextPath
            ()
        }
      }
    }

    visitObject(Vector.empty, root.root)
    b.result()
  }

  private def lookupPath(root: ConfigObject, path: Vector[String]): Option[ConfigValue] = {
    @tailrec
    def go(obj: ConfigObject, idx: Int): Option[ConfigValue] = {
      val v = obj.get(path(idx))
      if (v == null)
        None
      else if (idx == path.length - 1)
        Some(v)
      else
        v match {
          case child: ConfigObject => go(child, idx + 1)
          case _                   => None
        }
    }
    if (path.isEmpty) None else go(root, 0)
  }

  private def isResolved(value: ConfigValue): Boolean =
    try {
      value match {
        case obj: ConfigObject => obj.entrySet; ()
        case _                 => value.unwrapped; ()
      }
      true
    } catch {
      case _: ConfigException.NotResolved => false
    }

  private def resolveOwnPath(
    layerRoot: ConfigObject,
    layerWithMerged: Config,
    path: Vector[String],
  ): Option[ConfigValue] =
    lookupPath(layerRoot, path).flatMap { rawVal =>
      if (isResolved(rawVal))
        Some(rawVal)
      else {
        val fallback = layerWithMerged.root.withoutKey(ProbeKey).toConfig
        val probed   = ConfigFactory.empty().root.withValue(ProbeKey, rawVal).toConfig.withFallback(fallback).resolve()
        Option(probed.root.get(ProbeKey))
      }
    }

  private def referencedPaths(rawVal: ConfigValue): Set[String] = {
    val refs = Set.newBuilder[String]
    val spy  = new ConfigResolver {
      override def lookup(refPath: String): ConfigValue = {
        refs += refPath
        null
      }
      override def withFallback(fallback: ConfigResolver): ConfigResolver = this
    }
    val opts = ConfigResolveOptions.defaults()
      .setUseSystemEnvironment(false)
      .setAllowUnresolved(true)
      .appendResolver(spy)
    try {
      ConfigFactory.empty().root.withValue(ProbeKey, rawVal).toConfig.resolve(opts)
      ()
    } catch {
      case NonFatal(_) => ()
    }
    refs.result()
  }

  private def collectLeafValuesAndDeps(
    layerRoot: ConfigObject,
    layerWithMerged: Config,
    paths: Vector[Vector[String]],
  ): (Map[String, Option[String]], Map[String, Set[String]]) = {
    val valuesB = Map.newBuilder[String, Option[String]]
    var depsMap = Map.empty[String, Set[String]]

    def addDep(from: String, to: String): Unit =
      if (to != from)
        depsMap = depsMap.updated(from, depsMap.getOrElse(from, Set.empty) + to)

    def collectLeaves(relPath: Vector[String], value: ConfigValue, out: scala.collection.mutable.Builder[(Vector[String], ConfigValue), Vector[(Vector[String], ConfigValue)]]): Unit =
      value match {
        case obj: ConfigObject =>
          for (e <- obj.entrySet.asScala)
            collectLeaves(relPath :+ e.getKey, e.getValue, out)
        case _ =>
          out += ((relPath, value))
          ()
      }

    def leafOption(value: ConfigValue): Option[String] =
      if (value.valueType == ConfigValueType.NULL)
        None
      else
        Option(value.unwrapped).map("" + _)

    for (path <- paths) {
      val prefix = path.mkString(".")
      val rawOpt = lookupPath(layerRoot, path)
      val refs: Set[String] = rawOpt match {
        case Some(rawVal) if !isResolved(rawVal) => referencedPaths(rawVal)
        case _                                   => Set.empty
      }

      resolveOwnPath(layerRoot, layerWithMerged, path).foreach {
        case obj: ConfigObject =>
          val leavesB = Vector.newBuilder[(Vector[String], ConfigValue)]
          collectLeaves(Vector.empty, obj, leavesB)
          val leaves = leavesB.result()

          for ((relPath, leafVal) <- leaves) {
            val leafKey = s"$prefix.${relPath.mkString(".")}"
            valuesB += ((leafKey, leafOption(leafVal)))
            ()
          }

          if (refs.nonEmpty) {
            var inheritedLeafKeys = Set.empty[String]
            var nonObjRefs        = Vector.empty[(String, Option[ConfigValue])]

            for (ref <- refs) {
              val refSegs = ConfigUtil.splitPath(ref).asScala.toVector
              val refKey  = refSegs.mkString(".")
              lookupPath(layerWithMerged.root, refSegs) match {
                case Some(refObj: ConfigObject) =>
                  for ((relPath, leafVal) <- leaves) {
                    lookupPath(refObj, relPath).foreach { refLeafVal =>
                      if (leafVal eq refLeafVal) {
                        val leafKey    = s"$prefix.${relPath.mkString(".")}"
                        val refLeafKey = s"$refKey.${relPath.mkString(".")}"
                        addDep(leafKey, refLeafKey)
                        inheritedLeafKeys += leafKey
                      }
                    }
                  }
                case other =>
                  nonObjRefs :+= ((refKey, other))
              }
            }

            if (nonObjRefs.nonEmpty) {
              val allLeafKeys = leaves.map { case (relPath, _) => s"$prefix.${relPath.mkString(".")}" }
              val localLeafKeys = allLeafKeys.filterNot(inheritedLeafKeys.contains)
              val fallbackTargets = if (localLeafKeys.nonEmpty) localLeafKeys else allLeafKeys
              for ((refKey, refValOpt) <- nonObjRefs) {
                val exactMatches = refValOpt.toVector.flatMap { refVal =>
                  leaves.collect {
                    case (relPath, leafVal) if leafVal eq refVal => s"$prefix.${relPath.mkString(".")}"
                  }
                }
                val targets = if (exactMatches.nonEmpty) exactMatches else fallbackTargets
                targets.foreach(addDep(_, refKey))
              }
            }
          }

        case leafVal =>
          valuesB += ((prefix, leafOption(leafVal)))
          ()
          for (ref <- refs) {
            val refKey = ConfigUtil.splitPath(ref).asScala.mkString(".")
            addDep(prefix, refKey)
          }
      }
    }

    (valuesB.result(), depsMap)
  }

  private[clearconfig] def sourceName(url: URL): ConfigSourceName = {
    val path = Option(url.getPath).getOrElse("")
    val last = path.split('/').lastOption.filter(_.nonEmpty)
    val name = last.orElse(Option(url.getHost).filter(_.nonEmpty)).getOrElse(url.toString)
    ConfigSourceName(name)
  }

  def url[F[_]](url: String, optional: Boolean)(implicit F: Applicative[F]): ConfigSource[F] =
    try
      this.url(new URL(url), optional)
    catch {
      case NonFatal(e) =>
        ConfigSource(ConfigSourceName(url), F.point(Left(errorMessage(e))))
    }

  def url[F[_]](url: URL, optional: Boolean)(implicit F: Applicative[F]): ConfigSource[F] = {
    val opts = ConfigParseOptions.defaults().setAllowMissing(optional)
    wrap(sourceName(url), ConfigFactory.parseURL(url, opts))
  }

  def file[F[_]](filename: String, optional: Boolean)(implicit F: Applicative[F]): ConfigSource[F] =
    this.file(new File(filename), optional)

  def file[F[_]](file: File, optional: Boolean)(implicit F: Applicative[F]): ConfigSource[F] = {
    val name = ConfigSourceName(file.getName)
    val opts = ConfigParseOptions.defaults().setAllowMissing(optional)
    wrap(name, ConfigFactory.parseFile(file, opts))
  }

  private def normaliseResourceName(filename: String): String =
    filename.replaceFirst("^/+", "")

  def resource[F[_]](filename: String, optional: Boolean)(implicit F: Applicative[F]): ConfigSource[F] = {
    val name = normaliseResourceName(filename)
    val opts = ConfigParseOptions.defaults().setAllowMissing(optional)
    wrap(ConfigSourceName(name), ConfigFactory.parseResources(name, opts))
  }

  def wrap[F[_]](name: ConfigSourceName, config: => Config)(implicit F: Applicative[F]): ConfigSource[F] = {
    val prepare: F[Either[String, ConfigStore[F]]] = F.point {
      try {
        val rawCfg   = config
        val resolved = rawCfg.resolve()
        val (_, deps) = collectLeafValuesAndDeps(rawCfg.root, resolved, collectPaths(rawCfg))
        Right(ConfigStore.ofOptionMap[F](configToMap(resolved), deps))
      } catch {
        case NonFatal(e) => Left(errorMessage(e))
      }
    }
    ConfigSource(name, prepare)
  }

  private def errorMessage(e: Throwable): String =
    Option(e.getMessage).getOrElse(e.toString)

  private def configToMap(root: Config): Map[String, Option[String]] = {
    val b = Map.newBuilder[String, Option[String]]

    def visitObject(prefix: String, obj: ConfigObject): Unit = {
      val entries =
        try
          obj.entrySet.asScala
        catch {
          case _: ConfigException.NotResolved => return
        }
      for (e <- entries) {
        val key = if (prefix.isEmpty) e.getKey else s"$prefix.${e.getKey}"
        visitValue(key, e.getValue)
      }
    }

    def visitValue(key: String, value: ConfigValue): Unit =
      value match {
        case obj: ConfigObject =>
          visitObject(key, obj)
        case _ if value.valueType == ConfigValueType.NULL =>
          b += ((key, None))
          ()
        case _ =>
          try {
            b += ((key, Option(value.unwrapped).map("" + _)))
            ()
          } catch {
            case _: ConfigException.NotResolved => ()
          }
      }

    visitObject("", root.root)
    b.result()
  }
}
