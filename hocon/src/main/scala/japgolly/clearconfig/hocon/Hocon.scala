package japgolly.clearconfig.hocon

import cats.Applicative
import com.typesafe.config.{Config, ConfigFactory}
import japgolly.clearconfig._
import java.io.File
import java.net.URL
import scala.annotation.nowarn
import scala.jdk.CollectionConverters._
import scala.util.control.NonFatal

object Hocon {

  /** [[ConfigDef]] for system properties read in [[load()]]. */
  def loadConfigDef: ConfigDef[Unit] =
    ConfigDef.external(
      "config.resource",
      "config.file",
      "config.url",
    )

  /** This is similar behaviour to [[ConfigFactory.load()]], except that it doesn't read `application.json` or
    * `application.properties`.
    */
  def load[F[_]]()(implicit F: Applicative[F]): ConfigSources[F] = {
    val main: Seq[ConfigSource[F]] =
      sys.props.get("config.resource").map(r => Seq(resource[F](r)))
        .orElse(sys.props.get("config.file").map(f => Seq(file[F](f))))
        .orElse(sys.props.get("config.url").map(u => Seq(url[F](u))))
        .getOrElse {
          // Default = application.{conf,json,properties}
          var app = Seq.empty[ConfigSource[F]]
          for (ext <- List("conf", "json", "properties")) {
            val filename = "application." + ext
            val config = ConfigFactory.parseResources(filename)
            if (!config.root.entrySet.isEmpty) {
              app :+= wrap(ConfigSourceName(filename), config)
            }
          }
          if (app.isEmpty)
            Seq(resource[F]("application.conf"))
          else
            app
        }

    val all = ConfigSource.system[F] +: main :+ resource[F]("reference.conf")
    ConfigSources.highToLowPri(all: _*)
  }

  def url[F[_]](url: String)(implicit F: Applicative[F]): ConfigSource[F] =
    this.url(new URL(url))

  def url[F[_]](url: URL)(implicit F: Applicative[F]): ConfigSource[F] = {
    val name = ConfigSourceName(url.getFile)
    wrap(name, ConfigFactory.parseURL(url))
  }

  def file[F[_]](filename: String)(implicit F: Applicative[F]): ConfigSource[F] =
    this.file(new File(filename))

  def file[F[_]](file: File)(implicit F: Applicative[F]): ConfigSource[F] = {
    val name = ConfigSourceName(file.getName)
    wrap(name, ConfigFactory.parseFile(file))
  }

  /** If a resource is not found, an empty config is used, rather than an exception. */
  def resource[F[_]](filename: String)(implicit F: Applicative[F]): ConfigSource[F] =
    wrap(ConfigSourceName(filename), ConfigFactory.parseResources(filename))

  def wrap[F[_]](name: ConfigSourceName, config: => Config)(implicit F: Applicative[F]): ConfigSource[F] = {
    val prepare: F[Either[String, ConfigStore[F]]] = F.point {
      try {
        var cfg = config
        cfg = cfg.resolve()
        Right(ConfigStore.ofMap[F](configToMap(cfg)))
      } catch {
        case NonFatal(e) => Left(Option(e.getMessage).getOrElse(e.toString))
      }
    }
    ConfigSource(name, prepare)
  }

  private def configToMap(root: Config): Map[String, String] = {
    type HoconMap = java.util.HashMap[String, AnyRef]
    val b = Map.newBuilder[String, String]

    def visitMap(key: String, m: HoconMap): Unit =
      for ((k, v) <- m.asScala)
        visitValue(s"$key.$k", v)

    @nowarn("msg=erasure")
    def visitValue(key: String, value: AnyRef): Unit = {
      value match {
        case map: HoconMap => visitMap(key, map)
        case _ => b += ((key, "" + value))
      }
    }

    for (e <- root.root.entrySet.asScala)
      visitValue(e.getKey, e.getValue.unwrapped)

    b.result()
  }
}
