package japgolly.clearconfig.internals

import cats.instances.list._
import cats.syntax.all._
import cats.{Applicative, ~>}
import japgolly.microlibs.stdlib_ext.StdlibExt._
import java.io.InputStream
import java.util.Properties
import scala.jdk.CollectionConverters._

final class Store[F[_]](val allValues: F[Map[Key, Option[String]]],
                        lookup       : Key => F[Lookup],
                        queryMap     : Key => List[Key],
                        keyNorm      : Option[Key => Key],
                        val keyDeps  : F[Map[Key, Set[Key]]])(implicit F: Applicative[F]) {self =>

  def this(all     : F[Map[Key, String]],
           lookup  : Key => F[Lookup],
           queryMap: Key => List[Key],
           keyNorm : Option[Key => Key])(implicit F: Applicative[F]) =
    this(all.map(_.mapValuesNow(Some(_))), lookup, queryMap, keyNorm, F.pure(Map.empty))

  lazy val all: F[Map[Key, String]] =
    allValues.map(_.collect { case (k, Some(v)) => k -> v })

  private lazy val normIndex: Option[(Key => Key, F[Map[Key, Vector[(Key, Option[String])]]])] =
    keyNorm.map { n =>
      val idx = allValues.map { m =>
        m.toVector
          .sortBy(_._1.value)
          .groupBy(kv => n(kv._1))
      }
      (n, idx)
    }

  def apply(key: Key): F[Lookup] = {
    val candidates = queryMap(key)
    normIndex match {
      case None =>
        candidates
          .traverse(lookup)
          .map(_.find(_ != Lookup.NotFound) getOrElse Lookup.NotFound)

      case Some((n, fIndex)) =>
        F.map2(fIndex, candidates.traverse(lookup)) { (index, lookupResults) =>
          candidates
            .iterator
            .zip(lookupResults.iterator)
            .map { case (q, directLookup) =>
              directLookup match {
                case err: Lookup.Error => err
                case _ =>
                  index.get(n(q)) match {
                    case Some(Vector((k, Some(v)))) => Lookup.Found(k, v)
                    case Some(Vector((k, None)))    => Lookup.ExplicitNone(k)
                    case Some(many) if many.size > 1 =>
                      val keys = many.iterator.map(_._1.value).mkString(", ")
                      Lookup.Error(s"Ambiguous key: matches $keys.", None)
                    case _ =>
                      directLookup
                  }
              }
            }
            .find(_ != Lookup.NotFound)
            .getOrElse(Lookup.NotFound)
        }
    }
  }

  private def copy(allValues: F[Map[Key, Option[String]]] = self.allValues,
                   lookup: Key => F[Lookup] = self.lookup,
                   queryMap: Key => List[Key] = self.queryMap,
                   keyNorm: Option[Key => Key] = self.keyNorm,
                   keyDeps: F[Map[Key, Set[Key]]] = self.keyDeps): Store[F] =
    new Store(allValues, lookup, queryMap, keyNorm, keyDeps)

  private[internals] def withOptionMap(
    newValues: Map[Key, Option[String]],
    newDeps: Map[Key, Set[Key]],
  ): Store[F] =
    copy(
      allValues = F.pure(newValues),
      lookup    = k => F.pure(newValues.get(k) match {
        case Some(Some(v)) => Lookup.Found(k, v)
        case Some(None)    => Lookup.ExplicitNone(k)
        case None          => Lookup.NotFound
      }),
      keyDeps   = F.pure(newDeps),
    )

  /** Expands each key query into multiple, and chooses the first that returns a result. */
  def mapKeyQueries(f: Key => List[Key]): Store[F] =
    copy(queryMap = queryMap(_).flatMap(f))

  def mapValues(f: String => String): Store[F] =
    mapValues((_, v) => f(v))

  def mapValues(f: (Key, String) => String): Store[F] =
    copy(
      lookup = k => self.lookup(k).map {
        case Lookup.Found(k2, v)                                            => Lookup.Found(k2, f(k2, v))
        case l@(Lookup.NotFound | _: Lookup.ExplicitNone | _: Lookup.Error) => l
      },
      allValues = self.allValues.map(_.mapEntriesNow((k, ov) => k -> ov.map(f(k, _)))))

  def normaliseKeys(f: Key => Key): Store[F] =
    copy(keyNorm = Some(keyNorm.fold(f)(f.compose)))

  def caseInsensitive: Store[F] =
    normaliseKeys(_.toLowerCase)

  def trans[G[_]: Applicative](t: F ~> G): Store[G] =
    new Store(t(allValues), lookup.andThen(t.apply), queryMap, keyNorm, t(keyDeps))
}

trait StoreObject {
  protected final def objName = "ConfigStore"

  final def apply[F[_]](all: F[Map[Key, String]])(implicit F: Applicative[F]): Store[F] =
    apply(all, k => all.map(m => Lookup.fromOption(k, m get k)))

  final def apply[F[_]](all: F[Map[Key, String]],
                  lookup: Key => F[Lookup])(implicit F: Applicative[F]): Store[F] =
    new Store(all.map(_.mapValuesNow(Some(_))), lookup, _ :: Nil, None, F.pure(Map.empty))

  final def empty[F[_]](implicit F: Applicative[F]): Store[F] =
    apply(F.pure(Map.empty))

  final def ofMap[F[_]](m: => Map[String, String])(implicit F: Applicative[F]): Store[F] = {
    lazy val m2 = m.mapKeysNow(Key.apply)
    apply(F.point(m2))
  }

  final def ofOptionMap[F[_]](
    m: => Map[String, Option[String]],
    deps: => Map[String, Set[String]] = Map.empty,
  )(implicit F: Applicative[F]): Store[F] = {
    lazy val m2    = m.mapKeysNow(Key.apply)
    lazy val deps2 = deps.iterator.map { case (k, vs) => Key(k) -> vs.map(Key.apply) }.toMap
    val allV       = F.point(m2)
    val allDeps    = F.point(deps2)
    new Store(allV, k => allV.map(map => map.get(k) match {
      case Some(Some(v)) => Lookup.Found(k, v)
      case Some(None)    => Lookup.ExplicitNone(k)
      case None          => Lookup.NotFound
    }), _ :: Nil, None, allDeps)
  }

  private def propsToMap(p: Properties): Map[Key, String] =
    p.synchronized {
      val b = Map.newBuilder[Key, String]
      for (k <- p.stringPropertyNames().asScala) {
        val v = p.getProperty(k)
        if (v != null) {
          b += ((Key(k), v))
          ()
        }
      }
      b.result()
    }

  final def ofJavaProps[F[_]](p: Properties)(implicit F: Applicative[F]): Store[F] = {
    lazy val m = propsToMap(p)
    apply(F.point(m))
  }

  private[internals] def parseJavaProps(is: InputStream, close: Boolean = true): Map[Key, String] =
    try {
      val p = new Properties()
      p.load(is)
      propsToMap(p)
    } finally
      if (close)
        is.close()

  final def ofJavaPropsFromInputStream[F[_]](is: InputStream, close: Boolean = true)(implicit F: Applicative[F]): Store[F] = {
    lazy val m = parseJavaProps(is, close)
    apply(F.point(m))
  }

  def environment[F[_]](implicit F: Applicative[F]): Store[F]
}
