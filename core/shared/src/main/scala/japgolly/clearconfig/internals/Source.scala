package japgolly.clearconfig.internals

import cats.syntax.all._
import cats.{Applicative, Monad, ~>}
import java.io.ByteArrayInputStream

final case class Source[F[_]](name: SourceName, prepare: F[Either[String, Store[F]]])(implicit F: Applicative[F]) {

  override def toString: String =
    s"Source(${name.value})"

  def withSuffix(s: String): Source[F] =
    copy(name.withSuffix(s))

  def toSources: Sources[F] =
    Sources(Vector.empty :+ this)

  def mapStore(f: Store[F] => Store[F]): Source[F] =
    copy(prepare = F.map(prepare)(_.map(f)))

  /** Expands each key query into multiple, and chooses the first that returns a result. */
  def mapKeyQueries(f: Key => List[Key]): Source[F] =
    mapStore(_.mapKeyQueries(f))

  def mapValues(f: String => String): Source[F] =
    mapStore(_.mapValues(f))

  def mapValues(f: (Key, String) => String): Source[F] =
    mapStore(_.mapValues(f))

  def normaliseKeys(f: Key => Key): Source[F] =
    mapStore(_.normaliseKeys(f))

  def caseInsensitive: Source[F] =
    mapStore(_.caseInsensitive)

  def trans[G[_]](t: F ~> G)(implicit G: Applicative[G]): Source[G] =
    copy(prepare = G.map(t(prepare))(_.map(_ trans t)))

  /** If a value is provided at the specified key, treat it as the contents of a properties file, expand it by merging
    * it with all the top-level properties, then remove it.
    *
    * Eg. if you expand the "INLINE" key below
    *
    * {{{
    *   A = 1
    *   INLINE = B = 2
    *            C = 3
    * }}}
    *
    * then you get the following result
    *
    * {{{
    *   A = 1
    *   B = 2
    *   C = 3
    * }}}
    */
  def expandInlineProperties(key: String)(implicit F: Monad[F]): Source[F] = {
    val k = Key(key)

    val prepare2: F[Either[String, Store[F]]] =
      prepare.flatMap {

        case Right(store) =>
          store.allValues.flatMap { map =>
            map.get(k) match {

              case Some(Some(value)) =>
                val is = new ByteArrayInputStream(value.getBytes("UTF-8"))
                Util.eitherTry(Platform.ConfigStore.parseJavaProps(is, close = true)) match {
                  case Left(e) =>
                    F.pure(Left(Util.errorMessage(e)))
                  case Right(map2) =>
                    val map2Opt: Map[Key, Option[String]] = map2.iterator.map { case (k2, v2) => k2 -> Some(v2) }.toMap
                    val common = (map.keySet & map2Opt.keySet).filter(k2 => map(k2) != map2Opt(k2))
                    if (common.nonEmpty) {
                      val hdr = s"The following keys are defined at both the top-level and in ${k.value}: "
                      val keys = common.iterator.map(_.value).toList.sorted
                      F.pure(Left(keys.mkString(hdr, ", ", ".")))
                    } else
                      store.keyDeps.map { deps =>
                        val merged = (map ++ map2Opt - k).iterator.map { case (k2, ov) => k2.value -> ov }.toMap
                        val deps2  = (deps - k).iterator.map { case (k2, vs) => k2.value -> vs.map(_.value) }.toMap
                        Right(Platform.ConfigStore.ofOptionMap[F](merged, deps2))
                      }
                }

              case Some(None) | None =>
                F.pure(Right(store))
            }
          }

        case e@ Left(_) =>
          F.pure(e)
      }

    copy(prepare = prepare2)
  }

  def treatKeyDotsAsUnderscores: Source[F] =
    mapKeyQueries(k => k :: k.replace('.', '_') :: Nil)
}

trait SourceObject {
  import Platform.ConfigStore

  final def apply[F[_]](name: SourceName, prepare: F[Either[String, Store[F]]])(implicit F: Applicative[F]): Source[F] =
    Source(name, prepare)(F)

  final def point[F[_]](name: String, store: => Store[F])(implicit F: Applicative[F]): Source[F] =
    Source[F](SourceName(name), F.point(Right(store)))

  final def empty[F[_]](name: String)(implicit F: Applicative[F]): Source[F] =
    manual(name)()

  final def manual[F[_]](name: String)(kvs: (String, String)*)(implicit F: Applicative[F]): Source[F] =
    manual(name, kvs.toMap)

  final def manual[F[_]](name: String, kvs: Map[String, String])(implicit F: Applicative[F]): Source[F] =
    point(name, ConfigStore.ofMap(kvs))

  final def manualOptions[F[_]](name: String)(kvs: (String, Option[String])*)(implicit F: Applicative[F]): Source[F] =
    manualOptions(name, kvs.toMap)

  final def manualOptions[F[_]](name: String, kvs: Map[String, Option[String]])(implicit F: Applicative[F]): Source[F] =
    point(name, ConfigStore.ofOptionMap(kvs))

  final def environment[F[_]](implicit F: Applicative[F]): Source[F] =
    point(SourceName.environment.value, ConfigStore.environment[F])

  final def system[F[_]](implicit F: Applicative[F]): Source[F] =
    Source[F](SourceName.system, F.point {
      def cfg() = ConfigStore.ofJavaProps[F](System.getProperties())
      Util.eitherTry(cfg()).leftMap(Util.errorMessage)
    })
}
