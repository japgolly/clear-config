package japgolly.clearconfig.internals

sealed trait Lookup extends Product with Serializable

object Lookup {

  case object NotFound extends Lookup

  /** An explicit None/null/emptiness. This allows a config source to effectively clear out values for the same key
    * set in lower-priority sources.
    *
    * This came about as part of HOCON support where you can set a field to null in application.conf to
    * override/delete/clear the same field in reference.conf.
    */
  final case class ExplicitNone(key: Key) extends Lookup

  final case class Found(key: Key, value: String) extends Lookup

  final case class Error(desc: String, value: Option[String]) extends Lookup

  @inline def notFound: Lookup = NotFound

  def fromOption(k: Key, o: Option[String]): Lookup =
    o match {
      case Some(v) => Found(k, v)
      case None    => NotFound
    }
}
