package japgolly.clearconfig.internals

import java.io.File
import java.net.{InetAddress, URL}

trait ValueParserPlatformImplicits {
  import ValueParser.id

  implicit def configValueParserURL: ValueParser[URL] =
    id.mapCatch(new URL(_))

  implicit def configValueParserFile: ValueParser[File] =
    id.mapCatch(new File(_))

  implicit def configValueParserInetAddress: ValueParser[InetAddress] =
    id.mapCatch(InetAddress.getByName)
}
