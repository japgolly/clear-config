package japgolly.clearconfig.internals

import java.io.File
import java.net.{InetAddress, URL}
import java.nio.file.{Path, Paths}

trait ValueParserPlatformImplicits {
  import ValueParser.id

  implicit def configValueParserURL: ValueParser[URL] =
    id.mapCatch(new URL(_))

  implicit def configValueParserFile: ValueParser[File] =
    id.mapCatch(new File(_))

  implicit def configValueParserPath: ValueParser[Path] =
    id.mapCatch(Paths.get(_))

  implicit def configValueParserInetAddress: ValueParser[InetAddress] =
    id.mapCatch(InetAddress.getByName)
}
