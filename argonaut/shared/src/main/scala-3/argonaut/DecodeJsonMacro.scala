package argonaut

import scala.deriving.Mirror
import scala.annotation.tailrec
import scala.annotation.threadUnsafe

trait DecodeJsonMacro { self: DecodeJson.type =>
  inline def derive[A](using Mirror.ProductOf[A]): DecodeJson[A] =
    internal.Macros.derivedDecoder[A]

  final def recursive[A](f: DecodeJson[A] ?=> DecodeJson[A]): DecodeJson[A] = {
    @threadUnsafe
    lazy val res: DecodeJson[A] = f(using DecodeJsonMacro.DeferredDecodeJson(() => res))
    res
  }
}

private[argonaut] object DecodeJsonMacro {
  private final case class DeferredDecodeJson[A](value: () => DecodeJson[A]) extends DecodeJson[A] {
    @threadUnsafe
    private lazy val resolved: DecodeJson[A] = resolve(value)

    @tailrec
    private def resolve(f: () => DecodeJson[A]): DecodeJson[A] =
      f() match {
        case DeferredDecodeJson(x) =>
          resolve(x)
        case next =>
          next
      }

    override def decode(c: HCursor): DecodeResult[A] =
      resolved.decode(c)
  }
}
