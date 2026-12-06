package argonaut

import scala.annotation.tailrec
import scala.annotation.threadUnsafe
import scala.deriving.Mirror

trait EncodeJsonMacro { self: EncodeJson.type =>
  inline def derive[A](using Mirror.ProductOf[A]): EncodeJson[A] =
    internal.Macros.derivedEncoder[A]

  final def recursive[A](f: EncodeJson[A] ?=> EncodeJson[A]): EncodeJson[A] = {
    @threadUnsafe
    lazy val res: EncodeJson[A] = f(using EncodeJsonMacro.DeferredEncodeJson(() => res))
    res
  }
}

private[argonaut] object EncodeJsonMacro {
  private final case class DeferredEncodeJson[A](value: () => EncodeJson[A]) extends EncodeJson[A] {
    @threadUnsafe
    private lazy val resolved: EncodeJson[A] = resolve(value)

    @tailrec
    private def resolve(f: () => EncodeJson[A]): EncodeJson[A] =
      f() match {
        case DeferredEncodeJson(x) =>
          resolve(x)
        case next =>
          next
      }

    override def encode(a: A): Json =
      resolved.encode(a)
  }
}
