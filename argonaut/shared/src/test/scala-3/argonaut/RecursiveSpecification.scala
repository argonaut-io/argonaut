package argonaut

import argonaut.JsonIdentity.*
import org.scalacheck.Arbitrary

object RecursiveSpecification extends ArgonautSpec {
  override def is = s2"""
    encode ${encode}
    decode ${decode}
  """

  private def encode = {
    given EncodeJson[Foo] = EncodeJson.recursive {
      EncodeJson.jencode2L((x: Foo) => Tuple.fromProductTyped(x))("x", "y")
    }
    Foo.value1.asJson must_== Foo.json1
  }

  private def decode = {
    given DecodeJson[Foo] = DecodeJson.recursive {
      DecodeJson.jdecode2L(Foo.apply)("x", "y")
    }
    Foo.json1.as[Foo].result must_== Right(Foo.value1)
  }

  private final case class Foo(x: Int, y: List[Foo])

  private object Foo {
    val value1: Foo = Foo(
      1,
      List(
        Foo(2, Nil),
        Foo(3, List(Foo(4, Nil))),
        Foo(5, Nil),
        Foo(
          6,
          List(
            Foo(7, Nil),
            Foo(8, Nil)
          )
        ),
      )
    )

    val json1: Json = Json.obj(
      "x" -> Json.jNumber(1),
      "y" -> Json.array(
        Json.obj(
          "x" -> Json.jNumber(2),
          "y" -> Json.array()
        ),
        Json.obj(
          "x" -> Json.jNumber(3),
          "y" -> Json.array(
            Json.obj(
              "x" -> Json.jNumber(4),
              "y" -> Json.array(),
            )
          )
        ),
        Json.obj(
          "x" -> Json.jNumber(5),
          "y" -> Json.array()
        ),
        Json.obj(
          "x" -> Json.jNumber(6),
          "y" -> Json.array(
            Json.obj(
              "x" -> Json.jNumber(7),
              "y" -> Json.array(),
            ),
            Json.obj(
              "x" -> Json.jNumber(8),
              "y" -> Json.array(),
            ),
          )
        )
      )
    )
  }
}
