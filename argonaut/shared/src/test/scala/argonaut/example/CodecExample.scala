package argonaut.example

import argonaut.*
import Argonaut.*
import scalaz.syntax.std.option.*

object CodecExample extends ArgonautSpec {
  case class Person(name: String, age: Int)

  val fred = Person("Fred", 40)

  def encodeDecode(json: String)(implicit encode: EncodeJson[Person], decode: DecodeJson[Person]) = {
    val person: Option[Person] = json.decodeOption[Person]
    val encodedJson: Option[String] = person.map(_.jencode.nospaces)
    (person must be_==(fred.some)) and (encodedJson must be_==(json.some))
  }

  private def array = {
    implicit val DecodePerson: DecodeJson[Person] =
      jdecode2(Person(_: String, _: Int))

    implicit val EncodePerson: EncodeJson[Person] =
      jencode2((p: Person) => (p.name, p.age))

    encodeDecode("""["Fred",40]""")
  }

  private def obj = {
    implicit val DecodePerson: DecodeJson[Person] =
      jdecode2L(Person(_: String, _: Int))("name", "age")

    implicit val EncodePerson: EncodeJson[Person] =
      jencode2L((p: Person) => (p.name, p.age))("name", "age")

    encodeDecode("""{"name":"Fred","age":40}""")
  }

  override def is = s2"""
  Array codec ${array}
  Object codec ${obj}
  """
}
