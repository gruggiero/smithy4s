package smithy4s.example

import smithy4s.Hints
import smithy4s.Schema
import smithy4s.ShapeId
import smithy4s.ShapeTag
import smithy4s.schema.Schema.string
import smithy4s.schema.Schema.struct

final case class DerivedPersonCity(city: Option[String] = None)

object DerivedPersonCity extends ShapeTag.Companion[DerivedPersonCity] {
  val id: ShapeId = ShapeId("smithy4s.example", "DerivedPersonCity")

  val hints: Hints = Hints.empty

  // constructor using the original order from the spec
  private def make(city: Option[String]): DerivedPersonCity = DerivedPersonCity(city)
  def fromDerivedPerson(derivedPerson: DerivedPerson): DerivedPersonCity = DerivedPersonCity(city = derivedPerson.address.map(_.city))

  implicit val schema: Schema[DerivedPersonCity] = struct(
    string.optional[DerivedPersonCity]("city", _.city),
  )(make).withId(id).addHints(hints)
}
