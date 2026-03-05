package smithy4s.example

import smithy4s.Hints
import smithy4s.Schema
import smithy4s.ShapeId
import smithy4s.ShapeTag
import smithy4s.schema.Schema.string
import smithy4s.schema.Schema.struct

final case class DerivedAddress(city: String)

object DerivedAddress extends ShapeTag.Companion[DerivedAddress] {
  val id: ShapeId = ShapeId("smithy4s.example", "DerivedAddress")

  val hints: Hints = Hints.empty

  // constructor using the original order from the spec
  private def make(city: String): DerivedAddress = DerivedAddress(city)

  implicit val schema: Schema[DerivedAddress] = struct(
    string.required[DerivedAddress]("city", _.city),
  )(make).withId(id).addHints(hints)
}
