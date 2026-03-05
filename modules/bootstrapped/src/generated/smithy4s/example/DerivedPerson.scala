package smithy4s.example

import smithy4s.Hints
import smithy4s.Schema
import smithy4s.ShapeId
import smithy4s.ShapeTag
import smithy4s.schema.Schema.string
import smithy4s.schema.Schema.struct

final case class DerivedPerson(name: String, address: Option[DerivedAddress] = None)

object DerivedPerson extends ShapeTag.Companion[DerivedPerson] {
  val id: ShapeId = ShapeId("smithy4s.example", "DerivedPerson")

  val hints: Hints = Hints.empty

  // constructor using the original order from the spec
  private def make(name: String, address: Option[DerivedAddress]): DerivedPerson = DerivedPerson(name, address)

  implicit val schema: Schema[DerivedPerson] = struct(
    string.required[DerivedPerson]("name", _.name),
    DerivedAddress.schema.optional[DerivedPerson]("address", _.address),
  )(make).withId(id).addHints(hints)
}
