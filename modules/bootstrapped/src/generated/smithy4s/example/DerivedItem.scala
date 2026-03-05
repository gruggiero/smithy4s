package smithy4s.example

import smithy4s.Hints
import smithy4s.Schema
import smithy4s.ShapeId
import smithy4s.ShapeTag
import smithy4s.schema.Schema.boolean
import smithy4s.schema.Schema.int
import smithy4s.schema.Schema.string
import smithy4s.schema.Schema.struct

final case class DerivedItem(name: String, price: Int, active: Boolean)

object DerivedItem extends ShapeTag.Companion[DerivedItem] {
  val id: ShapeId = ShapeId("smithy4s.example", "DerivedItem")

  val hints: Hints = Hints.empty

  // constructor using the original order from the spec
  private def make(name: String, price: Int, active: Boolean): DerivedItem = DerivedItem(name, price, active)

  implicit val schema: Schema[DerivedItem] = struct(
    string.required[DerivedItem]("name", _.name),
    int.required[DerivedItem]("price", _.price),
    boolean.required[DerivedItem]("active", _.active),
  )(make).withId(id).addHints(hints)
}
