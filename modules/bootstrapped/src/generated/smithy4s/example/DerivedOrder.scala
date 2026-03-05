package smithy4s.example

import smithy4s.Hints
import smithy4s.Schema
import smithy4s.ShapeId
import smithy4s.ShapeTag
import smithy4s.schema.Schema.struct

final case class DerivedOrder(items: List[DerivedItem])

object DerivedOrder extends ShapeTag.Companion[DerivedOrder] {
  val id: ShapeId = ShapeId("smithy4s.example", "DerivedOrder")

  val hints: Hints = Hints.empty

  // constructor using the original order from the spec
  private def make(items: List[DerivedItem]): DerivedOrder = DerivedOrder(items)

  implicit val schema: Schema[DerivedOrder] = struct(
    DerivedItemList.underlyingSchema.required[DerivedOrder]("items", _.items),
  )(make).withId(id).addHints(hints)
}
