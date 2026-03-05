package smithy4s.example

import smithy4s.Hints
import smithy4s.Newtype
import smithy4s.Schema
import smithy4s.ShapeId
import smithy4s.schema.Schema.bijection
import smithy4s.schema.Schema.list

object DerivedItemList extends Newtype[List[DerivedItem]] {
  val id: ShapeId = ShapeId("smithy4s.example", "DerivedItemList")
  val hints: Hints = Hints.empty
  val underlyingSchema: Schema[List[DerivedItem]] = list(DerivedItem.schema).withId(id).addHints(hints)
  implicit val schema: Schema[DerivedItemList] = bijection(underlyingSchema, asBijection)
}
