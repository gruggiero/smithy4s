package smithy4s.example

import smithy4s.Hints
import smithy4s.Schema
import smithy4s.ShapeId
import smithy4s.ShapeTag
import smithy4s.schema.Schema.string
import smithy4s.schema.Schema.struct

final case class DerivedRenamed(id: String, name: String)

object DerivedRenamed extends ShapeTag.Companion[DerivedRenamed] {
  val id: ShapeId = ShapeId("smithy4s.example", "DerivedRenamed")

  val hints: Hints = Hints.empty

  // constructor using the original order from the spec
  private def make(id: String, name: String): DerivedRenamed = DerivedRenamed(id, name)
  def fromDerivedSource(derivedSource: DerivedSource): DerivedRenamed = DerivedRenamed(id = derivedSource.orderId, name = derivedSource.customerName)

  implicit val schema: Schema[DerivedRenamed] = struct(
    string.required[DerivedRenamed]("id", _.id),
    string.required[DerivedRenamed]("name", _.name),
  )(make).withId(id).addHints(hints)
}
