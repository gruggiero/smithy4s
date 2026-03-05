package smithy4s.example

import smithy4s.Hints
import smithy4s.Schema
import smithy4s.ShapeId
import smithy4s.ShapeTag
import smithy4s.schema.Schema.int
import smithy4s.schema.Schema.string
import smithy4s.schema.Schema.struct

final case class DerivedWithExtra(orderId: String, rating: Int)

object DerivedWithExtra extends ShapeTag.Companion[DerivedWithExtra] {
  val id: ShapeId = ShapeId("smithy4s.example", "DerivedWithExtra")

  val hints: Hints = Hints.empty

  // constructor using the original order from the spec
  private def make(orderId: String, rating: Int): DerivedWithExtra = DerivedWithExtra(orderId, rating)
  def fromDerivedSource(derivedSource: DerivedSource, rating: Int): DerivedWithExtra = DerivedWithExtra(orderId = derivedSource.orderId, rating = rating)

  implicit val schema: Schema[DerivedWithExtra] = struct(
    string.required[DerivedWithExtra]("orderId", _.orderId),
    int.required[DerivedWithExtra]("rating", _.rating),
  )(make).withId(id).addHints(hints)
}
