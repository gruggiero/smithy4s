package smithy4s.example

import smithy4s.Hints
import smithy4s.Schema
import smithy4s.ShapeId
import smithy4s.ShapeTag
import smithy4s.schema.Schema.string
import smithy4s.schema.Schema.struct

final case class DerivedOrderSummaryBase(orderId: String, customerName: String)

object DerivedOrderSummaryBase extends ShapeTag.Companion[DerivedOrderSummaryBase] {
  val id: ShapeId = ShapeId("smithy4s.example", "DerivedOrderSummaryBase")

  val hints: Hints = Hints.empty

  // constructor using the original order from the spec
  private def make(orderId: String, customerName: String): DerivedOrderSummaryBase = DerivedOrderSummaryBase(orderId, customerName)
  def fromDerivedSource(derivedSource: DerivedSource): DerivedOrderSummaryBase = DerivedOrderSummaryBase(orderId = derivedSource.orderId, customerName = derivedSource.customerName)

  implicit val schema: Schema[DerivedOrderSummaryBase] = struct(
    string.required[DerivedOrderSummaryBase]("orderId", _.orderId),
    string.required[DerivedOrderSummaryBase]("customerName", _.customerName),
  )(make).withId(id).addHints(hints)
}
