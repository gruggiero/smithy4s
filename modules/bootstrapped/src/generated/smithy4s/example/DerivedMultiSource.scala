package smithy4s.example

import smithy4s.Hints
import smithy4s.Schema
import smithy4s.ShapeId
import smithy4s.ShapeTag
import smithy4s.schema.Schema.string
import smithy4s.schema.Schema.struct

final case class DerivedMultiSource(id: String, email: String)

object DerivedMultiSource extends ShapeTag.Companion[DerivedMultiSource] {
  val id: ShapeId = ShapeId("smithy4s.example", "DerivedMultiSource")

  val hints: Hints = Hints.empty

  // constructor using the original order from the spec
  private def make(id: String, email: String): DerivedMultiSource = DerivedMultiSource(id, email)
  def fromDerivedSourceAndDerivedCustomerInfo(order: DerivedSource, customer: DerivedCustomerInfo): DerivedMultiSource = DerivedMultiSource(id = order.orderId, email = customer.email)

  implicit val schema: Schema[DerivedMultiSource] = struct(
    string.required[DerivedMultiSource]("id", _.id),
    string.required[DerivedMultiSource]("email", _.email),
  )(make).withId(id).addHints(hints)
}
