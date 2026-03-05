package smithy4s.example

import smithy4s.Hints
import smithy4s.Schema
import smithy4s.ShapeId
import smithy4s.ShapeTag
import smithy4s.schema.Schema.string
import smithy4s.schema.Schema.struct

final case class DerivedSource(orderId: String, customerName: String, status: String)

object DerivedSource extends ShapeTag.Companion[DerivedSource] {
  val id: ShapeId = ShapeId("smithy4s.example", "DerivedSource")

  val hints: Hints = Hints.empty

  // constructor using the original order from the spec
  private def make(orderId: String, customerName: String, status: String): DerivedSource = DerivedSource(orderId, customerName, status)

  implicit val schema: Schema[DerivedSource] = struct(
    string.required[DerivedSource]("orderId", _.orderId),
    string.required[DerivedSource]("customerName", _.customerName),
    string.required[DerivedSource]("status", _.status),
  )(make).withId(id).addHints(hints)
}
