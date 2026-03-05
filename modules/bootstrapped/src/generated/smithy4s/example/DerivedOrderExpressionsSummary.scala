package smithy4s.example

import smithy4s.Hints
import smithy4s.Schema
import smithy4s.ShapeId
import smithy4s.ShapeTag
import smithy4s.schema.Schema.int
import smithy4s.schema.Schema.string
import smithy4s.schema.Schema.struct

final case class DerivedOrderExpressionsSummary(activeNames: List[String], itemCount: Int, firstActiveName: Option[String] = None)

object DerivedOrderExpressionsSummary extends ShapeTag.Companion[DerivedOrderExpressionsSummary] {
  val id: ShapeId = ShapeId("smithy4s.example", "DerivedOrderExpressionsSummary")

  val hints: Hints = Hints.empty

  // constructor using the original order from the spec
  private def make(activeNames: List[String], itemCount: Int, firstActiveName: Option[String]): DerivedOrderExpressionsSummary = DerivedOrderExpressionsSummary(activeNames, itemCount, firstActiveName)

  implicit val schema: Schema[DerivedOrderExpressionsSummary] = struct(
    DerivedStringList.underlyingSchema.required[DerivedOrderExpressionsSummary]("activeNames", _.activeNames),
    int.required[DerivedOrderExpressionsSummary]("itemCount", _.itemCount),
    string.optional[DerivedOrderExpressionsSummary]("firstActiveName", _.firstActiveName),
  )(make).withId(id).addHints(hints)
}
