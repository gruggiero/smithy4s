package smithy4s.example

import smithy4s.Hints
import smithy4s.Schema
import smithy4s.ShapeId
import smithy4s.ShapeTag
import smithy4s.schema.Schema.int
import smithy4s.schema.Schema.string
import smithy4s.schema.Schema.struct

final case class DerivedOrderExpressionsSummaryFromExpressions(activeNames: List[String], itemCount: Int, firstActiveName: Option[String] = None)

object DerivedOrderExpressionsSummaryFromExpressions extends ShapeTag.Companion[DerivedOrderExpressionsSummaryFromExpressions] {
  val id: ShapeId = ShapeId("smithy4s.example", "DerivedOrderExpressionsSummaryFromExpressions")

  val hints: Hints = Hints.empty

  // constructor using the original order from the spec
  private def make(activeNames: List[String], itemCount: Int, firstActiveName: Option[String]): DerivedOrderExpressionsSummaryFromExpressions = DerivedOrderExpressionsSummaryFromExpressions(activeNames, itemCount, firstActiveName)
  def fromDerivedOrder(derivedOrder: DerivedOrder): DerivedOrderExpressionsSummaryFromExpressions = DerivedOrderExpressionsSummaryFromExpressions(activeNames = derivedOrder.items.filter(_.active).map(_.name), itemCount = derivedOrder.items.size, firstActiveName = { val _pipe0 = derivedOrder.items.filter(_.active).map(_.name); _pipe0.headOption })

  implicit val schema: Schema[DerivedOrderExpressionsSummaryFromExpressions] = struct(
    DerivedStringList.underlyingSchema.required[DerivedOrderExpressionsSummaryFromExpressions]("activeNames", _.activeNames),
    int.required[DerivedOrderExpressionsSummaryFromExpressions]("itemCount", _.itemCount),
    string.optional[DerivedOrderExpressionsSummaryFromExpressions]("firstActiveName", _.firstActiveName),
  )(make).withId(id).addHints(hints)
}
