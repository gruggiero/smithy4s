/*
 *  Copyright 2021-2026 Disney Streaming
 *
 *  Licensed under the Tomorrow Open Source Technology License, Version 1.0 (the "License");
 *  you may not use this file except in compliance with the License.
 *  You may obtain a copy of the License at
 *
 *     https://disneystreaming.github.io/TOST-1.0.txt
 *
 *  Unless required by applicable law or agreed to in writing, software
 *  distributed under the License is distributed on an "AS IS" BASIS,
 *  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 *  See the License for the specific language governing permissions and
 *  limitations under the License.
 */

package smithy4s.codegen.internals

private[internals] sealed trait DerivedExpr

private[internals] sealed trait PredicateExpr
private[internals] sealed trait LiteralExpr
private[internals] sealed trait ExprArg

private[internals] object DerivedExpr {
  case class Identifier(name: String, isOptional: Boolean = false)
      extends DerivedExpr
  case object Current extends DerivedExpr
  case class SubExpr(left: DerivedExpr, right: DerivedExpr) extends DerivedExpr
  case class WildcardProjection(
      source: DerivedExpr,
      projected: DerivedExpr
  ) extends DerivedExpr
  case class Flatten(source: DerivedExpr) extends DerivedExpr
  case class Literal(value: LiteralExpr) extends DerivedExpr
  case class FilterExpr(source: DerivedExpr, predicate: PredicateExpr)
      extends DerivedExpr
  case class FunctionCall(name: String, args: List[ExprArg]) extends DerivedExpr
  case class PipeExpr(left: DerivedExpr, right: DerivedExpr) extends DerivedExpr
  case class IndexExpr(source: DerivedExpr, index: Int) extends DerivedExpr
}

private[internals] object PredicateExpr {
  case class Comparison(
      left: DerivedExpr,
      op: ComparisonOp,
      right: DerivedExpr
  ) extends PredicateExpr
  case class AndPred(left: PredicateExpr, right: PredicateExpr)
      extends PredicateExpr
  case class OrPred(left: PredicateExpr, right: PredicateExpr) extends PredicateExpr
  case class NotPred(inner: PredicateExpr) extends PredicateExpr
  case class LiteralPred(literal: LiteralExpr) extends PredicateExpr
  case class ExprPred(expr: DerivedExpr) extends PredicateExpr
}

private[internals] object LiteralExpr {
  case class StringLiteral(value: String) extends LiteralExpr
  case class NumberLiteral(value: BigDecimal) extends LiteralExpr
  case class BooleanLiteral(value: Boolean) extends LiteralExpr
}

private[internals] sealed trait ComparisonOp {
  def symbol: String
}

private[internals] object ComparisonOp {
  case object Eq extends ComparisonOp { val symbol: String = "==" }
  case object Neq extends ComparisonOp { val symbol: String = "!=" }
  case object Lt extends ComparisonOp { val symbol: String = "<" }
  case object Lte extends ComparisonOp { val symbol: String = "<=" }
  case object Gt extends ComparisonOp { val symbol: String = ">" }
  case object Gte extends ComparisonOp { val symbol: String = ">=" }
}

private[internals] object ExprArg {
  case class ExprValue(value: DerivedExpr) extends ExprArg
  case class ExprRef(value: DerivedExpr) extends ExprArg
}
