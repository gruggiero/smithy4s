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

final class DerivedExprParserSpec extends munit.FunSuite {

  test("parse simple identifier") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("name")
    assertEquals(result, Right(DerivedExpr.Identifier("name")))
  }

  test("parse identifier with underscores") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("my_field")
    assertEquals(result, Right(DerivedExpr.Identifier("my_field")))
  }

  test("parse identifier with digits") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("field1")
    assertEquals(result, Right(DerivedExpr.Identifier("field1")))
  }

  test("parse two-level sub-expression") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("customer.name")
    val expected: DerivedExpr = DerivedExpr.SubExpr(
      DerivedExpr.Identifier("customer"),
      DerivedExpr.Identifier("name")
    )
    assertEquals(result, Right(expected))
  }

  test("parse three-level sub-expression") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("customer.address.city")
    val expected: DerivedExpr = DerivedExpr.SubExpr(
      DerivedExpr.Identifier("customer"),
      DerivedExpr.SubExpr(
        DerivedExpr.Identifier("address"),
        DerivedExpr.Identifier("city")
      )
    )
    assertEquals(result, Right(expected))
  }

  test("parse wildcard projection") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("items[*].name")
    val expected: DerivedExpr = DerivedExpr.WildcardProjection(
      DerivedExpr.Identifier("items"),
      DerivedExpr.Identifier("name")
    )
    assertEquals(result, Right(expected))
  }

  test("parse nested wildcard projection") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("items[*].details.category")
    val expected: DerivedExpr = DerivedExpr.WildcardProjection(
      DerivedExpr.Identifier("items"),
      DerivedExpr.SubExpr(
        DerivedExpr.Identifier("details"),
        DerivedExpr.Identifier("category")
      )
    )
    assertEquals(result, Right(expected))
  }

  test("parse wildcard projection on nested source") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("order.items[*].name")
    val expected: DerivedExpr = DerivedExpr.SubExpr(
      DerivedExpr.Identifier("order"),
      DerivedExpr.WildcardProjection(
        DerivedExpr.Identifier("items"),
        DerivedExpr.Identifier("name")
      )
    )
    assertEquals(result, Right(expected))
  }

  test("parse flatten operator") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("nestedItems[]")
    val expected: DerivedExpr =
      DerivedExpr.Flatten(DerivedExpr.Identifier("nestedItems"))
    assertEquals(result, Right(expected))
  }

  test("parse flatten with subsequent access") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("nestedItems[].name")
    val expected: DerivedExpr = DerivedExpr.SubExpr(
      DerivedExpr.Flatten(DerivedExpr.Identifier("nestedItems")),
      DerivedExpr.Identifier("name")
    )
    assertEquals(result, Right(expected))
  }

  test("parse current expression") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("@")
    assertEquals(result, Right(DerivedExpr.Current))
  }

  test("parse string literal expression") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("'active'")
    assertEquals(
      result,
      Right(DerivedExpr.Literal(LiteralExpr.StringLiteral("active")))
    )
  }

  test("parse numeric literal expression") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("`42`")
    assertEquals(
      result,
      Right(DerivedExpr.Literal(LiteralExpr.NumberLiteral(BigDecimal(42))))
    )
  }

  test("parse boolean literal expression") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("`true`")
    assertEquals(
      result,
      Right(DerivedExpr.Literal(LiteralExpr.BooleanLiteral(true)))
    )
  }

  test("parse filter predicate") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("items[?status == 'active']")
    val expected: DerivedExpr = DerivedExpr.FilterExpr(
      DerivedExpr.Identifier("items"),
      PredicateExpr.Comparison(
        DerivedExpr.Identifier("status"),
        ComparisonOp.Eq,
        DerivedExpr.Literal(LiteralExpr.StringLiteral("active"))
      )
    )
    assertEquals(result, Right(expected))
  }

  test("parse index expression") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("items[0]")
    val expected: DerivedExpr =
      DerivedExpr.IndexExpr(DerivedExpr.Identifier("items"), 0)
    assertEquals(result, Right(expected))
  }

  test("parse pipe expression") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("items[*].name | [0]")
    val expected: DerivedExpr = DerivedExpr.PipeExpr(
      DerivedExpr.WildcardProjection(
        DerivedExpr.Identifier("items"),
        DerivedExpr.Identifier("name")
      ),
      DerivedExpr.IndexExpr(DerivedExpr.Current, 0)
    )
    assertEquals(result, Right(expected))
  }

  test("parse function call") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("length(items)")
    val expected: DerivedExpr = DerivedExpr.FunctionCall(
      "length",
      List(ExprArg.ExprValue(DerivedExpr.Identifier("items")))
    )
    assertEquals(result, Right(expected))
  }

  test("parse function call with expression reference") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("sort_by(items, &price)")
    val expected: DerivedExpr = DerivedExpr.FunctionCall(
      "sort_by",
      List(
        ExprArg.ExprValue(DerivedExpr.Identifier("items")),
        ExprArg.ExprRef(DerivedExpr.Identifier("price"))
      )
    )
    assertEquals(result, Right(expected))
  }

  test("reject empty expression") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("")
    assert(result.isLeft)
  }

  test("reject whitespace-only expression") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("   ")
    assert(result.isLeft)
  }

  test("reject expression starting with digit") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("1field")
    assert(result.isLeft)
  }

  test("reject wildcard without sub-expression") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("items[*]")
    assert(result.isLeft)
  }

  test("reject unclosed bracket") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("items[")
    assert(result.isLeft)
  }

  test("reject trailing dot") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("customer.")
    assert(result.isLeft)
  }

  test("reject invalid bracket content") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("items[foo]")
    assert(result.isLeft)
  }

  test("trim whitespace around expression") {
    val result: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("  name  ")
    assertEquals(result, Right(DerivedExpr.Identifier("name")))
  }
}
