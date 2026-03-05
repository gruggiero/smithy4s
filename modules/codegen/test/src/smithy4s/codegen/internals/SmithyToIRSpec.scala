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

import munit._
import scala.jdk.OptionConverters._
import software.amazon.smithy.model.Model
import software.amazon.smithy.model.shapes.ShapeId
import software.amazon.smithy.model.shapes.StructureShape

final class SmithyToIRSpec extends FunSuite {

  test("prettifyName: sdkId takes precedence") {
    assertEquals(
      SmithyToIR.prettifyName(Some("Example"), "unused"),
      "Example"
    )
  }
  test("prettifyName: shapeName is used as a fallback") {
    assertEquals(
      SmithyToIR.prettifyName(None, "Example"),
      "Example"
    )
  }

  test("prettifyName removes whitespace in sdkId") {
    assertEquals(
      SmithyToIR.prettifyName(Some("QuickDB \t\nStreams"), "unused"),
      "QuickDBStreams"
    )
  }

  // Not a feature, just verifying the name is unaffected
  test("prettifyName ignores whitespace in shape name") {
    assertEquals(
      SmithyToIR.prettifyName(None, "This Has Spaces"),
      "This Has Spaces"
    )
  }

  test("validateExpr rejects filter on non-list") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |structure Source {
        |  @required
        |  value: String
        |}
        |""".stripMargin
    val model: Model = TestUtils.loadModel(smithy)
    val sourceShape: StructureShape =
      model
        .expectShape(ShapeId.from("smithy4s.example#Source"))
        .asStructureShape()
        .toScala
        .getOrElse(fail("Expected Source shape"))
    val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("value[?value == 'x']")
    val expr: DerivedExpr = parsed match {
      case Right(value: DerivedExpr) => value
      case Left(error) => fail(error.toString)
    }
    val ir: SmithyToIR = new SmithyToIR(model, "test")
    val result: Either[String, Unit] =
      ir.validateExpr(expr, sourceShape, "value[?value == 'x']")
    result match {
      case Left(message: String) =>
        assert(message.contains("requires a list type"))
      case Right(_) => fail("Expected validation failure")
    }
  }

  test("validateExpr rejects non-numeric ordering comparison") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |structure Item {
        |  @required
        |  status: String
        |}
        |
        |list ItemList {
        |  member: Item
        |}
        |
        |structure Source {
        |  @required
        |  items: ItemList
        |}
        |""".stripMargin
    val model: Model = TestUtils.loadModel(smithy)
    val sourceShape: StructureShape =
      model
        .expectShape(ShapeId.from("smithy4s.example#Source"))
        .asStructureShape()
        .toScala
        .getOrElse(fail("Expected Source shape"))
    val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("items[?status < 'active']")
    val expr: DerivedExpr = parsed match {
      case Right(value: DerivedExpr) => value
      case Left(error) => fail(error.toString)
    }
    val ir: SmithyToIR = new SmithyToIR(model, "test")
    val result: Either[String, Unit] =
      ir.validateExpr(expr, sourceShape, "items[?status < 'active']")
    result match {
      case Left(message: String) =>
        assert(message.contains("requires numeric operands"))
      case Right(_) => fail("Expected validation failure")
    }
  }

  test("validateExpr rejects non-boolean predicate expression") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |structure Item {
        |  @required
        |  status: String
        |}
        |
        |list ItemList {
        |  member: Item
        |}
        |
        |structure Source {
        |  @required
        |  items: ItemList
        |}
        |""".stripMargin
    val model: Model = TestUtils.loadModel(smithy)
    val sourceShape: StructureShape =
      model
        .expectShape(ShapeId.from("smithy4s.example#Source"))
        .asStructureShape()
        .toScala
        .getOrElse(fail("Expected Source shape"))
    val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("items[?status]")
    val expr: DerivedExpr = parsed match {
      case Right(value: DerivedExpr) => value
      case Left(error) => fail(error.toString)
    }
    val ir: SmithyToIR = new SmithyToIR(model, "test")
    val result: Either[String, Unit] =
      ir.validateExpr(expr, sourceShape, "items[?status]")
    result match {
      case Left(message: String) =>
        assert(message.contains("predicate expression must evaluate to boolean"))
      case Right(_) => fail("Expected validation failure")
    }
  }

  test("validateExpr accepts length function on list") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |structure Item {
        |  @required
        |  price: Integer
        |}
        |
        |list ItemList {
        |  member: Item
        |}
        |
        |structure Source {
        |  @required
        |  items: ItemList
        |}
        |""".stripMargin
    val model: Model = TestUtils.loadModel(smithy)
    val sourceShape: StructureShape =
      model
        .expectShape(ShapeId.from("smithy4s.example#Source"))
        .asStructureShape()
        .toScala
        .getOrElse(fail("Expected Source shape"))
    val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("length(items)")
    val expr: DerivedExpr = parsed match {
      case Right(value: DerivedExpr) => value
      case Left(error) => fail(error.toString)
    }
    val ir: SmithyToIR = new SmithyToIR(model, "test")
    val result: Either[String, Unit] =
      ir.validateExpr(expr, sourceShape, "length(items)")
    assertEquals(result, Right(()))
  }

  test("validateExpr rejects sum on non-numeric list") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |structure Item {
        |  @required
        |  label: String
        |}
        |
        |list ItemList {
        |  member: Item
        |}
        |
        |structure Source {
        |  @required
        |  items: ItemList
        |}
        |""".stripMargin
    val model: Model = TestUtils.loadModel(smithy)
    val sourceShape: StructureShape =
      model
        .expectShape(ShapeId.from("smithy4s.example#Source"))
        .asStructureShape()
        .toScala
        .getOrElse(fail("Expected Source shape"))
    val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("sum(items)")
    val expr: DerivedExpr = parsed match {
      case Right(value: DerivedExpr) => value
      case Left(error) => fail(error.toString)
    }
    val ir: SmithyToIR = new SmithyToIR(model, "test")
    val result: Either[String, Unit] =
      ir.validateExpr(expr, sourceShape, "sum(items)")
    result match {
      case Left(message: String) =>
        assert(message.contains("incompatible type"))
      case Right(_) => fail("Expected validation failure")
    }
  }

  test("validateExpr rejects index on non-list") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |structure Source {
        |  @required
        |  value: String
        |}
        |""".stripMargin
    val model: Model = TestUtils.loadModel(smithy)
    val sourceShape: StructureShape =
      model
        .expectShape(ShapeId.from("smithy4s.example#Source"))
        .asStructureShape()
        .toScala
        .getOrElse(fail("Expected Source shape"))
    val exprString: String = "value[0]"
    val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse(exprString)
    val expr: DerivedExpr = parsed match {
      case Right(value: DerivedExpr) => value
      case Left(error) => fail(error.toString)
    }
    val ir: SmithyToIR = new SmithyToIR(model, "test")
    val result: Either[String, Unit] =
      ir.validateExpr(expr, sourceShape, exprString)
    result match {
      case Left(message: String) =>
        assert(message.contains("requires a list type"))
      case Right(_) => fail("Expected validation failure")
    }
  }

  test("validateExpr rejects pipe with non-structure left-hand side") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |structure Source {
        |  @required
        |  value: String
        |}
        |""".stripMargin
    val model: Model = TestUtils.loadModel(smithy)
    val sourceShape: StructureShape =
      model
        .expectShape(ShapeId.from("smithy4s.example#Source"))
        .asStructureShape()
        .toScala
        .getOrElse(fail("Expected Source shape"))
    val exprString: String = "`1` | value"
    val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse(exprString)
    val expr: DerivedExpr = parsed match {
      case Right(value: DerivedExpr) => value
      case Left(error) => fail(error.toString)
    }
    val ir: SmithyToIR = new SmithyToIR(model, "test")
    val result: Either[String, Unit] =
      ir.validateExpr(expr, sourceShape, exprString)
    result match {
      case Left(message: String) =>
        assert(message.contains("cannot be resolved without a structure context"))
      case Right(_) => fail("Expected validation failure")
    }
  }

  test("validateExpr accepts pipe to index on list") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |structure Item {
        |  @required
        |  name: String
        |}
        |
        |list ItemList {
        |  member: Item
        |}
        |
        |structure Source {
        |  @required
        |  items: ItemList
        |}
        |""".stripMargin
    val model: Model = TestUtils.loadModel(smithy)
    val sourceShape: StructureShape =
      model
        .expectShape(ShapeId.from("smithy4s.example#Source"))
        .asStructureShape()
        .toScala
        .getOrElse(fail("Expected Source shape"))
    val exprString: String = "items | [0]"
    val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse(exprString)
    val expr: DerivedExpr = parsed match {
      case Right(value: DerivedExpr) => value
      case Left(error) => fail(error.toString)
    }
    val ir: SmithyToIR = new SmithyToIR(model, "test")
    val result: Either[String, Unit] =
      ir.validateExpr(expr, sourceShape, exprString)
    assertEquals(result, Right(()))
  }

  test("validateExpr rejects sort_by without expression reference") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |structure Item {
        |  @required
        |  price: Integer
        |}
        |
        |list ItemList {
        |  member: Item
        |}
        |
        |structure Source {
        |  @required
        |  items: ItemList
        |}
        |""".stripMargin
    val model: Model = TestUtils.loadModel(smithy)
    val sourceShape: StructureShape =
      model
        .expectShape(ShapeId.from("smithy4s.example#Source"))
        .asStructureShape()
        .toScala
        .getOrElse(fail("Expected Source shape"))
    val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("sort_by(items, price)")
    val expr: DerivedExpr = parsed match {
      case Right(value: DerivedExpr) => value
      case Left(error) => fail(error.toString)
    }
    val ir: SmithyToIR = new SmithyToIR(model, "test")
    val result: Either[String, Unit] =
      ir.validateExpr(expr, sourceShape, "sort_by(items, price)")
    result match {
      case Left(message: String) =>
        assert(message.contains("requires an expression reference"))
      case Right(_) => fail("Expected validation failure")
    }
  }

  test("validateExpr accepts sort_by with expression reference") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |structure Item {
        |  @required
        |  price: Integer
        |}
        |
        |list ItemList {
        |  member: Item
        |}
        |
        |structure Source {
        |  @required
        |  items: ItemList
        |}
        |""".stripMargin
    val model: Model = TestUtils.loadModel(smithy)
    val sourceShape: StructureShape =
      model
        .expectShape(ShapeId.from("smithy4s.example#Source"))
        .asStructureShape()
        .toScala
        .getOrElse(fail("Expected Source shape"))
    val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
      DerivedExprParser.parse("sort_by(items, &price)")
    val expr: DerivedExpr = parsed match {
      case Right(value: DerivedExpr) => value
      case Left(error) => fail(error.toString)
    }
    val ir: SmithyToIR = new SmithyToIR(model, "test")
    val result: Either[String, Unit] =
      ir.validateExpr(expr, sourceShape, "sort_by(items, &price)")
    assertEquals(result, Right(()))
  }
}
