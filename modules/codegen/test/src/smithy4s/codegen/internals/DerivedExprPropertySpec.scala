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

import org.scalacheck.Gen
import org.scalacheck.Prop
import org.scalacheck.Shrink
import org.scalacheck.Test
import org.scalacheck.util.ConsoleReporter
import software.amazon.smithy.model.Model
import software.amazon.smithy.model.shapes.ListShape
import software.amazon.smithy.model.shapes.MemberShape
import software.amazon.smithy.model.shapes.ShapeId
import software.amazon.smithy.model.shapes.StringShape
import software.amazon.smithy.model.shapes.StructureShape
import software.amazon.smithy.model.traits.RequiredTrait

final class DerivedExprPropertySpec extends munit.ScalaCheckSuite {

  implicit def noShrink[A]: Shrink[A] = Shrink.shrinkAny

  override val scalaCheckTestParameters: Test.Parameters =
    Test.Parameters.default
      .withMinSuccessfulTests(800)
      .withMaxDiscardRatio(5.0f)
      .withMinSize(0)
      .withMaxSize(25)
      .withWorkers(1)
      .withTestCallback(new ConsoleReporter(1, 100))

  private val emptyModel: Model = Model.builder().build()
  private val dummySmithyToIr: SmithyToIR = new SmithyToIR(emptyModel, "test")
  private val dummyRenderer: Renderer = new Renderer(
    CompilationUnit(
      rawNamespace = "test",
      declarations = List.empty,
      rendererConfig = Renderer.Config(
        errorsAsScala3Unions = false,
        wildcardArgument = "_",
        renderOptics = false
      )
    )
  )

  private val lowerChars: List[Char] = ('a' to 'z').toList
  private val upperChars: List[Char] = ('A' to 'Z').toList
  private val digitChars: List[Char] = ('0' to '9').toList
  private val identStartChars: List[Char] = lowerChars ++ upperChars ++ List('_')
  private val identChars: List[Char] = identStartChars ++ digitChars

  private val modelIdentStartChars: List[Char] = lowerChars ++ upperChars
  private val modelIdentChars: List[Char] = modelIdentStartChars ++ digitChars

  private val genIdentStart: Gen[Char] = Gen.oneOf(identStartChars)
  private val genIdentChar: Gen[Char] = Gen.oneOf(identChars)
  private val genModelIdentStart: Gen[Char] = Gen.oneOf(modelIdentStartChars)
  private val genModelIdentChar: Gen[Char] = Gen.oneOf(modelIdentChars)

  private val genIdentifier: Gen[String] = for {
    start: Char <- genIdentStart
    restSize: Int <- Gen.choose(0, 6)
    restChars: List[Char] <- Gen.listOfN(restSize, genIdentChar)
  } yield (start :: restChars).mkString

  private val genModelIdentifier: Gen[String] = for {
    start: Char <- genModelIdentStart
    restSize: Int <- Gen.choose(0, 6)
    restChars: List[Char] <- Gen.listOfN(restSize, genModelIdentChar)
  } yield (start :: restChars).mkString

  private val genIdentifierUpper: Gen[String] =
    genIdentifier.map((value: String) => value.capitalize)

  private def genExprAtDepth(depth: Int): Gen[DerivedExpr] = {
    val base: Gen[DerivedExpr] = genIdentifier.map((name: String) =>
      DerivedExpr.Identifier(name)
    )
    if (depth <= 0) base
    else {
      val nextDepth: Int = depth - 1
      val subExpr: Gen[DerivedExpr] = for {
        left: DerivedExpr <- genExprAtDepth(nextDepth)
        right: DerivedExpr <- genExprAtDepth(nextDepth)
      } yield DerivedExpr.SubExpr(left, right)
      val wildcard: Gen[DerivedExpr] = for {
        source: DerivedExpr <- genExprAtDepth(nextDepth)
        projected: DerivedExpr <- genExprAtDepth(nextDepth)
      } yield DerivedExpr.WildcardProjection(source, projected)
      val flatten: Gen[DerivedExpr] = genExprAtDepth(nextDepth).map(
        (source: DerivedExpr) => DerivedExpr.Flatten(source)
      )
      Gen.oneOf(base, subExpr, wildcard, flatten)
    }
  }

  private val genExpr: Gen[DerivedExpr] = Gen.sized((size: Int) =>
    genExprAtDepth(math.min(size, 3))
  )

  private def genExprWithOptionalAtDepth(depth: Int): Gen[DerivedExpr] = {
    val base: Gen[DerivedExpr] = for {
      name: String <- genIdentifier
      isOptional: Boolean <- Gen.oneOf(true, false)
    } yield DerivedExpr.Identifier(name, isOptional)
    if (depth <= 0) base
    else {
      val nextDepth: Int = depth - 1
      val subExpr: Gen[DerivedExpr] = for {
        left: DerivedExpr <- genExprWithOptionalAtDepth(nextDepth)
        right: DerivedExpr <- genExprWithOptionalAtDepth(nextDepth)
      } yield DerivedExpr.SubExpr(left, right)
      val wildcard: Gen[DerivedExpr] = for {
        source: DerivedExpr <- genExprWithOptionalAtDepth(nextDepth)
        projected: DerivedExpr <- genExprWithOptionalAtDepth(nextDepth)
      } yield DerivedExpr.WildcardProjection(source, projected)
      val flatten: Gen[DerivedExpr] = genExprWithOptionalAtDepth(nextDepth).map(
        (source: DerivedExpr) => DerivedExpr.Flatten(source)
      )
      Gen.oneOf(base, subExpr, wildcard, flatten)
    }
  }

  private val genExprWithOptional: Gen[DerivedExpr] =
    Gen.sized((size: Int) => genExprWithOptionalAtDepth(math.min(size, 3)))

  private val genIndexLiteral: Gen[Int] = Gen.oneOf(-1, 0, 1, 2)

  private def genExprStringAtDepth(depth: Int): Gen[String] = {
    val base: Gen[String] = genIdentifier
    if (depth <= 0) base
    else {
      val nextDepth: Int = depth - 1
      val dotExpr: Gen[String] = for {
        head: String <- genIdentifier
        tail: String <- genExprStringAtDepth(nextDepth)
      } yield s"$head.$tail"
      val wildcardExpr: Gen[String] = for {
        head: String <- genIdentifier
        tail: String <- genExprStringAtDepth(nextDepth)
      } yield s"$head[*].$tail"
      val flattenExpr: Gen[String] = for {
        head: String <- genIdentifier
        suffix: Option[String] <- Gen.option(genExprStringAtDepth(nextDepth))
      } yield suffix match {
        case Some(next: String) => s"$head[].$next"
        case None               => s"$head[]"
      }
      Gen.oneOf(base, dotExpr, wildcardExpr, flattenExpr)
    }
  }

  private val genExprString: Gen[String] =
    Gen.sized((size: Int) => genExprStringAtDepth(math.min(size, 3)))

  private def buildDotChain(
      names: List[String],
      optionals: List[Boolean]
  ): DerivedExpr = {
    names match {
      case head :: tail =>
        val headExpr: DerivedExpr =
          DerivedExpr.Identifier(head, optionals.head)
        tail match {
          case Nil => headExpr
          case _ =>
            val rest: DerivedExpr = buildDotChain(tail, optionals.tail)
            DerivedExpr.SubExpr(headExpr, rest)
        }
      case Nil => DerivedExpr.Identifier("x")
    }
  }

  private def renderLine(line: Line): String = {
    val segments: List[LineSegment] = line.segments.toList
    val rendered: List[String] = segments.map((seg: LineSegment) =>
      LineSegment.lineSegmentShow.show(seg)
    )
    rendered.mkString("")
  }

  private def countSubstring(haystack: String, needle: String): Int = {
    val idx: Int = haystack.indexOf(needle)
    if (idx < 0) 0
    else 1 + countSubstring(haystack.substring(idx + needle.length), needle)
  }

  private def collectIdentifiers(expr: DerivedExpr): List[String] = expr match {
    case DerivedExpr.Identifier(name, _) => List(name)
    case DerivedExpr.Current => List.empty
    case DerivedExpr.SubExpr(left, right) =>
      collectIdentifiers(left) ++ collectIdentifiers(right)
    case DerivedExpr.WildcardProjection(source, projected) =>
      collectIdentifiers(source) ++ collectIdentifiers(projected)
    case DerivedExpr.Flatten(source) => collectIdentifiers(source)
    case DerivedExpr.Literal(_) => List.empty
    case DerivedExpr.FilterExpr(source, predicate) =>
      collectIdentifiers(source) ++ collectPredicateIdentifiers(predicate)
    case DerivedExpr.FunctionCall(_, args) =>
      args.flatMap((arg: ExprArg) => collectArgIdentifiers(arg))
    case DerivedExpr.PipeExpr(left, right) =>
      collectIdentifiers(left) ++ collectIdentifiers(right)
    case DerivedExpr.IndexExpr(source, _) =>
      collectIdentifiers(source)
  }

  private def collectIdentifiersWithOptional(
      expr: DerivedExpr
  ): List[(String, Boolean)] = expr match {
    case DerivedExpr.Identifier(name, isOptional) => List((name, isOptional))
    case DerivedExpr.Current => List.empty
    case DerivedExpr.SubExpr(left, right) =>
      collectIdentifiersWithOptional(left) ++
        collectIdentifiersWithOptional(right)
    case DerivedExpr.WildcardProjection(source, projected) =>
      collectIdentifiersWithOptional(source) ++
        collectIdentifiersWithOptional(projected)
    case DerivedExpr.Flatten(source) =>
      collectIdentifiersWithOptional(source)
    case DerivedExpr.Literal(_) => List.empty
    case DerivedExpr.FilterExpr(source, predicate) =>
      collectIdentifiersWithOptional(source) ++
        collectPredicateIdentifiersWithOptional(predicate)
    case DerivedExpr.FunctionCall(_, args) =>
      args.flatMap((arg: ExprArg) => collectArgIdentifiersWithOptional(arg))
    case DerivedExpr.PipeExpr(left, right) =>
      collectIdentifiersWithOptional(left) ++ collectIdentifiersWithOptional(right)
    case DerivedExpr.IndexExpr(source, _) =>
      collectIdentifiersWithOptional(source)
  }

  private def hasWildcard(expr: DerivedExpr): Boolean = expr match {
    case DerivedExpr.WildcardProjection(_, _) => true
    case DerivedExpr.SubExpr(left, right) => hasWildcard(left) || hasWildcard(right)
    case DerivedExpr.Flatten(source) => hasWildcard(source)
    case DerivedExpr.Identifier(_, _) => false
    case DerivedExpr.Current => false
    case DerivedExpr.Literal(_) => false
    case DerivedExpr.FilterExpr(source, predicate) =>
      hasWildcard(source) || predicateHasWildcard(predicate)
    case DerivedExpr.FunctionCall(_, args) =>
      args.exists((arg: ExprArg) => argHasWildcard(arg))
    case DerivedExpr.PipeExpr(left, right) =>
      hasWildcard(left) || hasWildcard(right)
    case DerivedExpr.IndexExpr(source, _) =>
      hasWildcard(source)
  }

  private def requiresOptionalMapping(expr: DerivedExpr): Boolean = expr match {
    case DerivedExpr.Identifier(_, _) => false
    case DerivedExpr.SubExpr(left, right) =>
      if (dummySmithyToIr.isExprResultOptional(left)) true
      else requiresOptionalMapping(right)
    case DerivedExpr.WildcardProjection(source, _) =>
      requiresOptionalMapping(source)
    case DerivedExpr.Flatten(source) => requiresOptionalMapping(source)
    case DerivedExpr.Current => false
    case DerivedExpr.Literal(_) => false
    case DerivedExpr.FilterExpr(source, predicate) =>
      requiresOptionalMapping(source) || predicateRequiresOptionalMapping(predicate)
    case DerivedExpr.FunctionCall(_, args) =>
      args.exists((arg: ExprArg) => argRequiresOptionalMapping(arg))
    case DerivedExpr.PipeExpr(left, right) =>
      requiresOptionalMapping(left) || requiresOptionalMapping(right)
    case DerivedExpr.IndexExpr(source, _) =>
      requiresOptionalMapping(source)
  }

  private def hasFlatten(expr: DerivedExpr): Boolean = expr match {
    case DerivedExpr.Flatten(_) => true
    case DerivedExpr.SubExpr(left, right) => hasFlatten(left) || hasFlatten(right)
    case DerivedExpr.WildcardProjection(source, projected) =>
      hasFlatten(source) || hasFlatten(projected)
    case DerivedExpr.Identifier(_, _) => false
    case DerivedExpr.Current => false
    case DerivedExpr.Literal(_) => false
    case DerivedExpr.FilterExpr(source, predicate) =>
      hasFlatten(source) || predicateHasFlatten(predicate)
    case DerivedExpr.FunctionCall(_, args) =>
      args.exists((arg: ExprArg) => argHasFlatten(arg))
    case DerivedExpr.PipeExpr(left, right) =>
      hasFlatten(left) || hasFlatten(right)
    case DerivedExpr.IndexExpr(source, _) =>
      hasFlatten(source)
  }

  private def stripOptional(expr: DerivedExpr): DerivedExpr = expr match {
    case DerivedExpr.Identifier(name, _) => DerivedExpr.Identifier(name)
    case DerivedExpr.Current => DerivedExpr.Current
    case DerivedExpr.SubExpr(left, right) =>
      DerivedExpr.SubExpr(stripOptional(left), stripOptional(right))
    case DerivedExpr.WildcardProjection(source, projected) =>
      DerivedExpr.WildcardProjection(stripOptional(source), stripOptional(projected))
    case DerivedExpr.Flatten(source) => DerivedExpr.Flatten(stripOptional(source))
    case DerivedExpr.Literal(literal) => DerivedExpr.Literal(literal)
    case DerivedExpr.FilterExpr(source, predicate) =>
      DerivedExpr.FilterExpr(stripOptional(source), stripPredicateOptional(predicate))
    case DerivedExpr.FunctionCall(name, args) =>
      val mappedArgs: List[ExprArg] = args.map((arg: ExprArg) => stripArgOptional(arg))
      DerivedExpr.FunctionCall(name, mappedArgs)
    case DerivedExpr.PipeExpr(left, right) =>
      DerivedExpr.PipeExpr(stripOptional(left), stripOptional(right))
    case DerivedExpr.IndexExpr(source, index) =>
      DerivedExpr.IndexExpr(stripOptional(source), index)
  }

  private def collectPredicateIdentifiers(
      predicate: PredicateExpr
  ): List[String] = predicate match {
    case PredicateExpr.Comparison(left, _, right) =>
      collectIdentifiers(left) ++ collectIdentifiers(right)
    case PredicateExpr.AndPred(left, right) =>
      collectPredicateIdentifiers(left) ++ collectPredicateIdentifiers(right)
    case PredicateExpr.OrPred(left, right) =>
      collectPredicateIdentifiers(left) ++ collectPredicateIdentifiers(right)
    case PredicateExpr.NotPred(inner) => collectPredicateIdentifiers(inner)
    case PredicateExpr.LiteralPred(_) => List.empty
    case PredicateExpr.ExprPred(expr) => collectIdentifiers(expr)
  }

  private def collectPredicateIdentifiersWithOptional(
      predicate: PredicateExpr
  ): List[(String, Boolean)] = predicate match {
    case PredicateExpr.Comparison(left, _, right) =>
      collectIdentifiersWithOptional(left) ++
        collectIdentifiersWithOptional(right)
    case PredicateExpr.AndPred(left, right) =>
      collectPredicateIdentifiersWithOptional(left) ++
        collectPredicateIdentifiersWithOptional(right)
    case PredicateExpr.OrPred(left, right) =>
      collectPredicateIdentifiersWithOptional(left) ++
        collectPredicateIdentifiersWithOptional(right)
    case PredicateExpr.NotPred(inner) =>
      collectPredicateIdentifiersWithOptional(inner)
    case PredicateExpr.LiteralPred(_) => List.empty
    case PredicateExpr.ExprPred(expr) => collectIdentifiersWithOptional(expr)
  }

  private def predicateHasWildcard(predicate: PredicateExpr): Boolean =
    predicate match {
      case PredicateExpr.Comparison(left, _, right) =>
        hasWildcard(left) || hasWildcard(right)
      case PredicateExpr.AndPred(left, right) =>
        predicateHasWildcard(left) || predicateHasWildcard(right)
      case PredicateExpr.OrPred(left, right) =>
        predicateHasWildcard(left) || predicateHasWildcard(right)
      case PredicateExpr.NotPred(inner) => predicateHasWildcard(inner)
      case PredicateExpr.LiteralPred(_) => false
      case PredicateExpr.ExprPred(expr) => hasWildcard(expr)
    }

  private def predicateRequiresOptionalMapping(
      predicate: PredicateExpr
  ): Boolean = predicate match {
    case PredicateExpr.Comparison(left, _, right) =>
      requiresOptionalMapping(left) || requiresOptionalMapping(right)
    case PredicateExpr.AndPred(left, right) =>
      predicateRequiresOptionalMapping(left) ||
        predicateRequiresOptionalMapping(right)
    case PredicateExpr.OrPred(left, right) =>
      predicateRequiresOptionalMapping(left) ||
        predicateRequiresOptionalMapping(right)
    case PredicateExpr.NotPred(inner) =>
      predicateRequiresOptionalMapping(inner)
    case PredicateExpr.LiteralPred(_) => false
    case PredicateExpr.ExprPred(expr) => requiresOptionalMapping(expr)
  }

  private def predicateHasFlatten(predicate: PredicateExpr): Boolean =
    predicate match {
      case PredicateExpr.Comparison(left, _, right) =>
        hasFlatten(left) || hasFlatten(right)
      case PredicateExpr.AndPred(left, right) =>
        predicateHasFlatten(left) || predicateHasFlatten(right)
      case PredicateExpr.OrPred(left, right) =>
        predicateHasFlatten(left) || predicateHasFlatten(right)
      case PredicateExpr.NotPred(inner) => predicateHasFlatten(inner)
      case PredicateExpr.LiteralPred(_) => false
      case PredicateExpr.ExprPred(expr) => hasFlatten(expr)
    }

  private def stripPredicateOptional(predicate: PredicateExpr): PredicateExpr =
    predicate match {
      case PredicateExpr.Comparison(left, op, right) =>
        PredicateExpr.Comparison(
          stripOptional(left),
          op,
          stripOptional(right)
        )
      case PredicateExpr.AndPred(left, right) =>
        PredicateExpr.AndPred(
          stripPredicateOptional(left),
          stripPredicateOptional(right)
        )
      case PredicateExpr.OrPred(left, right) =>
        PredicateExpr.OrPred(
          stripPredicateOptional(left),
          stripPredicateOptional(right)
        )
      case PredicateExpr.NotPred(inner) =>
        PredicateExpr.NotPred(stripPredicateOptional(inner))
      case PredicateExpr.LiteralPred(literal) =>
        PredicateExpr.LiteralPred(literal)
      case PredicateExpr.ExprPred(expr) =>
        PredicateExpr.ExprPred(stripOptional(expr))
    }

  private def collectArgIdentifiers(arg: ExprArg): List[String] = arg match {
    case ExprArg.ExprValue(value) => collectIdentifiers(value)
    case ExprArg.ExprRef(value) => collectIdentifiers(value)
  }

  private def collectArgIdentifiersWithOptional(
      arg: ExprArg
  ): List[(String, Boolean)] = arg match {
    case ExprArg.ExprValue(value) => collectIdentifiersWithOptional(value)
    case ExprArg.ExprRef(value) => collectIdentifiersWithOptional(value)
  }

  private def argHasWildcard(arg: ExprArg): Boolean = arg match {
    case ExprArg.ExprValue(value) => hasWildcard(value)
    case ExprArg.ExprRef(value) => hasWildcard(value)
  }

  private def argRequiresOptionalMapping(arg: ExprArg): Boolean = arg match {
    case ExprArg.ExprValue(value) => requiresOptionalMapping(value)
    case ExprArg.ExprRef(value) => requiresOptionalMapping(value)
  }

  private def argHasFlatten(arg: ExprArg): Boolean = arg match {
    case ExprArg.ExprValue(value) => hasFlatten(value)
    case ExprArg.ExprRef(value) => hasFlatten(value)
  }

  private def stripArgOptional(arg: ExprArg): ExprArg = arg match {
    case ExprArg.ExprValue(value) => ExprArg.ExprValue(stripOptional(value))
    case ExprArg.ExprRef(value) => ExprArg.ExprRef(stripOptional(value))
  }

  private def structuralCheckPredicate(
      predicate: PredicateExpr,
      contextShape: StructureShape,
      model: Model
  ): Boolean = predicate match {
    case PredicateExpr.Comparison(left, _, right) =>
      structuralCheck(left, contextShape, model) &&
        structuralCheck(right, contextShape, model)
    case PredicateExpr.AndPred(left, right) =>
      structuralCheckPredicate(left, contextShape, model) &&
        structuralCheckPredicate(right, contextShape, model)
    case PredicateExpr.OrPred(left, right) =>
      structuralCheckPredicate(left, contextShape, model) &&
        structuralCheckPredicate(right, contextShape, model)
    case PredicateExpr.NotPred(inner) =>
      structuralCheckPredicate(inner, contextShape, model)
    case PredicateExpr.LiteralPred(_) => true
    case PredicateExpr.ExprPred(expr) => structuralCheck(expr, contextShape, model)
  }

  private def structuralCheckArg(
      arg: ExprArg,
      contextShape: StructureShape,
      model: Model
  ): Boolean = arg match {
    case ExprArg.ExprValue(value) => structuralCheck(value, contextShape, model)
    case ExprArg.ExprRef(value) => structuralCheck(value, contextShape, model)
  }

  private def buildStructure(
      shapeId: ShapeId,
      members: List[(String, ShapeId, Boolean)]
  ): StructureShape = {
    val builder: StructureShape.Builder = StructureShape.builder().id(shapeId)
    members.foreach { case (name: String, target: ShapeId, required: Boolean) =>
      val memberId: ShapeId =
        ShapeId.fromParts(shapeId.getNamespace(), shapeId.getName(), name)
      val memberBuilder: MemberShape.Builder =
        MemberShape.builder().id(memberId).target(target)
      val _ = if (required) memberBuilder.addTrait(new RequiredTrait()) else memberBuilder
      val member: MemberShape = memberBuilder.build()
      builder.addMember(member)
    }
    builder.build()
  }

  private def buildNestedStructure(
      names: List[String],
      optionals: List[Boolean]
  ): (Model, StructureShape) = {
    val namespace: String = "test"
    val stringShape: StringShape =
      StringShape.builder().id("smithy.api#String").build()
    val levelIds: List[ShapeId] =
      List.tabulate(names.size) { (idx: Int) =>
        ShapeId.fromParts(namespace, s"Level$idx")
      }
    val shapes: List[StructureShape] = names.zip(optionals).zipWithIndex.map {
      case ((name: String, isOptional: Boolean), idx: Int) =>
        val target: ShapeId =
          if (idx == names.size - 1) ShapeId.from("smithy.api#String")
          else levelIds(idx + 1)
        buildStructure(levelIds(idx), List((name, target, !isOptional)))
    }
    val model: Model = Model.builder()
      .addShapes((shapes :+ stringShape): _*)
      .build()
    val root: StructureShape = shapes.head
    (model, root)
  }

  private def buildValidationModel(): (Model, StructureShape) = {
    val stringShape: StringShape = StringShape.builder().id("smithy.api#String").build()
    val itemShapeId: ShapeId = ShapeId.from("test#Item")
    val childShapeId: ShapeId = ShapeId.from("test#Child")
    val rootShapeId: ShapeId = ShapeId.from("test#Root")
    val itemShape: StructureShape = buildStructure(
      itemShapeId,
      List(("name", ShapeId.from("smithy.api#String"), true))
    )
    val childShape: StructureShape = buildStructure(
      childShapeId,
      List(("leaf", ShapeId.from("smithy.api#String"), true))
    )
    val itemListShapeId: ShapeId = ShapeId.from("test#ItemList")
    val itemListShape: ListShape = ListShape.builder().id(itemListShapeId)
      .member(itemShapeId)
      .build()
    val nestedItemListShapeId: ShapeId = ShapeId.from("test#NestedItemList")
    val nestedItemListShape: ListShape = ListShape.builder()
      .id(nestedItemListShapeId)
      .member(itemListShapeId)
      .build()
    val rootShape: StructureShape = buildStructure(
      rootShapeId,
      List(
        ("child", childShapeId, true),
        ("items", itemListShapeId, true),
        ("nested", nestedItemListShapeId, true),
        ("value", ShapeId.from("smithy.api#String"), true)
      )
    )
    val model: Model = Model.builder()
      .addShapes(stringShape, itemShape, childShape, itemListShape, nestedItemListShape, rootShape)
      .build()
    (model, rootShape)
  }

  private def exprToString(expr: DerivedExpr): String =
    dummySmithyToIr.exprToString(expr)

  private def compileExpr(expr: DerivedExpr, sourceVar: String): String = {
    val line: Line =
      dummyRenderer.compileDerivedExprForTest(expr, Line(sourceVar))
    renderLine(line)
  }

  private def balancedParens(value: String): Boolean = {
    def loop(chars: List[Char], count: Int): Boolean = chars match {
      case Nil => count == 0
      case head :: tail =>
        val next: Int = if (head == '(') count + 1 else if (head == ')') count - 1 else count
        if (next < 0) false else loop(tail, next)
    }
    loop(value.toList, 0)
  }

  private def resolvePathToStructure(
      expr: DerivedExpr,
      contextShape: StructureShape,
      model: Model
  ): Option[StructureShape] = expr match {
    case DerivedExpr.Identifier(name, _) =>
      val memberOpt: java.util.Optional[MemberShape] = contextShape.getMember(name)
      if (!memberOpt.isPresent()) None
      else
        model
          .getShape(memberOpt.get().getTarget())
          .flatMap(_.asStructureShape())
          .asScala
    case DerivedExpr.SubExpr(left, right) =>
      resolvePathToStructure(left, contextShape, model).flatMap {
        nextShape: StructureShape =>
          resolvePathToStructure(right, nextShape, model)
      }
    case _ => None
  }

  private def resolvePathToShape(
      expr: DerivedExpr,
      contextShape: StructureShape,
      model: Model
  ): Option[software.amazon.smithy.model.shapes.Shape] = expr match {
    case DerivedExpr.Identifier(name, _) =>
      val memberOpt: java.util.Optional[MemberShape] = contextShape.getMember(name)
      if (!memberOpt.isPresent()) None
      else model.getShape(memberOpt.get().getTarget()).asScala
    case DerivedExpr.SubExpr(left, right) =>
      resolvePathToStructure(left, contextShape, model).flatMap {
        nextShape: StructureShape =>
          resolvePathToShape(right, nextShape, model)
      }
    case _ => None
  }

  private def structuralCheck(
      expr: DerivedExpr,
      contextShape: StructureShape,
      model: Model
  ): Boolean = expr match {
    case DerivedExpr.Identifier(name, _) =>
      contextShape.getMember(name).isPresent()
    case DerivedExpr.Current => true
    case DerivedExpr.SubExpr(left, right) =>
      val leftOk: Boolean = structuralCheck(left, contextShape, model)
      if (!leftOk) false
      else
        resolvePathToStructure(left, contextShape, model) match {
          case Some(next: StructureShape) =>
            structuralCheck(right, next, model)
          case None => false
        }
    case DerivedExpr.WildcardProjection(source, projected) =>
      val sourceOk: Boolean = structuralCheck(source, contextShape, model)
      if (!sourceOk) false
      else {
        val listOpt: Option[ListShape] =
          resolvePathToShape(source, contextShape, model)
            .flatMap((shape: software.amazon.smithy.model.shapes.Shape) =>
              shape.asListShape().asScala
            )
        listOpt match {
          case None => false
          case Some(sourceShape: ListShape) =>
            val memberTarget: java.util.Optional[StructureShape] =
              model.getShape(sourceShape.getMember().getTarget()).flatMap(_.asStructureShape())
            if (!memberTarget.isPresent()) true
            else structuralCheck(projected, memberTarget.get(), model)
        }
      }
    case DerivedExpr.Flatten(source) =>
      val sourceOk: Boolean = structuralCheck(source, contextShape, model)
      if (!sourceOk) false
      else {
        val listOpt: Option[ListShape] =
          resolvePathToShape(source, contextShape, model)
            .flatMap((shape: software.amazon.smithy.model.shapes.Shape) =>
              shape.asListShape().asScala
            )
        listOpt.isDefined
      }
    case DerivedExpr.Literal(_) => true
    case DerivedExpr.FilterExpr(source, predicate) =>
      val sourceOk: Boolean = structuralCheck(source, contextShape, model)
      if (!sourceOk) false
      else structuralCheckPredicate(predicate, contextShape, model)
    case DerivedExpr.FunctionCall(_, args) =>
      args.forall((arg: ExprArg) => structuralCheckArg(arg, contextShape, model))
    case DerivedExpr.PipeExpr(left, right) =>
      structuralCheck(left, contextShape, model) &&
        structuralCheck(right, contextShape, model)
    case DerivedExpr.IndexExpr(source, _) =>
      structuralCheck(source, contextShape, model)
  }

  property("P1 roundtrip parse/print") {
    val prop: Prop = Prop.forAll(genExprString) { (exprString: String) =>
      val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
        DerivedExprParser.parse(exprString)
      parsed match {
        case Right(expr: DerivedExpr) =>
          DerivedExprParser.parse(exprToString(expr)) == Right(expr)
        case Left(_) => true
      }
    }
    prop
  }

  property("P2 parse never crashes") {
    val genString: Gen[String] = Gen.listOf(Gen.asciiPrintableChar)
      .map((chars: List[Char]) => chars.mkString)
    val prop: Prop = Prop.forAll(genString) { (input: String) =>
      val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
        DerivedExprParser.parse(input)
      parsed.isLeft || parsed.isRight
    }
    prop
  }

  property("P3 identifiers contain only valid characters") {
    val prop: Prop = Prop.forAll(genExpr) { (expr: DerivedExpr) =>
      val exprString: String = exprToString(expr)
      val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
        DerivedExprParser.parse(exprString)
      parsed match {
        case Right(parsedExpr) =>
          val names: List[String] = collectIdentifiers(parsedExpr)
          names.forall((name: String) =>
            name.matches("[a-zA-Z_][a-zA-Z0-9_]*")
          )
        case Left(_) => true
      }
    }
    prop
  }

  property("P4 dot chains are right-associated") {
    val genNames: Gen[List[String]] = for {
      size: Int <- Gen.choose(2, 5)
      names: List[String] <- Gen.listOfN(size, genIdentifier)
    } yield names
    val prop: Prop = Prop.forAll(genNames) { (names: List[String]) =>
      val chain: String = names.mkString(".")
      val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
        DerivedExprParser.parse(chain)
      val expected: DerivedExpr = buildDotChain(names, List.fill(names.size)(false))
      parsed == Right(expected)
    }
    prop
  }

  property("P5 parse consumes full input") {
    val prop: Prop = Prop.forAll(genExprString) { (exprString: String) =>
      val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
        DerivedExprParser.parse(exprString)
      parsed match {
        case Right(parsedExpr) =>
          val printed: String = exprToString(parsedExpr)
          printed.length == exprString.trim.length
        case Left(_) => true
      }
    }
    prop
  }

  property("P6 wildcard projection requires sub-expression") {
    val prop: Prop = Prop.forAll(genExpr) { (expr: DerivedExpr) =>
      val exprString: String = exprToString(expr)
      val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
        DerivedExprParser.parse(exprString)
      parsed match {
        case Right(parsedExpr) =>
          def check(expr: DerivedExpr): Boolean = expr match {
            case DerivedExpr.WildcardProjection(_, projected) =>
              exprToString(projected).nonEmpty
            case DerivedExpr.SubExpr(left, right) =>
              check(left) && check(right)
            case DerivedExpr.Flatten(source) => check(source)
            case DerivedExpr.Identifier(_, _) => true
            case DerivedExpr.Current => true
            case DerivedExpr.Literal(_) => true
            case DerivedExpr.FilterExpr(source, predicate) =>
              check(source) && checkPredicate(predicate)
            case DerivedExpr.FunctionCall(_, args) =>
              args.forall((arg: ExprArg) => checkArg(arg))
            case DerivedExpr.PipeExpr(left, right) =>
              check(left) && check(right)
            case DerivedExpr.IndexExpr(source, _) => check(source)
          }
          def checkPredicate(predicate: PredicateExpr): Boolean = predicate match {
            case PredicateExpr.Comparison(left, _, right) =>
              check(left) && check(right)
            case PredicateExpr.AndPred(left, right) =>
              checkPredicate(left) && checkPredicate(right)
            case PredicateExpr.OrPred(left, right) =>
              checkPredicate(left) && checkPredicate(right)
            case PredicateExpr.NotPred(inner) => checkPredicate(inner)
            case PredicateExpr.LiteralPred(_) => true
            case PredicateExpr.ExprPred(expr) => check(expr)
          }
          def checkArg(arg: ExprArg): Boolean = arg match {
            case ExprArg.ExprValue(value) => check(value)
            case ExprArg.ExprRef(value) => check(value)
          }
          check(parsedExpr)
        case Left(_) => true
      }
    }
    prop
  }

  property("P7 optionality resolution preserves structure") {
    val genNames: Gen[List[String]] = for {
      size: Int <- Gen.choose(1, 4)
      names: List[String] <- Gen.listOfN(size, genModelIdentifier)
    } yield names
    val genOptionals: Gen[List[Boolean]] = for {
      size: Int <- Gen.choose(1, 4)
      flags: List[Boolean] <- Gen.listOfN(size, Gen.oneOf(true, false))
    } yield flags
    val prop: Prop = Prop.forAll(genNames, genOptionals) {
      (names: List[String], optionals: List[Boolean]) =>
        val aligned: List[Boolean] = optionals.take(names.size) ++
          List.fill(math.max(0, names.size - optionals.size))(false)
        val expr: DerivedExpr = buildDotChain(names, aligned)
        val nested: (Model, StructureShape) = buildNestedStructure(names, aligned)
        val model: Model = nested._1
        val root: StructureShape = nested._2
        val ir: SmithyToIR = new SmithyToIR(model, "test")
        val resolved: DerivedExpr = ir.resolveExprOptionality(expr, root)
        stripOptional(resolved) == stripOptional(expr)
    }
    prop
  }

  property("P8 optionality reflects model requiredness") {
    val genNames: Gen[List[String]] = for {
      size: Int <- Gen.choose(1, 4)
      names: List[String] <- Gen.listOfN(size, genModelIdentifier)
    } yield names
    val genOptionals: Gen[List[Boolean]] = for {
      size: Int <- Gen.choose(1, 4)
      flags: List[Boolean] <- Gen.listOfN(size, Gen.oneOf(true, false))
    } yield flags
    val prop: Prop = Prop.forAll(genNames, genOptionals) {
      (names: List[String], optionals: List[Boolean]) =>
        val aligned: List[Boolean] = optionals.take(names.size) ++
          List.fill(math.max(0, names.size - optionals.size))(false)
        val expr: DerivedExpr = buildDotChain(names, aligned)
        val nested: (Model, StructureShape) = buildNestedStructure(names, aligned)
        val model: Model = nested._1
        val root: StructureShape = nested._2
        val ir: SmithyToIR = new SmithyToIR(model, "test")
        val resolved: DerivedExpr = ir.resolveExprOptionality(expr, root)
        val resolvedNames: List[(String, Boolean)] =
          collectIdentifiersWithOptional(resolved)
        resolvedNames.map(_._2) == aligned
    }
    prop
  }

  property("P9 optionality is monotonic through SubExpr") {
    val genNames: Gen[List[String]] = for {
      size: Int <- Gen.choose(2, 4)
      names: List[String] <- Gen.listOfN(size, genModelIdentifier)
    } yield names
    val genOptionals: Gen[List[Boolean]] = for {
      size: Int <- Gen.choose(2, 4)
      flags: List[Boolean] <- Gen.listOfN(size, Gen.oneOf(true, false))
    } yield flags
    val prop: Prop = Prop.forAll(genNames, genOptionals) {
      (names: List[String], optionals: List[Boolean]) =>
        val aligned: List[Boolean] = optionals.take(names.size) ++
          List.fill(math.max(0, names.size - optionals.size))(false)
        val expr: DerivedExpr = buildDotChain(names, aligned)
        val nested: (Model, StructureShape) = buildNestedStructure(names, aligned)
        val model: Model = nested._1
        val root: StructureShape = nested._2
        val ir: SmithyToIR = new SmithyToIR(model, "test")
        val resolved: DerivedExpr = ir.resolveExprOptionality(expr, root)
        val resultOptional: Boolean = ir.isExprResultOptional(resolved)
        val expected: Boolean = aligned.contains(true)
        resultOptional == expected
    }
    prop
  }

  property("P10 balanced parentheses") {
    val prop: Prop = Prop.forAll(genExprWithOptional) { (expr: DerivedExpr) =>
      val code: String = compileExpr(expr, "source")
      balancedParens(code)
    }
    prop
  }

  property("P11 source variable appears exactly once") {
    val prop: Prop = Prop.forAll(genExprWithOptional) { (expr: DerivedExpr) =>
      val sentinel: String = "SOURCEVAR"
      val code: String = compileExpr(expr, sentinel)
      countSubstring(code, sentinel) == 1
    }
    prop
  }

  property("P12 optional expressions contain map/flatMap") {
    val prop: Prop = Prop.forAll(genExprWithOptional) { (expr: DerivedExpr) =>
      if (requiresOptionalMapping(expr)) {
        val code: String = compileExpr(expr, "source")
        code.contains(".map(") || code.contains(".flatMap(")
      } else true
    }
    prop
  }

  property("P13 non-optional non-projection expressions are plain dot chains") {
    val genDotChain: Gen[DerivedExpr] = for {
      size: Int <- Gen.choose(1, 4)
      names: List[String] <- Gen.listOfN(size, genIdentifier)
    } yield buildDotChain(names, List.fill(names.size)(false))
    val prop: Prop = Prop.forAll(genDotChain) { (expr: DerivedExpr) =>
      val optionalResult: Boolean = dummySmithyToIr.isExprResultOptional(expr)
      val code: String = compileExpr(expr, "source")
      if (!optionalResult && !hasWildcard(expr) && !hasFlatten(expr)) {
        !code.contains(".map(") &&
        !code.contains(".flatMap(") &&
        !code.contains(".flatten")
      } else true
    }
    prop
  }

  property("P14 wildcard projection always produces map") {
    val prop: Prop = Prop.forAll(genExprWithOptional) { (expr: DerivedExpr) =>
      if (hasWildcard(expr)) {
        val code: String = compileExpr(expr, "source")
        code.contains(".map(")
      } else true
    }
    prop
  }

  property("P15 flatten always produces flatten") {
    val prop: Prop = Prop.forAll(genExprWithOptional) { (expr: DerivedExpr) =>
      if (hasFlatten(expr)) {
        val code: String = compileExpr(expr, "source")
        code.contains(".flatten")
      } else true
    }
    prop
  }

  property("P16 map/flatMap count equals optional prefix identifiers") {
    val genChain: Gen[(DerivedExpr, Int)] = for {
      size: Int <- Gen.choose(2, 5)
      names: List[String] <- Gen.listOfN(size, genIdentifier)
      flags: List[Boolean] <- Gen.listOfN(size, Gen.oneOf(true, false))
    } yield {
      val expr: DerivedExpr = buildDotChain(names, flags)
      val expected: Int = flags.dropRight(1).count((b: Boolean) => b)
      (expr, expected)
    }
    val prop: Prop = Prop.forAll(genChain) { (pair: (DerivedExpr, Int)) =>
      val expr: DerivedExpr = pair._1
      val expected: Int = pair._2
      val code: String = compileExpr(expr, "source")
      val mapCount: Int = countSubstring(code, ".map(") + countSubstring(code, ".flatMap(")
      mapCount == expected
    }
    prop
  }

  property("P17 optional source wildcard projection produces nested map") {
    val source: DerivedExpr = DerivedExpr.Identifier("items", true)
    val projected: DerivedExpr = DerivedExpr.Identifier("name", false)
    val expr: DerivedExpr = DerivedExpr.WildcardProjection(source, projected)
    val code: String = compileExpr(expr, "source")
    code.contains(".map(_.map(")
  }

  property("P18 optional source flatten produces map flatten") {
    val source: DerivedExpr = DerivedExpr.Identifier("nested", true)
    val expr: DerivedExpr = DerivedExpr.Flatten(source)
    val code: String = compileExpr(expr, "source")
    code.contains(".map(_.flatten)")
  }

  property("P19-21 collision avoidance invariants") {
    val genDc: Gen[DerivedConstructor] = for {
      sourceNames: List[String] <- Gen.listOfN(2, genIdentifierUpper)
      paramNames: List[String] <- Gen.listOfN(2, genIdentifier)
    } yield {
      val sources: List[DerivedSource] = sourceNames.zip(paramNames).map {
        case (sourceName: String, paramName: String) =>
          DerivedSource(
            sourceName = sourceName,
            sourceType = Type.Ref("test", sourceName),
            paramName = paramName
          )
      }
      val fieldExpressions: List[(String, String, DerivedExpr)] = List(
        ("field", paramNames.head, DerivedExpr.Identifier("value"))
      )
      val extraParams: List[Field] = List(
        Field(
          name = "extra",
          tpe = Type.PrimitiveType(Primitive.String),
          modifier = Field.Modifier(true, false, None),
          originalIndex = 0
        )
      )
      DerivedConstructor(sources, fieldExpressions, extraParams)
    }
    val prop: Prop = Prop.forAll(genDc) { (dc: DerivedConstructor) =>
      val product: Product = Product(
        shapeId = ShapeId.from("test#Product"),
        name = "Product",
        fields = List.empty,
        mixins = List.empty,
        recursive = false,
        hints = List.empty,
        isMixin = false,
        referenceConstructors = List.empty,
        derivedConstructors = List(dc)
      )
      val unit: CompilationUnit = CompilationUnit(
        rawNamespace = "test",
        declarations = List(product),
        rendererConfig = Renderer.Config(false, "_", false)
      )
      val updated: CompilationUnit = CollisionAvoidance(unit)
      val updatedProduct: Product = updated.declarations.collect {
        case p: Product => p
      }.head
      val updatedDc: DerivedConstructor = updatedProduct.derivedConstructors.head
      val p19: Boolean = updatedDc.sources.forall { (src: DerivedSource) =>
        val head: Char = src.sourceName.head
        head.isUpper || src.sourceName.startsWith("_")
      }
      val p20: Boolean = updatedDc.sources.forall { (src: DerivedSource) =>
        val head: Char = src.paramName.head
        head.isLower || src.paramName.startsWith("_")
      }
      val paramNames: Set[String] = updatedDc.sources.map(_.paramName).toSet
      val p21: Boolean = updatedDc.fieldExpressions.forall {
        case (_, paramName: String, _) => paramNames.contains(paramName)
      }
      p19 && p20 && p21
    }
    prop
  }

  property("P22-24 constructor shape invariants") {
    val genDc: Gen[DerivedConstructor] = for {
      sourceNames: List[String] <- Gen.listOfN(2, genIdentifierUpper)
      paramNames: List[String] <- Gen.listOfN(2, genIdentifier)
      fieldCount: Int <- Gen.choose(1, 3)
    } yield {
      val sources: List[DerivedSource] = sourceNames.zip(paramNames).map {
        case (sourceName: String, paramName: String) =>
          DerivedSource(
            sourceName = sourceName,
            sourceType = Type.Ref("test", sourceName),
            paramName = paramName
          )
      }
      val fieldExpressions: List[(String, String, DerivedExpr)] =
        List.tabulate(fieldCount) { (idx: Int) =>
          val fieldName: String = s"field$idx"
          (fieldName, paramNames.head, DerivedExpr.Identifier("value"))
        }
      val extraParams: List[Field] = List(
        Field(
          name = "extra",
          tpe = Type.PrimitiveType(Primitive.String),
          modifier = Field.Modifier(true, false, None),
          originalIndex = 0
        )
      )
      DerivedConstructor(sources, fieldExpressions, extraParams)
    }
    val prop: Prop = Prop.forAll(genDc) { (dc: DerivedConstructor) =>
      val fields: List[Field] = dc.fieldExpressions.map {
        case (fieldName: String, _, _) =>
          Field(
            name = fieldName,
            tpe = Type.PrimitiveType(Primitive.String),
            modifier = Field.Modifier(true, false, None),
            originalIndex = 0
          )
      }
      val product: Product = Product(
        shapeId = ShapeId.from("test#Product"),
        name = "Product",
        fields = fields,
        mixins = List.empty,
        recursive = false,
        hints = List.empty,
        isMixin = false,
        referenceConstructors = List.empty,
        derivedConstructors = List(dc)
      )
      val unit: CompilationUnit = CompilationUnit(
        rawNamespace = "test",
        declarations = List(product),
        rendererConfig = Renderer.Config(false, "_", false)
      )
      val results: List[Renderer.Result] = Renderer(unit)
      val content: String = results.head.content
      val defLine: String = content.linesIterator
        .find((line: String) => line.contains("def from"))
        .getOrElse("")
      val paramsPart: String =
        defLine.dropWhile((c: Char) => c != '(').drop(1).takeWhile((c: Char) => c != ')')
      val params: List[String] =
        if (paramsPart.trim.isEmpty) List.empty
        else paramsPart.split(",").toList
      val fieldAssignmentsPart: String =
        defLine.substring(defLine.lastIndexOf('(') + 1, defLine.lastIndexOf(')'))
      val assignments: List[String] =
        if (fieldAssignmentsPart.trim.isEmpty) List.empty
        else fieldAssignmentsPart.split(",").toList
      val p22: Boolean = params.size == dc.sources.size + dc.extraParams.size
      val p23: Boolean = assignments.size == dc.fieldExpressions.size + dc.extraParams.size
      val expectedName: String = "from" + dc.sources.map(_.sourceName).mkString("And")
      val p24: Boolean = defLine.contains(s"def $expectedName")
      p22 && p23 && p24
    }
    prop
  }

  property("P25 empty field expressions produce no constructor") {
    val genMissing: Gen[String] =
      genIdentifier.suchThat((name: String) => name != "present")
    val prop: Prop = Prop.forAll(genMissing) { (missing: String) =>
      val smithy: String =
        s"""
           |$$version: "2.0"
           |
           |namespace test
           |
           |use smithy4s.meta#derivedFrom
           |
           |structure Source {
           |  @required
           |  present: String
           |}
           |
           |@derivedFrom([{ source: Source, mappings: { target: "$missing" } }])
           |structure Target {
           |  @required
           |  target: String
           |}
           |""".stripMargin
      val contents: Iterable[String] = TestUtils.generateScalaCode(smithy).values
      !contents.exists((content: String) => content.contains("def fromSource"))
    }
    prop
  }

  property("P26 optionality guard consistency") {
    val prop: Prop = Prop.forAll(genModelIdentifier) { (name: String) =>
      val shapeName: String = name.capitalize
      val addressName: String = s"${shapeName}Address"
      val personName: String = s"${shapeName}Person"
      val targetName: String = s"${shapeName}RequiredTarget"
      val smithy: String =
        s"""
           |$$version: "2.0"
           |
           |namespace test
           |
           |use smithy4s.meta#derivedFrom
           |
           |structure $addressName {
           |  @required
           |  city: String
           |}
           |
           |structure $personName {
           |  @required
           |  name: String
           |  address: $addressName
           |}
           |
           |@derivedFrom([{ source: $personName, mappings: { city: "address.city" } }])
           |structure $targetName {
           |  @required
           |  city: String
           |}
           |""".stripMargin
      val contents: Iterable[String] = TestUtils.generateScalaCode(smithy).values
      !contents.exists((content: String) => content.contains("def from"))
    }
    prop
  }

  property("P27 validation implies structural soundness") {
    val modelAndShape: (Model, StructureShape) = buildValidationModel()
    val model: Model = modelAndShape._1
    val root: StructureShape = modelAndShape._2
    val ir: SmithyToIR = new SmithyToIR(model, "test")
    val prop: Prop = Prop.forAll(genExpr) { (expr: DerivedExpr) =>
      val exprString: String = exprToString(expr)
      val result: Either[String, Unit] = ir.validateExpr(expr, root, exprString)
      result match {
        case Right(_) => structuralCheck(expr, root, model)
        case Left(_)  => true
      }
    }
    prop
  }

  property("P28 pipe is left-associative") {
    val prop: Prop = Prop.forAll(genIdentifier, genIdentifier, genIdentifier) {
      (first: String, second: String, third: String) =>
        val exprString: String = s"$first | $second | $third"
        val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
          DerivedExprParser.parse(exprString)
        val expected: DerivedExpr = DerivedExpr.PipeExpr(
          DerivedExpr.PipeExpr(
            DerivedExpr.Identifier(first),
            DerivedExpr.Identifier(second)
          ),
          DerivedExpr.Identifier(third)
        )
        parsed == Right(expected)
    }
    prop
  }

  property("P29 pipe has lower precedence than dot chains") {
    val genNames: Gen[(List[String], List[String])] = for {
      left: List[String] <- Gen.listOfN(2, genIdentifier)
      right: List[String] <- Gen.listOfN(2, genIdentifier)
    } yield (left, right)
    val prop: Prop = Prop.forAll(genNames) {
      (names: (List[String], List[String])) =>
        val leftNames: List[String] = names._1
        val rightNames: List[String] = names._2
        val exprString: String =
          s"${leftNames.mkString(".")} | ${rightNames.mkString(".")}" 
        val parsed: Either[DerivedExprParser.ParseError, DerivedExpr] =
          DerivedExprParser.parse(exprString)
        val expectedLeft: DerivedExpr =
          buildDotChain(leftNames, List.fill(leftNames.size)(false))
        val expectedRight: DerivedExpr =
          buildDotChain(rightNames, List.fill(rightNames.size)(false))
        val expected: DerivedExpr =
          DerivedExpr.PipeExpr(expectedLeft, expectedRight)
        parsed == Right(expected)
    }
    prop
  }

  property("P30 index rendering uses last/apply") {
    val genOptional: Gen[Boolean] = Gen.oneOf(true, false)
    val prop: Prop = Prop.forAll(genOptional, genIndexLiteral) {
      (isOptional: Boolean, index: Int) =>
        val source: DerivedExpr = DerivedExpr.Identifier("items", isOptional)
        val expr: DerivedExpr = DerivedExpr.IndexExpr(source, index)
        val code: String = compileExpr(expr, "source")
        if (index == -1)
          code.contains(".last") || code.contains("list.last")
        else
          code.contains(s"($index)") || code.contains(s"list($index)")
    }
    prop
  }

  property("P31 pipe rendering introduces stage boundary") {
    val genOptional: Gen[Boolean] = Gen.oneOf(true, false)
    val prop: Prop = Prop.forAll(genOptional) { (isOptional: Boolean) =>
      val left: DerivedExpr = DerivedExpr.Identifier("left", isOptional)
      val right: DerivedExpr = DerivedExpr.Identifier("right", false)
      val expr: DerivedExpr = DerivedExpr.PipeExpr(left, right)
      val code: String = compileExpr(expr, "source")
      if (isOptional)
        code.contains(".map(") || code.contains(".flatMap(")
      else
        code.contains("val _pipe0")
    }
    prop
  }
}
