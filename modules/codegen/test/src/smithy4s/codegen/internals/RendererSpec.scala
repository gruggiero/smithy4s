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
import software.amazon.smithy.model.Model
import software.amazon.smithy.model.shapes.EnumShape
import software.amazon.smithy.model.shapes.StructureShape

final class RendererSpec extends munit.ScalaCheckSuite {
  import TestUtils._

  test("list member hints should be preserved") {
    val smithy =
      """
        |$version: "2.0"
        |
        |namespace smithy4s
        |
        |list ListWithMemberHints {
        |  @documentation("listFoo")
        |  @deprecated
        |  member: String
        |}
        |""".stripMargin

    val contents = generateScalaCode(smithy).values
    val definition =
      contents.find(_.contains("object ListWithMemberHints")) match {
        case None =>
          fail(
            "No generated scala file contains valid ListWithMemberHints definition"
          )
        case Some(code) => code
      }

    val memberSchemaString =
      """string.addMemberHints(smithy.api.Deprecated(message = None, since = None), smithy.api.Documentation("listFoo"))"""
    val requiredString =
      s"""val underlyingSchema: Schema[List[String]] = list($memberSchemaString)"""
    assert(definition.contains(requiredString))
  }

  test("map member hints should be preserved") {
    val smithy =
      """
        |$version: "2.0"
        |
        |namespace smithy4s
        |
        |map MapWithMemberHints {
        |  @documentation("mapFoo")
        |  key: String
        |
        |  @documentation("mapBar")
        |  @deprecated
        |  value: Integer
        |}
        |""".stripMargin

    val contents = generateScalaCode(smithy).values
    val definition =
      contents.find(_.contains("object MapWithMemberHints")) match {
        case None =>
          fail(
            "No generated scala file contains valid MapWithMemberHints definition"
          )
        case Some(code) => code
      }

    val keySchemaString =
      """string.addMemberHints(smithy.api.Documentation("mapFoo"))"""
    val valueSchemaString =
      """int.addMemberHints(smithy.api.Deprecated(message = None, since = None), smithy.api.Documentation("mapBar"))"""
    val requiredString =
      s"""val underlyingSchema: Schema[Map[String, Int]] = map($keySchemaString, $valueSchemaString)"""
    assert(definition.contains(requiredString))
  }

  test("enum trait hints should be preserved") {
    val smithy = s"""
                    |$$version: "2.0"
                    |namespace smithy4s
                    |
                    |@documentation("this is an enum Suit")
                    |@enum([
                    |{
                    |  value: "DIAMOND",
                    |  name: "DIAMOND",
                    |  documentation: "this is a DIAMOND"
                    |},
                    |{
                    |  value: "HAERT",
                    |  name: "HAERT",
                    |  documentation: "this is a HAERT",
                    |  deprecated: true
                    |},
                    |{
                    |  value: "HEART",
                    |  name: "HEART",
                    |  documentation: "this is a HEART"
                    |},
                    |{
                    |  value: "CLUB",
                    |  name: "CLUB"
                    |},
                    |{
                    |  value: "SPADE"
                    |  name: "SPADE"
                    |}
                    |])
                    |string Suit
                    |
                    |""".stripMargin
    val contents = generateScalaCode(smithy).values
    val definition =
      contents.find(content =>
        content.contains("sealed abstract class Suit") && content.contains(
          "object Suit extends Enumeration[Suit]"
        )
      ) match {
        case None =>
          fail(
            "enum must be rendered as a sealed abstract class and its companion object"
          )
        case Some(code) => code
      }
    val classDoc = """/** this is an enum Suit
                     |  * 
                     |  * @param DIAMOND
                     |  *   this is a DIAMOND
                     |  * @param HAERT
                     |  *   this is a HAERT
                     |  * @param HEART
                     |  *   this is a HEART
                     |  */""".stripMargin
    val diamondWithDocRendered =
      List(
        """case object DIAMOND extends Suit("DIAMOND", "DIAMOND", 0, Hints.empty)""",
        """override val hints: Hints = Hints(smithy.api.Documentation("this is a DIAMOND")).lazily"""
      )
    // NOTE: enum trait and enum shape are not 100% compatible. For example, enum trait doesn't support deprecated$since and deprecated$message.
    val haertWithDeprecationAndDocRendered = List(
      "/** this is a HAERT */",
      "@deprecated",
      """case object HAERT extends Suit("HAERT", "HAERT", 1, Hints.empty)""",
      """override val hints: Hints = Hints(smithy.api.Deprecated(message = None, since = None), smithy.api.Documentation("this is a HAERT")).lazily"""
    )

    assert(
      definition.contains(classDoc),
      "generated class must hold documentation"
    )
    assert(
      diamondWithDocRendered.forall(definition.contains),
      "DIAMOND variant must hold hints from `@enum` trait"
    )
    assert(
      haertWithDeprecationAndDocRendered.forall(definition.contains),
      "variants generated from `@enum` trait must hold hints, but deprecation hint cannot support message and since properties."
    )
    assert(
      !definition.contains("smithy.api.Enum"),
      "smithy.api.Enum must be discarded"
    )

  }

  test("unnamed enum trait can be rendered as enum") {
    val smithy = """
                   |
                   |$version: "2.0"
                   |
                   |namespace smithy4s
                   |
                   |@enum([
                   |{
                   |  value: "HEAD"
                   |},
                   |{
                   |  value: "t:a$i\\l"
                   |}
                   |])
                   |string Coin
                   |""".stripMargin
    val contents = generateScalaCode(smithy).values
    val definition =
      contents.find(content =>
        content.contains("sealed abstract class Coin") && content.contains(
          "object Coin extends Enumeration[Coin]"
        )
      ) match {
        case None =>
          fail(
            "enum must be rendered as a sealed abstract class and its companion object"
          )
        case Some(code) => code
      }
    assert(
      definition.contains(
        """case object HEAD extends Coin("HEAD", "HEAD", 0, Hints.empty)"""
      ),
      "enum trait value without name must be rendered as enum variant"
    )
    assert(
      definition.contains(
        """case object TAIL extends Coin(s"t:a$$i\\l", "TAIL", 1, Hints.empty)"""
      ),
      "enum trait value without name but with non alphanumeric value must be rendered as enum variant"
    )
  }

  test("enum hints should be preserved") {
    val smithy = """
                   |$version: "2.0"
                   |
                   |namespace smithy4s
                   |
                   |@documentation("this is an enum Suit")
                   |enum Suit {
                   |  @documentation("this is a DIAMOND")
                   |  DIAMOND
                   |  /// this is a HAERT
                   |  @deprecated(since:"0.0.0", message: "typo")
                   |  HAERT
                   |  /// this is a HEART
                   |  HEART
                   |  CLUB
                   |  SPADE
                   |}
                   |
                   |""".stripMargin
    val contents = generateScalaCode(smithy).values
    val definition =
      contents.find(content =>
        content.contains("sealed abstract class Suit") && content.contains(
          "object Suit extends Enumeration[Suit]"
        )
      ) match {
        case None =>
          fail(
            "enum must be rendered as a sealed abstract class and its companion object"
          )
        case Some(code) => code
      }
    val classDoc = """/** this is an enum Suit
                     |  * 
                     |  * @param DIAMOND
                     |  *   this is a DIAMOND
                     |  * @param HAERT
                     |  *   this is a HAERT
                     |  * @param HEART
                     |  *   this is a HEART
                     |  */""".stripMargin
    val diamondWithDocRendered =
      """  case object DIAMOND extends Suit("DIAMOND", "DIAMOND", 0, Hints.empty) {
        |    override val hints: Hints = Hints(smithy.api.Documentation("this is a DIAMOND")).lazily
        |  }""".stripMargin
    val haertWithDeprecationAndDocRendered =
      """|  /** this is a HAERT */
         |  @deprecated(message = "typo", since = "0.0.0")
         |  case object HAERT extends Suit("HAERT", "HAERT", 1, Hints.empty) {
         |    override val hints: Hints = Hints(smithy.api.Deprecated(message = Some("typo"), since = Some("0.0.0")), smithy.api.Documentation("this is a HAERT")).lazily
         |  }""".stripMargin

    assert(
      definition.contains(classDoc),
      "generated class must hold documentation for itself and variants with doc hint."
    )
    assert(
      definition.contains(diamondWithDocRendered),
      "DIAMOND variant must hold hints from `@enum` trait"
    )
    assert(
      definition.contains(haertWithDeprecationAndDocRendered),
      "variants generated from enum shape must hold hints and deprecation hint must keep message and since properties."
    )
  }

  test("structure must generate final case class") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s
        |
        |structure GetObjectInput {
        |  key: String
        |}
        |""".stripMargin

    val contents: Iterable[String] = generateScalaCode(smithy).values
    val requiredString: String =
      "final case class GetObjectInput(key: Option[String] = None)"
    val caseClass: Option[String] =
      contents.find((content: String) => content.contains(requiredString))

    assert(caseClass.isDefined)
  }

  test("resource reference constructors are skipped (resource shapes have no Scala type)") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |resource City {
        |  identifiers: {
        |    cityId: CityId
        |  }
        |}
        |
        |string CityId
        |
        |@references([
        |  { resource: City }
        |])
        |structure CitySummaryImplicit {
        |  @required
        |  cityId: CityId
        |  @required
        |  name: String
        |}
        |""".stripMargin

    val contents: Iterable[String] = generateScalaCode(smithy).values

    val noConstructor: Boolean = !contents.exists((content: String) =>
      content.contains("def fromCity")
    )

    assert(noConstructor)
  }

  test("structure reference constructors with implicit field mapping") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |structure ExternalProduct {
        |  @required
        |  productId: String
        |  @required
        |  name: String
        |  @required
        |  price: Float
        |}
        |
        |@references([
        |  { resource: ExternalProduct }
        |])
        |structure OurProduct {
        |  @required
        |  productId: String
        |  @required
        |  name: String
        |  @required
        |  inStock: Boolean
        |}
        |""".stripMargin

    val model: software.amazon.smithy.model.Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val expectedSnippets: List[String] = List(
      "def fromExternalProduct(externalproduct: ExternalProduct, inStock: Boolean): OurProduct",
      "OurProduct(productId = externalproduct.productId, name = externalproduct.name, inStock = inStock)"
    )

    val allPresent: Boolean = expectedSnippets.forall((snippet: String) =>
      contents.exists((content: String) => content.contains(snippet))
    )

    assert(allPresent)
  }

  test("structure reference constructors with explicit field mapping") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |structure ExternalProduct {
        |  @required
        |  productId: String
        |  @required
        |  name: String
        |}
        |
        |@references([
        |  { resource: ExternalProduct, ids: { productId: "itemId" } }
        |])
        |structure OurProduct {
        |  @required
        |  itemId: String
        |  @required
        |  name: String
        |  @required
        |  inStock: Boolean
        |}
        |""".stripMargin

    val model: software.amazon.smithy.model.Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val expectedSnippets: List[String] = List(
      "def fromExternalProduct(externalproduct: ExternalProduct, name: String, inStock: Boolean): OurProduct",
      "OurProduct(itemId = externalproduct.productId, name = name, inStock = inStock)"
    )

    val allPresent: Boolean = expectedSnippets.forall((snippet: String) =>
      contents.exists((content: String) => content.contains(snippet))
    )

    assert(allPresent)
  }

  test("structure reference constructors exclude optional unmapped fields") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |structure ExternalProduct {
        |  @required
        |  productId: String
        |  @required
        |  name: String
        |}
        |
        |@references([
        |  { resource: ExternalProduct }
        |])
        |structure OurProduct {
        |  @required
        |  productId: String
        |  @required
        |  name: String
        |  metadata: String
        |}
        |""".stripMargin

    val model: software.amazon.smithy.model.Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val expectedSnippets: List[String] = List(
      "def fromExternalProduct(externalproduct: ExternalProduct): OurProduct"
    )

    val unexpectedSnippets: List[String] = List(
      "metadata: String"
    )

    val allPresent: Boolean = expectedSnippets.forall((snippet: String) =>
      contents.exists((content: String) => content.contains(snippet))
    )

    val nonePresent: Boolean = unexpectedSnippets.forall((snippet: String) =>
      !contents.exists((content: String) =>
        content.contains(s"def fromExternalProduct") && content.contains(s"fromExternalProduct(externalproduct: ExternalProduct, $snippet)")
      )
    )

    assert(allPresent && nonePresent)
  }

  test("mixed resource and structure references only generates structure constructors") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |resource City {
        |  identifiers: {
        |    cityId: CityId
        |  }
        |}
        |
        |string CityId
        |
        |structure ExternalProduct {
        |  @required
        |  productId: String
        |  @required
        |  name: String
        |}
        |
        |@references([
        |  { resource: City },
        |  { resource: ExternalProduct }
        |])
        |structure MixedRef {
        |  @required
        |  cityId: CityId
        |  @required
        |  productId: String
        |  @required
        |  name: String
        |}
        |""".stripMargin

    val model: software.amazon.smithy.model.Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasStructureConstructor: Boolean = contents.exists((content: String) =>
      content.contains("def fromExternalProduct(externalproduct: ExternalProduct")
    )

    val noResourceConstructor: Boolean = !contents.exists((content: String) =>
      content.contains("def fromCity")
    )

    assert(hasStructureConstructor && noResourceConstructor)
  }

  test("union should generate final case classes") {
    val smithy =
      """
        |$version: "2.0"
        |
        |namespace smithy4s
        |
        |union Foo {
        | int: Integer,
        | str: String
        |}
        |""".stripMargin

    val contents = generateScalaCode(smithy).values
    val requiredIntCase = "final case class IntCase(int: Int)"
    val requiredStrCase = "final case class StrCase(str: String)"

    assert(contents.exists(_.contains(requiredIntCase)))
    assert(contents.exists(_.contains(requiredStrCase)))
  }

  test("unspecified members of deprecated trait are rendered as N/A") {
    val smithy =
      """
        |$version: "2.0"
        |
        |namespace smithy4s
        |
        |@deprecated
        |integer MyInt
        |
        |@deprecated(message: "msg")
        |string MyString
        |
        |@deprecated(since: "0.0.0")
        |boolean MyBool
        |""".stripMargin

    val contents = generateScalaCode(smithy).values
    assert(
      contents.exists(
        _.contains("""@deprecated(message = "N/A", since = "N/A")""")
      )
    )
    assert(
      contents.exists(
        _.contains("""@deprecated(message = "msg", since = "N/A")""")
      )
    )
    assert(
      contents.exists(
        _.contains("""@deprecated(message = "N/A", since = "0.0.0")""")
      )
    )
  }
  test(
    "service annotated with @generateServiceProduct also generates a service product"
  ) {
    val smithy =
      """
        |$version: "2.0"
        |
        |namespace smithy4s
        |
        |use smithy4s.meta#generateServiceProduct
        |
        |@generateServiceProduct
        |service MyService {
        |  version: "1.0.0"
        |}
        |""".stripMargin

    val contents = generateScalaCode(smithy).values

    List(
      "trait MyServiceProductGen",
      "object MyServiceProductGen extends ServiceProduct[MyServiceProductGen]",
      "object MyServiceGen extends Service.Mixin[MyServiceGen, MyServiceOperation] with ServiceProduct.Mirror[MyServiceGen]",
      "  type Prod[F[_, _, _, _, _]] = MyServiceProductGen[F]\n" +
        "  val serviceProduct: ServiceProduct.Aux[MyServiceProductGen, MyServiceGen] = MyServiceProductGen"
    ).foreach(str => assert(contents.exists(_.contains(str))))
  }
  test(
    "service not annotated with @generateServiceProduct doesn't generate any extra code"
  ) {
    val smithy = """
                   |$version: "2.0"
                   |
                   |namespace smithy4s
                   |
                   |service MyService {
                   |  version: "1.0.0"
                   |}
                   |""".stripMargin

    val contents = generateScalaCode(smithy).values

    assert(!contents.exists(_.contains("ServiceProduct")))
  }
  test(
    "string literal not containing $ is rendered as an uninterpolated string"
  ) {
    val smithy = """
                   |$version: "2.0"
                   |
                   |namespace smithy4s
                   |
                   |@documentation("foo bar")
                   |string MyString
                   |""".stripMargin

    val contents = generateScalaCode(smithy).values

    assert(contents.exists(_.contains("smithy.api.Documentation(\"foo bar\")")))
  }
  test(
    "string literal containing $ is rendered as an interpolated string with $ escaped as $$"
  ) {
    val smithy = """
                   |$version: "2.0"
                   |
                   |namespace smithy4s
                   |
                   |@documentation("foo $bar")
                   |string MyString
                   |""".stripMargin

    val contents = generateScalaCode(smithy).values

    assert(
      contents.exists(_.contains("smithy.api.Documentation(s\"foo $$bar\")"))
    )
  }

  test(
    "string literal containing /* is rendered as a string with * escaped as &ast;"
  ) {
    val smithy = """
                   |$version: "2.0"
                   |
                   |namespace smithy4s
                   |
                   |@documentation("/*")
                   |string MyString
                   |""".stripMargin

    val contents = generateScalaCode(smithy).values

    assert(contents.exists(_.contains("/** /&ast; */")))
    assert(contents.exists(_.contains("""smithy.api.Documentation("/*")""")))
  }

  test("trait with subcomponent targeting smithy.api#Unit") {
    val smithy =
      """
        |$version: "2"
        |
        |namespace input
        |
        |@trait
        |union myTrait {
        |    u: Unit
        |}
        |
        |@myTrait(u: {
        |
        |})
        |string Example
        |""".stripMargin

    val contents = generateScalaCode(smithy).values

    assert(
      contents.exists(
        _.contains(
          "sealed trait MyTrait extends scala.Product with scala.Serializable"
        )
      )
    )
  }

  test(
    "generated code of a shape that is applied @scalaImports should contain imports"
  ) {

    val structure =
      """
        |$version: "2.0"
        |
        |namespace smithy4s
        |
        |use smithy4s.meta#scalaImports
        |
        |apply smithy4s#MyStruct @scalaImports(
        |  ["smithy4s.providers._"]
        |)
        |
        |structure MyStruct {
        | str: String
        |}
        |""".stripMargin

    val service =
      """
        |$version: "2.0"
        |
        |namespace smithy4s
        |
        |use smithy4s.meta#scalaImports
        |
        |apply smithy4s#MyService @scalaImports(
        |  ["smithy4s.providers._"]
        |)
        |
        |
        |service MyService {
        |  version: "1.0.0"
        |}
        |""".stripMargin

    val union =
      """
        |$version: "2.0"
        |
        |namespace smithy4s
        |
        |use smithy4s.meta#scalaImports
        |
        |apply smithy4s#MyUnion @scalaImports(
        |  ["smithy4s.providers._"]
        |)
        |
        |union MyUnion {
        | int: Integer,
        | str: String
        |}
        |""".stripMargin

    val myEnum =
      """
        |$version: "2.0"
        |
        |namespace smithy4s
        |
        |use smithy4s.meta#scalaImports
        |
        |apply smithy4s#MyEnum @scalaImports(
        |  ["smithy4s.providers._"]
        |)
        |
        |enum MyEnum {
        | Right = "right"
        | Left = "left"
        |}
        |""".stripMargin

    List(structure, service, union, myEnum).foreach { smithy =>
      val contents = generateScalaCode(smithy).values

      assert(
        contents.exists(_.contains("import smithy4s.providers._")),
        "generated code should contain imports"
      )
    }

  }

  test("mix refinement and scalaImports work") {

    val smithy =
      """
        |$version: "2.0"
        |
        |namespace smithy4s
        |
        |use smithy4s.meta#refinement
        |use smithy4s.meta#scalaImports
        |
        |@trait(selector: "integer")
        |structure SizeFormat { }
        |
        |apply smithy4s#SizeFormat @refinement(
        |  targetType: "smithy4s.types.Natural"
        |  providerImport: "smithy4s.providers._"
        |)
        |
        |@SizeFormat
        |integer Size
        |
        |structure Input {
        |
        |@range(min: 1, max: 100)
        |size: Size
        |
        |}
        |
        |apply smithy4s#Input @scalaImports(
        |  ["smithy4s.providers._"]
        |)
        |""".stripMargin

    val allContents = generateScalaCode(smithy)

    assert(
      allContents("smithy4s.Size").contains("import smithy4s.providers._"),
      "generated code should contain imports"
    )

    assert(
      allContents("smithy4s.Input").contains("import smithy4s.providers._"),
      "generated code should contain imports"
    )

  }

  property("enumeration order is preserved") {

    // custom input to avoid scalacheck shrinking
    case class Input(identifiers: List[String])
    Prop.forAll(
      Gen
        .nonEmptyListOf(Gen.identifier.map(_.toUpperCase()))
        .map(_.distinct)
        .map(Input(_))
    ) { input =>
      import input.identifiers
      val builder = EnumShape.builder().id("input#MyEnum")
      identifiers.foreach(id => builder.addMember(id, id))
      val enumShape = builder.build()
      val unitShape = StructureShape.builder().id("smithy.api#Unit").build()

      val model = Model.builder().addShapes(unitShape, enumShape).build()

      val allContents = generateScalaCode(model)
      allContents.values.exists { fileContent =>
        val cleanLines = fileContent.linesIterator
          .map(_.trim().replace(",", "")) // removing whitespace and commas
          .toList

        cleanLines.containsSlice(identifiers)
      }
    }
  }

  test("newtype with constraint and validateNewtype annotation") {
    val smithy = """
                   |$version: "2"
                   |
                   |namespace smithy4s.example
                   |
                   |use smithy4s.meta#validateNewtype
                   |
                   |@length(min: 1, max: 10)
                   |@validateNewtype
                   |string MyValidatedString
                   |
                   |structure ValidatedFoo {
                   |  mvs: MyValidatedString
                   |}
                   |""".stripMargin

    val contents = generateScalaCode(smithy).values

    assert(
      contents.exists(
        _.contains("object MyValidatedString extends ValidatedNewtype[String]")
      )
    )
    assert(
      contents.exists(
        _.contains(
          "final case class ValidatedFoo(mvs: Option[MyValidatedString] = None)"
        )
      )
    )
  }

  // regression test for https://github.com/disneystreaming/smithy4s/issues/1655
  test("validated newtypes force creation of a package object") {
    val smithy =
      """$version: "2"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#validateNewtype
        |
        |@validateNewtype
        |@length(min: 1)
        |string SomeValidatedNewtype
        |""".stripMargin

    val files = generateScalaCode(smithy).keySet

    assert(
      files.contains("smithy4s.example.package"),
      files.toString + " should contain smithy4s.example.package"
    )

  }

  test("derived constructor: simple field access") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Source {
        |  @required
        |  name: String
        |  @required
        |  age: Integer
        |}
        |
        |@derivedFrom([{
        |  source: Source,
        |  mappings: {
        |    name: "name"
        |  }
        |}])
        |structure NameOnly {
        |  @required
        |  name: String
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasConstructor: Boolean = contents.exists((content: String) =>
      content.contains("def fromSource(source: Source")
    )
    assert(hasConstructor, "Should generate fromSource constructor")

    val hasFieldAccess: Boolean = contents.exists((content: String) =>
      content.contains("source.name")
    )
    assert(hasFieldAccess, "Should access source.name")
  }

  test("derived constructor: nested sub-expression") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Address {
        |  @required
        |  city: String
        |  @required
        |  zip: String
        |}
        |
        |structure Customer {
        |  @required
        |  name: String
        |  @required
        |  address: Address
        |}
        |
        |@derivedFrom([{
        |  source: Customer,
        |  mappings: {
        |    city: "address.city"
        |  }
        |}])
        |structure CustomerCity {
        |  @required
        |  city: String
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasNestedAccess: Boolean = contents.exists((content: String) =>
      content.contains("customer.address.city")
    )
    assert(hasNestedAccess, "Should generate nested access customer.address.city")
  }

  test("derived constructor: field renaming") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Source {
        |  @required
        |  orderId: String
        |  @required
        |  name: String
        |}
        |
        |@derivedFrom([{
        |  source: Source,
        |  mappings: {
        |    id: "orderId"
        |  }
        |}])
        |structure Renamed {
        |  @required
        |  id: String
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasRenamedField: Boolean = contents.exists((content: String) =>
      content.contains("id = source.orderId")
    )
    assert(hasRenamedField, "Should generate id = source.orderId")
  }

  test("derived constructor: extra required params") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Source {
        |  @required
        |  name: String
        |}
        |
        |@derivedFrom([{
        |  source: Source,
        |  mappings: {
        |    name: "name"
        |  }
        |}])
        |structure WithExtra {
        |  @required
        |  name: String
        |  @required
        |  rating: Integer
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasExtraParam: Boolean = contents.exists((content: String) =>
      content.contains("def fromSource(source: Source") &&
      content.contains("rating: Int")
    )
    assert(hasExtraParam, "Should include rating as extra parameter")
  }

  test("derived constructor: optional unmapped field excluded") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Source {
        |  @required
        |  name: String
        |}
        |
        |@derivedFrom([{
        |  source: Source,
        |  mappings: {
        |    name: "name"
        |  }
        |}])
        |structure WithOptional {
        |  @required
        |  name: String
        |  notes: String
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasConstructor: Boolean = contents.exists((content: String) =>
      content.contains("def fromSource(source: Source): WithOptional")
    )
    assert(hasConstructor, "Should generate fromSource constructor")

    val constructorLineHasNoNotes: Boolean = contents.exists((content: String) =>
      content.linesIterator.exists((line: String) =>
        line.contains("def fromSource") && !line.contains("notes")
      )
    )
    assert(constructorLineHasNoNotes, "fromSource signature should not include optional notes")
  }

  test("derived constructor: list wildcard projection") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Item {
        |  @required
        |  name: String
        |  @required
        |  price: Float
        |}
        |
        |list ItemList {
        |  member: Item
        |}
        |
        |structure Order {
        |  @required
        |  items: ItemList
        |}
        |
        |list StringList {
        |  member: String
        |}
        |
        |@derivedFrom([{
        |  source: Order,
        |  mappings: {
        |    names: "items[*].name"
        |  }
        |}])
        |structure ItemNames {
        |  @required
        |  names: StringList
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasMapProjection: Boolean = contents.exists((content: String) =>
      content.contains("order.items.map(_.name)")
    )
    assert(hasMapProjection, "Should generate order.items.map(_.name)")
  }

  test("derived constructor: filter expression") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Item {
        |  @required
        |  status: String
        |}
        |
        |structure Order {
        |  @required
        |  items: ItemList
        |}
        |
        |list ItemList {
        |  member: Item
        |}
        |
        |@derivedFrom([{
        |  source: Order,
        |  mappings: {
        |    activeItems: "items[?status == 'active']"
        |  }
        |}])
        |structure ActiveOrder {
        |  @required
        |  activeItems: ItemList
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasFilter: Boolean = contents.exists((content: String) =>
      content.contains("order.items.filter(_.status == \"active\")")
    )
    assert(hasFilter, "Should generate order.items.filter(_.status == \"active\")")
  }

  test("derived constructor: filter then project") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Item {
        |  @required
        |  status: String
        |  @required
        |  name: String
        |}
        |
        |structure Order {
        |  @required
        |  items: ItemList
        |}
        |
        |list ItemList {
        |  member: Item
        |}
        |
        |list StringList {
        |  member: String
        |}
        |
        |@derivedFrom([{
        |  source: Order,
        |  mappings: {
        |    activeNames: "items[?status == 'active'][*].name"
        |  }
        |}])
        |structure ActiveNames {
        |  @required
        |  activeNames: StringList
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasFilterThenProject: Boolean = contents.exists((content: String) =>
      content.contains("order.items.filter(_.status == \"active\").map(_.name)")
    )
    assert(
      hasFilterThenProject,
      "Should generate order.items.filter(_.status == \"active\").map(_.name)"
    )
  }

  test("derived constructor: filter compound predicate") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Item {
        |  @required
        |  status: String
        |  @required
        |  quantity: Integer
        |}
        |
        |structure Order {
        |  @required
        |  items: ItemList
        |}
        |
        |list ItemList {
        |  member: Item
        |}
        |
        |@derivedFrom([{
        |  source: Order,
        |  mappings: {
        |    filteredItems: "items[?(status == 'active' && quantity > `3`) || status == 'pending']"
        |  }
        |}])
        |structure FilteredOrder {
        |  @required
        |  filteredItems: ItemList
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasCompoundFilter: Boolean = contents.exists { (content: String) =>
      val normalized: String = content.replaceAll("\\s+", " ")
      normalized.contains("order.items.filter(") &&
      normalized.contains("status == \"active\"") &&
      normalized.contains("quantity > 3") &&
      normalized.contains("status == \"pending\"") &&
      normalized.contains("&&") &&
      normalized.contains("||")
    }
    assert(
      hasCompoundFilter,
      "Should generate order.items.filter((_.status == \"active\" && _.quantity > 3) || _.status == \"pending\")"
    )
  }

  test("derived constructor: length and sum functions") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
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
        |structure Order {
        |  @required
        |  items: ItemList
        |}
        |
        |structure Summary {
        |  @required
        |  itemCount: Integer
        |  @required
        |  totalPrice: Integer
        |}
        |
        |@derivedFrom([{
        |  source: Order,
        |  mappings: {
        |    itemCount: "length(items)",
        |    totalPrice: "sum(items[*].price)"
        |  }
        |}])
        |structure OrderSummary {
        |  @required
        |  itemCount: Integer
        |  @required
        |  totalPrice: Integer
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasLength: Boolean = contents.exists((content: String) =>
      content.contains("order.items.size")
    )
    val hasSum: Boolean = contents.exists((content: String) =>
      content.contains("order.items.map(_.price).sum")
    )
    assert(hasLength, "Should generate order.items.size")
    assert(hasSum, "Should generate order.items.map(_.price).sum")
  }

  test("derived constructor: sort_by with expression reference") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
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
        |structure Order {
        |  @required
        |  items: ItemList
        |}
        |
        |@derivedFrom([{
        |  source: Order,
        |  mappings: {
        |    sortedItems: "sort_by(items, &price)"
        |  }
        |}])
        |structure SortedOrder {
        |  @required
        |  sortedItems: ItemList
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasSortBy: Boolean = contents.exists((content: String) =>
      content.contains("order.items.sortBy(x => x.price)")
    )
    assert(hasSortBy, "Should generate order.items.sortBy(x => x.price)")
  }

  test("derived constructor: join function") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |list StringList {
        |  member: String
        |}
        |
        |structure Order {
        |  @required
        |  tags: StringList
        |}
        |
        |@derivedFrom([{
        |  source: Order,
        |  mappings: {
        |    tagString: "join(',', tags)"
        |  }
        |}])
        |structure TagSummary {
        |  @required
        |  tagString: String
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasJoin: Boolean = contents.exists((content: String) =>
      content.contains("order.tags.mkString(\",\")")
    )
    assert(hasJoin, "Should generate order.tags.mkString(\",\")")
  }

  test("derived constructor: pipe with index") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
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
        |structure Order {
        |  @required
        |  items: ItemList
        |}
        |
        |structure FirstItemName {
        |  @required
        |  name: String
        |}
        |
        |@derivedFrom([{
        |  source: Order,
        |  mappings: {
        |    name: "items[*].name | [0]"
        |  }
        |}])
        |structure FirstItemNameDerived {
        |  @required
        |  name: String
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasPipe: Boolean = contents.exists { (content: String) =>
      content.contains("val _pipe0 = order.items.map(_.name)") &&
      content.contains("_pipe0(0)")
    }
    assert(hasPipe, "Should generate intermediate val for pipe and apply index")
  }

  test("derived constructor: pipe with function") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Item {
        |  @required
        |  active: Boolean
        |}
        |
        |list ItemList {
        |  member: Item
        |}
        |
        |structure Order {
        |  @required
        |  items: ItemList
        |}
        |
        |structure ActiveCount {
        |  @required
        |  count: Integer
        |}
        |
        |@derivedFrom([{
        |  source: Order,
        |  mappings: {
        |    count: "items[?active] | length(@)"
        |  }
        |}])
        |structure ActiveCountDerived {
        |  @required
        |  count: Integer
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasPipe: Boolean = contents.exists { (content: String) =>
      content.contains("val _pipe0 = order.items.filter(_.active)") &&
      content.contains("_pipe0.size")
    }
    assert(hasPipe, "Should generate intermediate val and apply length")
  }

  test("derived constructor: nested wildcard projection") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Details {
        |  @required
        |  category: String
        |}
        |
        |structure Item {
        |  @required
        |  details: Details
        |}
        |
        |list ItemList {
        |  member: Item
        |}
        |
        |structure Order {
        |  @required
        |  items: ItemList
        |}
        |
        |list StringList {
        |  member: String
        |}
        |
        |@derivedFrom([{
        |  source: Order,
        |  mappings: {
        |    categories: "items[*].details.category"
        |  }
        |}])
        |structure ItemCategories {
        |  @required
        |  categories: StringList
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasNestedProjection: Boolean = contents.exists((content: String) =>
      content.contains("order.items.map(_.details.category)")
    )
    assert(hasNestedProjection, "Should generate order.items.map(_.details.category)")
  }

  test("derived constructor: custom parameter name via as") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Source {
        |  @required
        |  name: String
        |}
        |
        |@derivedFrom([{
        |  source: Source,
        |  as: "s",
        |  mappings: {
        |    name: "name"
        |  }
        |}])
        |structure CustomParam {
        |  @required
        |  name: String
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasCustomParam: Boolean = contents.exists((content: String) =>
      content.contains("def fromSource(s: Source") &&
      content.contains("s.name")
    )
    assert(hasCustomParam, "Should use custom parameter name 's'")
  }

  test("derived constructor: multi-source derivation") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Order {
        |  @required
        |  orderId: String
        |}
        |
        |structure Customer {
        |  @required
        |  email: String
        |}
        |
        |@derivedFrom([
        |  {
        |    source: Order,
        |    as: "order",
        |    mappings: {
        |      id: "orderId"
        |    }
        |  },
        |  {
        |    source: Customer,
        |    as: "customer",
        |    mappings: {
        |      email: "email"
        |    }
        |  }
        |])
        |structure OrderWithEmail {
        |  @required
        |  id: String
        |  @required
        |  email: String
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasCombinedConstructor: Boolean = contents.exists((content: String) =>
      content.contains("def fromOrderAndCustomer(order: Order") &&
      content.contains("customer: Customer")
    )
    assert(hasCombinedConstructor, "Should generate combined fromOrderAndCustomer constructor")

    val hasOrderField: Boolean = contents.exists((content: String) =>
      content.contains("order.orderId")
    )
    assert(hasOrderField, "Should access order.orderId")

    val hasCustomerField: Boolean = contents.exists((content: String) =>
      content.contains("customer.email")
    )
    assert(hasCustomerField, "Should access customer.email")
  }

  test("derived constructor: optional member generates map chain") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Address {
        |  @required
        |  city: String
        |}
        |
        |structure Person {
        |  @required
        |  name: String
        |  address: Address
        |}
        |
        |@derivedFrom([{
        |  source: Person,
        |  mappings: {
        |    city: "address.city"
        |  }
        |}])
        |structure PersonCity {
        |  city: String
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasMapChain: Boolean = contents.exists((content: String) =>
      content.contains("person.address.map(_.city)")
    )
    assert(hasMapChain, "Should generate person.address.map(_.city) for optional address")
  }

  test("derived constructor: missing field expression is dropped") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Source {
        |  @required
        |  name: String
        |}
        |
        |@derivedFrom([{
        |  source: Source,
        |  mappings: {
        |    value: "nonExistent"
        |  }
        |}])
        |structure BadField {
        |  @required
        |  value: String
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasNoConstructor: Boolean = !contents.exists((content: String) =>
      content.contains("def fromSource")
    )
    assert(hasNoConstructor, "Should not generate constructor when expression references non-existent field")
  }

  test("derived constructor: wildcard on non-list is dropped") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Inner {
        |  @required
        |  value: String
        |}
        |
        |structure Source {
        |  @required
        |  inner: Inner
        |}
        |
        |list StringList {
        |  member: String
        |}
        |
        |@derivedFrom([{
        |  source: Source,
        |  mappings: {
        |    values: "inner[*].value"
        |  }
        |}])
        |structure BadWildcard {
        |  @required
        |  values: StringList
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasNoConstructor: Boolean = !contents.exists((content: String) =>
      content.contains("def fromSource")
    )
    assert(hasNoConstructor, "Should not generate constructor when [*] applied to non-list")
  }

  test("derived constructor: flatten on non-nested-list is dropped") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |list StringList {
        |  member: String
        |}
        |
        |structure Source {
        |  @required
        |  items: StringList
        |}
        |
        |@derivedFrom([{
        |  source: Source,
        |  mappings: {
        |    flat: "items[]"
        |  }
        |}])
        |structure BadFlatten {
        |  @required
        |  flat: StringList
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasNoConstructor: Boolean = !contents.exists((content: String) =>
      content.contains("def fromSource")
    )
    assert(hasNoConstructor, "Should not generate constructor when [] applied to non-nested list")
  }

  test("derived constructor: flatten nested list") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |list StringList {
        |  member: String
        |}
        |
        |list NestedList {
        |  member: StringList
        |}
        |
        |structure Source {
        |  @required
        |  nested: NestedList
        |}
        |
        |@derivedFrom([{
        |  source: Source,
        |  mappings: {
        |    flat: "nested[]"
        |  }
        |}])
        |structure Flattened {
        |  @required
        |  flat: StringList
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasFlatten: Boolean = contents.exists((content: String) =>
      content.contains("source.nested.flatten")
    )
    assert(hasFlatten, "Should generate source.nested.flatten")
  }

  test("derived constructor: type mismatch is dropped") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Source {
        |  @required
        |  orderId: String
        |}
        |
        |@derivedFrom([{
        |  source: Source,
        |  mappings: {
        |    count: "orderId"
        |  }
        |}])
        |structure TypeMismatch {
        |  @required
        |  count: Integer
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasNoConstructor: Boolean = !contents.exists((content: String) =>
      content.contains("def fromSource")
    )
    assert(hasNoConstructor, "Should not generate constructor when expression type doesn't match target field type")
  }

  test("derived constructor: nested optional chain generates correct map/flatMap") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Inner {
        |  @required
        |  value: String
        |}
        |
        |structure Middle {
        |  inner: Inner
        |}
        |
        |structure Outer {
        |  middle: Middle
        |}
        |
        |@derivedFrom([{
        |  source: Outer,
        |  mappings: {
        |    value: "middle.inner.value"
        |  }
        |}])
        |structure DeepOptional {
        |  value: String
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasCorrectChain: Boolean = contents.exists((content: String) =>
      content.contains("outer.middle.flatMap(_.inner.map(_.value))")
    )
    assert(hasCorrectChain, "Should generate outer.middle.flatMap(_.inner.map(_.value)) for nested optional chain")
  }

  test("derived constructor: optional source with wildcard projection") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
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
        |list StringList {
        |  member: String
        |}
        |
        |structure Source {
        |  items: ItemList
        |}
        |
        |@derivedFrom([{
        |  source: Source,
        |  mappings: {
        |    names: "items[*].name"
        |  }
        |}])
        |structure OptionalProjection {
        |  names: StringList
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasCorrectProjection: Boolean = contents.exists((content: String) =>
      content.contains("source.items.map(_.map(_.name))")
    )
    assert(hasCorrectProjection, "Should generate source.items.map(_.map(_.name)) when source list is optional")
  }

  test("derived constructor: optional source with flatten") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |list StringList {
        |  member: String
        |}
        |
        |list NestedList {
        |  member: StringList
        |}
        |
        |structure Source {
        |  nested: NestedList
        |}
        |
        |@derivedFrom([{
        |  source: Source,
        |  mappings: {
        |    flat: "nested[]"
        |  }
        |}])
        |structure OptionalFlatten {
        |  flat: StringList
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasCorrectFlatten: Boolean = contents.exists((content: String) =>
      content.contains("source.nested.map(_.flatten)")
    )
    assert(hasCorrectFlatten, "Should generate source.nested.map(_.flatten) when source list is optional")
  }

  test("derived constructor: optional expression to required target is dropped") {
    val smithy: String =
      """
        |$version: "2.0"
        |
        |namespace smithy4s.example
        |
        |use smithy4s.meta#derivedFrom
        |
        |structure Address {
        |  @required
        |  city: String
        |}
        |
        |structure Person {
        |  @required
        |  name: String
        |  address: Address
        |}
        |
        |@derivedFrom([{
        |  source: Person,
        |  mappings: {
        |    city: "address.city"
        |  }
        |}])
        |structure RequiredFromOptional {
        |  @required
        |  city: String
        |}
        |""".stripMargin

    val model: Model = TestUtils.loadModel(smithy)
    val contents: Iterable[String] = generateScalaCode(model).values

    val hasNoConstructor: Boolean = !contents.exists((content: String) =>
      content.contains("def fromPerson")
    )
    assert(hasNoConstructor, "Should not generate constructor when optional expression maps to required target field")
  }
}
