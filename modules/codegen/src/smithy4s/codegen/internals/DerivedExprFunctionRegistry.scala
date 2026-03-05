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

import software.amazon.smithy.model.shapes.ShapeType

private[internals] object DerivedExprFunctionRegistry {

  sealed trait FunctionArgType

  object FunctionArgType {
    case object AnyType extends FunctionArgType
    case object StringType extends FunctionArgType
    case object BooleanType extends FunctionArgType
    case object NumberType extends FunctionArgType
    case object ComparableType extends FunctionArgType
    case class ListType(member: FunctionArgType) extends FunctionArgType
    case class MapType(value: FunctionArgType) extends FunctionArgType
    case class OneOf(types: List[FunctionArgType]) extends FunctionArgType
  }

  sealed trait FunctionReturnType

  object FunctionReturnType {
    case class FixedPrimitive(shapeType: ShapeType) extends FunctionReturnType
    case class SameAsArg(index: Int) extends FunctionReturnType
    case class ElementOfList(index: Int) extends FunctionReturnType
    case class ListOfListArg(index: Int) extends FunctionReturnType
    case class ListOfMapKeys(index: Int) extends FunctionReturnType
    case class ListOfMapValues(index: Int) extends FunctionReturnType
    case class ListOfExprRef(index: Int) extends FunctionReturnType
  }

  case class FunctionParam(
      name: String,
      argType: FunctionArgType,
      allowsExprRef: Boolean,
      exprRefSourceIndex: Option[Int]
  )

  case class FunctionSignature(
      name: String,
      params: List[FunctionParam],
      returnType: FunctionReturnType
  )

  private val anyParam: FunctionParam =
    FunctionParam("value", FunctionArgType.AnyType, allowsExprRef = false, None)

  private val stringParam: FunctionParam =
    FunctionParam(
      "value",
      FunctionArgType.StringType,
      allowsExprRef = false,
      None
    )

  private val listNumberParam: FunctionParam =
    FunctionParam(
      "values",
      FunctionArgType.ListType(FunctionArgType.NumberType),
      allowsExprRef = false,
      None
    )

  private val listComparableParam: FunctionParam =
    FunctionParam(
      "values",
      FunctionArgType.ListType(FunctionArgType.ComparableType),
      allowsExprRef = false,
      None
    )

  private val listStringParam: FunctionParam =
    FunctionParam(
      "values",
      FunctionArgType.ListType(FunctionArgType.StringType),
      allowsExprRef = false,
      None
    )

  private val mapAnyParam: FunctionParam =
    FunctionParam(
      "values",
      FunctionArgType.MapType(FunctionArgType.AnyType),
      allowsExprRef = false,
      None
    )

  private val listParamAllowRef: FunctionParam =
    FunctionParam(
      "values",
      FunctionArgType.ListType(FunctionArgType.AnyType),
      allowsExprRef = false,
      None
    )

  private val exprRefComparableParam: FunctionParam =
    FunctionParam(
      "expr",
      FunctionArgType.ComparableType,
      allowsExprRef = true,
      Some(0)
    )

  private val exprRefAnyParam: FunctionParam =
    FunctionParam(
      "expr",
      FunctionArgType.AnyType,
      allowsExprRef = true,
      Some(0)
    )

  private val collectionParam: FunctionParam =
    FunctionParam(
      "values",
      FunctionArgType.OneOf(
        List(
          FunctionArgType.ListType(FunctionArgType.AnyType),
          FunctionArgType.StringType,
          FunctionArgType.MapType(FunctionArgType.AnyType)
        )
      ),
      allowsExprRef = false,
      None
    )

  val registry: Map[String, FunctionSignature] = Map(
    "length" -> FunctionSignature(
      "length",
      List(collectionParam),
      FunctionReturnType.FixedPrimitive(ShapeType.INTEGER)
    ),
    "sum" -> FunctionSignature(
      "sum",
      List(listNumberParam),
      FunctionReturnType.ElementOfList(0)
    ),
    "avg" -> FunctionSignature(
      "avg",
      List(listNumberParam),
      FunctionReturnType.FixedPrimitive(ShapeType.FLOAT)
    ),
    "min" -> FunctionSignature(
      "min",
      List(listComparableParam),
      FunctionReturnType.ElementOfList(0)
    ),
    "max" -> FunctionSignature(
      "max",
      List(listComparableParam),
      FunctionReturnType.ElementOfList(0)
    ),
    "min_by" -> FunctionSignature(
      "min_by",
      List(listParamAllowRef, exprRefComparableParam),
      FunctionReturnType.ElementOfList(0)
    ),
    "max_by" -> FunctionSignature(
      "max_by",
      List(listParamAllowRef, exprRefComparableParam),
      FunctionReturnType.ElementOfList(0)
    ),
    "sort_by" -> FunctionSignature(
      "sort_by",
      List(listParamAllowRef, exprRefComparableParam),
      FunctionReturnType.ListOfListArg(0)
    ),
    "reverse" -> FunctionSignature(
      "reverse",
      List(
        FunctionParam(
          "values",
          FunctionArgType.OneOf(
            List(
              FunctionArgType.ListType(FunctionArgType.AnyType),
              FunctionArgType.StringType
            )
          ),
          allowsExprRef = false,
          None
        )
      ),
      FunctionReturnType.SameAsArg(0)
    ),
    "contains" -> FunctionSignature(
      "contains",
      List(
        FunctionParam(
          "values",
          FunctionArgType.OneOf(
            List(
              FunctionArgType.ListType(FunctionArgType.AnyType),
              FunctionArgType.StringType
            )
          ),
          allowsExprRef = false,
          None
        ),
        anyParam
      ),
      FunctionReturnType.FixedPrimitive(ShapeType.BOOLEAN)
    ),
    "join" -> FunctionSignature(
      "join",
      List(stringParam, listStringParam),
      FunctionReturnType.FixedPrimitive(ShapeType.STRING)
    ),
    "keys" -> FunctionSignature(
      "keys",
      List(mapAnyParam),
      FunctionReturnType.ListOfMapKeys(0)
    ),
    "values" -> FunctionSignature(
      "values",
      List(mapAnyParam),
      FunctionReturnType.ListOfMapValues(0)
    ),
    "starts_with" -> FunctionSignature(
      "starts_with",
      List(stringParam, stringParam),
      FunctionReturnType.FixedPrimitive(ShapeType.BOOLEAN)
    ),
    "ends_with" -> FunctionSignature(
      "ends_with",
      List(stringParam, stringParam),
      FunctionReturnType.FixedPrimitive(ShapeType.BOOLEAN)
    ),
    "to_string" -> FunctionSignature(
      "to_string",
      List(anyParam),
      FunctionReturnType.FixedPrimitive(ShapeType.STRING)
    ),
    "map" -> FunctionSignature(
      "map",
      List(listParamAllowRef, exprRefAnyParam),
      FunctionReturnType.ListOfExprRef(1)
    )
  )
}
