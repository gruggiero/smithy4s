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

import alloy.StructurePatternTrait
import cats.data.NonEmptyList
import cats.implicits._
import smithy4s.meta.AdtMemberTrait
import smithy4s.meta.AdtTrait
import smithy4s.meta.ErrorMessageTrait
import smithy4s.meta.GenerateOpticsTrait
import smithy4s.meta.GenerateServiceProductTrait
import smithy4s.meta.IndexedSeqTrait
import smithy4s.meta.NoStackTraceTrait
import smithy4s.meta.PackedInputsTrait
import smithy4s.meta.RefinementTrait
import smithy4s.meta.ScalaImportsTrait
import smithy4s.meta.TypeclassTrait
import smithy4s.meta.ValidateNewtypeTrait
import smithy4s.meta.VectorTrait
import software.amazon.smithy.aws.traits.ServiceTrait
import software.amazon.smithy.model.Model
import software.amazon.smithy.model.knowledge.TopDownIndex
import software.amazon.smithy.model.node._
import software.amazon.smithy.model.selector.PathFinder
import software.amazon.smithy.model.shapes._
import software.amazon.smithy.model.traits.DefaultTrait
import software.amazon.smithy.model.traits.RequiredTrait
import software.amazon.smithy.model.traits.TimestampFormatTrait
import software.amazon.smithy.model.traits._

import java.time.Instant
import java.time.ZonedDateTime
import java.time.format.DateTimeFormatterBuilder
import java.time.temporal.ChronoField
import java.util.Locale
import java.util.UUID
import java.util.concurrent.ConcurrentHashMap
import scala.annotation.nowarn
import scala.jdk.CollectionConverters._
import scala.util.Try

import Type.Alias
import smithy4s.meta.BincompatFriendlyTrait
import smithy4s.meta.BincompatAddedTrait

private[codegen] object SmithyToIR {

  def apply(
      model: Model,
      namespace: String
  ): CompilationUnit = {
    val smithyToIR = new SmithyToIR(model, namespace)
    PostProcessor(
      CompilationUnit(namespace, smithyToIR.allDecls, smithyToIR.rendererConfig)
    )
  }

  private[codegen] def prettifyName(
      maybeSdkId: Option[String],
      shapeName: String
  ): String = {
    maybeSdkId
      .map(_.replaceAll("\\s+", ""))
      .getOrElse(shapeName)
  }

}

private[codegen] class SmithyToIR(
    model: Model,
    namespace: String
) {

  private val finder = PathFinder.create(model)

  // Contains mixins of the given shape that have matching fields.
  private val mixinsOfCache = new ConcurrentHashMap[ShapeId, Set[ShapeId]]()

  val allShapes =
    model
      .shapes()
      .iterator()
      .asScala
      .toList

  val rendererConfig = Renderer.Config.load(model.getMetadata().asScala.toMap)

  private sealed trait DefaultRenderMode
  private object DefaultRenderMode {
    case object Full extends DefaultRenderMode
    case object OptionOnly extends DefaultRenderMode
    case object NoDefaults extends DefaultRenderMode

    def fromString(str: String): Option[DefaultRenderMode] = str match {
      case "FULL"        => Some(Full)
      case "OPTION_ONLY" => Some(OptionOnly)
      case "NONE"        => Some(NoDefaults)
      case _             => None
    }
  }

  private def literalTypeCompatibleWithShape(
      literalType: LiteralType,
      targetShape: Shape
  ): Boolean = {
    val targetKind: ComparisonKind =
      toComparisonKind(PredicateValueType.ShapeValue(targetShape))
    literalType match {
      case LiteralType.StringLiteralType =>
        targetKind == ComparisonKind.StringKind
      case LiteralType.NumberLiteralType =>
        targetKind == ComparisonKind.NumericKind
      case LiteralType.BooleanLiteralType =>
        targetKind == ComparisonKind.BooleanKind
    }
  }

  private def shapeForPrimitiveType(
      shapeType: ShapeType
  ): Option[Shape] = {
    val shapeId: ShapeId = shapeType match {
      case ShapeType.BOOLEAN => ShapeId.from("smithy.api#Boolean")
      case ShapeType.STRING  => ShapeId.from("smithy.api#String")
      case ShapeType.INTEGER => ShapeId.from("smithy.api#Integer")
      case ShapeType.DOUBLE  => ShapeId.from("smithy.api#Double")
      case ShapeType.LONG    => ShapeId.from("smithy.api#Long")
      case ShapeType.FLOAT   => ShapeId.from("smithy.api#Float")
      case ShapeType.SHORT   => ShapeId.from("smithy.api#Short")
      case ShapeType.BYTE    => ShapeId.from("smithy.api#Byte")
      case ShapeType.BIG_DECIMAL => ShapeId.from("smithy.api#BigDecimal")
      case ShapeType.BIG_INTEGER => ShapeId.from("smithy.api#BigInteger")
      case _ => ShapeId.from("smithy.api#String")
    }
    model.getShape(shapeId).asScala
  }

  private def shapeForLiteralType(
      literalType: LiteralType
  ): Option[Shape] = literalType match {
    case LiteralType.StringLiteralType =>
      shapeForPrimitiveType(ShapeType.STRING)
    case LiteralType.NumberLiteralType =>
      shapeForPrimitiveType(ShapeType.DOUBLE)
    case LiteralType.BooleanLiteralType =>
      shapeForPrimitiveType(ShapeType.BOOLEAN)
  }

  private def buildListShape(memberTarget: ShapeId): ListShape = {
    val listId: ShapeId =
      ShapeId.fromParts(
        "smithy4s.codegen",
        s"DerivedExprListOf${memberTarget.getName()}"
      )
    val memberId: ShapeId =
      ShapeId.fromParts(listId.getNamespace(), listId.getName(), "member")
    ListShape
      .builder()
      .id(listId)
      .member(
        MemberShape
          .builder()
          .id(memberId)
          .target(memberTarget)
          .build()
      )
      .build()
  }

  private def resolveExprValueType(
      expr: DerivedExpr,
      contextStructure: Option[StructureShape],
      currentShape: Option[Shape],
      exprString: String
  ): Either[String, FunctionValueType] = expr match {
    case DerivedExpr.Identifier(_, _) | DerivedExpr.SubExpr(_, _) =>
      contextStructure match {
        case None =>
          val exprName: String = exprToString(expr)
          Left(
            s"expression '$exprString': function argument '$exprName' requires a structure element type"
          )
        case Some(struct: StructureShape) =>
          resolveExprTargetShape(expr, struct) match {
            case Some(target: Shape) =>
              Right(FunctionValueType.ShapeValue(target))
            case None =>
              val exprName: String = exprToString(expr)
              Left(
                s"expression '$exprString': function argument '$exprName' cannot resolve its type"
              )
          }
      }
    case DerivedExpr.Current =>
      currentShape match {
        case Some(shape: Shape) =>
          Right(FunctionValueType.ShapeValue(shape))
        case None =>
          contextStructure match {
            case Some(struct: StructureShape) =>
              Right(FunctionValueType.ShapeValue(struct))
            case None =>
              Left(
                s"expression '$exprString': '@' cannot be resolved without a context shape"
              )
          }
      }
    case DerivedExpr.Literal(literal: LiteralExpr) =>
      Right(FunctionValueType.LiteralValue(literalType(literal)))
    case DerivedExpr.FunctionCall(name: String, args: List[ExprArg]) =>
      resolveFunctionCallValueType(
        name,
        args,
        contextStructure,
        currentShape,
        exprString
      )
    case _ =>
      resolveExprTargetShapeWithContext(expr, contextStructure, currentShape) match {
        case Some(target: Shape) =>
          Right(FunctionValueType.ShapeValue(target))
        case None =>
          val exprName: String = exprToString(expr)
          Left(
            s"expression '$exprString': function argument '$exprName' cannot resolve its type"
          )
      }
  }

  private def resolveListElementShape(
      expr: DerivedExpr,
      contextStructure: Option[StructureShape],
      currentShape: Option[Shape],
      exprString: String
  ): Either[String, Shape] = {
    resolveExprValueType(expr, contextStructure, currentShape, exprString)
      .flatMap {
        case FunctionValueType.ShapeValue(shape: Shape) =>
          shape.asListShape().asScala match {
            case None =>
              val exprName: String = exprToString(expr)
              Left(
                s"expression '$exprString': function argument '$exprName' must be a list"
              )
            case Some(listShape: ListShape) =>
              model.getShape(listShape.getMember().getTarget()).asScala match {
                case None =>
                  val exprName: String = exprToString(expr)
                  Left(
                    s"expression '$exprString': cannot resolve list member type for '$exprName'"
                  )
                case Some(memberShape: Shape) =>
                  Right(memberShape)
              }
          }
        case FunctionValueType.LiteralValue(_) =>
          val exprName: String = exprToString(expr)
          Left(
            s"expression '$exprString': function argument '$exprName' must be a list"
          )
      }
  }

  private def matchesFunctionArgType(
      valueType: FunctionValueType,
      expected: DerivedExprFunctionRegistry.FunctionArgType
  ): Boolean = {
    val result: Boolean = expected match {
      case DerivedExprFunctionRegistry.FunctionArgType.AnyType =>
        true
      case DerivedExprFunctionRegistry.FunctionArgType.StringType =>
        valueType match {
          case FunctionValueType.ShapeValue(shape: Shape) =>
            shape.getType() == ShapeType.STRING
          case FunctionValueType.LiteralValue(LiteralType.StringLiteralType) =>
            true
          case _ => false
        }
      case DerivedExprFunctionRegistry.FunctionArgType.BooleanType =>
        valueType match {
          case FunctionValueType.ShapeValue(shape: Shape) =>
            shape.getType() == ShapeType.BOOLEAN
          case FunctionValueType.LiteralValue(LiteralType.BooleanLiteralType) =>
            true
          case _ => false
        }
      case DerivedExprFunctionRegistry.FunctionArgType.NumberType =>
        valueType match {
          case FunctionValueType.ShapeValue(shape: Shape) =>
            isNumericShape(shape)
          case FunctionValueType.LiteralValue(LiteralType.NumberLiteralType) =>
            true
          case _ => false
        }
      case DerivedExprFunctionRegistry.FunctionArgType.ComparableType =>
        valueType match {
          case FunctionValueType.ShapeValue(shape: Shape) =>
            isNumericShape(shape) || shape.getType() == ShapeType.STRING
          case FunctionValueType.LiteralValue(LiteralType.NumberLiteralType) =>
            true
          case FunctionValueType.LiteralValue(LiteralType.StringLiteralType) =>
            true
          case _ => false
        }
      case DerivedExprFunctionRegistry.FunctionArgType.ListType(member) =>
        valueType match {
          case FunctionValueType.ShapeValue(shape: Shape) =>
            shape.asListShape().asScala match {
              case None => false
              case Some(listShape: ListShape) =>
                val memberShapeOpt: Option[Shape] =
                  model.getShape(listShape.getMember().getTarget()).asScala
                memberShapeOpt match {
                  case None => false
                  case Some(memberShape: Shape) =>
                    matchesFunctionArgType(
                      FunctionValueType.ShapeValue(memberShape),
                      member
                    )
                }
            }
          case _ => false
        }
      case DerivedExprFunctionRegistry.FunctionArgType.MapType(valueTypeExpected) =>
        valueType match {
          case FunctionValueType.ShapeValue(shape: Shape) =>
            shape.asMapShape().asScala match {
              case None => false
              case Some(mapShape: MapShape) =>
                val valueShapeOpt: Option[Shape] =
                  model.getShape(mapShape.getValue().getTarget()).asScala
                valueShapeOpt match {
                  case None => false
                  case Some(valueShape: Shape) =>
                    matchesFunctionArgType(
                      FunctionValueType.ShapeValue(valueShape),
                      valueTypeExpected
                    )
                }
            }
          case _ => false
        }
      case DerivedExprFunctionRegistry.FunctionArgType.OneOf(types) =>
        types.exists { tpe: DerivedExprFunctionRegistry.FunctionArgType =>
          matchesFunctionArgType(valueType, tpe)
        }
    }
    result
  }

  private def resolveFunctionCallValueType(
      name: String,
      args: List[ExprArg],
      contextStructure: Option[StructureShape],
      currentShape: Option[Shape],
      exprString: String
  ): Either[String, FunctionValueType] = {
    val signatureOpt: Option[DerivedExprFunctionRegistry.FunctionSignature] =
      DerivedExprFunctionRegistry.registry.get(name)
    signatureOpt match {
      case None =>
        Left(
          s"expression '$exprString': unknown function '$name'"
        )
      case Some(signature: DerivedExprFunctionRegistry.FunctionSignature) =>
        val params: List[DerivedExprFunctionRegistry.FunctionParam] =
          signature.params
        if (args.length != params.length)
          Left(
            s"expression '$exprString': function '$name' expects ${params.length} arguments but got ${args.length}"
          )
        else {
          val resolved: Either[String, List[FunctionValueType]] =
            args.zip(params).foldLeft(
              Right(List.empty[FunctionValueType]): Either[
                String,
                List[FunctionValueType]
              ]
            ) {
              case (
                    acc: Either[String, List[FunctionValueType]],
                    (arg: ExprArg, param: DerivedExprFunctionRegistry.FunctionParam)
                  ) =>
                acc.flatMap { values: List[FunctionValueType] =>
                  arg match {
                    case ExprArg.ExprValue(valueExpr: DerivedExpr) =>
                      if (param.allowsExprRef)
                        Left(
                          s"expression '$exprString': function '$name' argument '${param.name}' requires an expression reference"
                        )
                      else
                        resolveExprValueType(
                          valueExpr,
                          contextStructure,
                          currentShape,
                          exprString
                        ).flatMap { valueType: FunctionValueType =>
                          if (matchesFunctionArgType(valueType, param.argType))
                            Right(values :+ valueType)
                          else
                            Left(
                              s"expression '$exprString': function '$name' argument '${param.name}' has incompatible type"
                            )
                        }
                    case ExprArg.ExprRef(refExpr: DerivedExpr) =>
                      if (!param.allowsExprRef)
                        Left(
                          s"expression '$exprString': function '$name' argument '${param.name}' does not accept expression references"
                        )
                      else {
                        val sourceIndexOpt: Option[Int] =
                          param.exprRefSourceIndex
                        val sourceArgExprOpt: Option[DerivedExpr] =
                          sourceIndexOpt.flatMap { sourceIndex: Int =>
                            args.lift(sourceIndex).flatMap {
                              case ExprArg.ExprValue(sourceExpr: DerivedExpr) =>
                                Some(sourceExpr)
                              case _ => None
                            }
                          }
                        sourceArgExprOpt match {
                          case None =>
                            Left(
                              s"expression '$exprString': function '$name' argument '${param.name}' requires a list source"
                            )
                          case Some(sourceExpr: DerivedExpr) =>
                            resolveListElementShape(
                              sourceExpr,
                              contextStructure,
                              currentShape,
                              exprString
                            ).flatMap { elementShape: Shape =>
                              val elementStructOpt: Option[StructureShape] =
                                elementShape.asStructureShape().asScala
                              resolveExprValueType(
                                refExpr,
                                elementStructOpt,
                                Some(elementShape),
                                exprString
                              ).flatMap { valueType: FunctionValueType =>
                                if (matchesFunctionArgType(valueType, param.argType))
                                  Right(values :+ valueType)
                                else
                                  Left(
                                    s"expression '$exprString': function '$name' argument '${param.name}' has incompatible type"
                                  )
                              }
                            }
                        }
                      }
                  }
                }
            }
          resolved.flatMap { resolvedArgs: List[FunctionValueType] =>
            val returnType: DerivedExprFunctionRegistry.FunctionReturnType =
              signature.returnType
            returnType match {
              case DerivedExprFunctionRegistry.FunctionReturnType.FixedPrimitive(shapeType) =>
                shapeForPrimitiveType(shapeType) match {
                  case Some(shape: Shape) =>
                    Right(FunctionValueType.ShapeValue(shape))
                  case None =>
                    Left(
                      s"expression '$exprString': function '$name' return type could not be resolved"
                    )
                }
              case DerivedExprFunctionRegistry.FunctionReturnType.SameAsArg(index) =>
                resolvedArgs.lift(index) match {
                  case Some(valueType: FunctionValueType) =>
                    Right(valueType)
                  case None =>
                    Left(
                      s"expression '$exprString': function '$name' return type could not be resolved"
                    )
                }
              case DerivedExprFunctionRegistry.FunctionReturnType.ElementOfList(index) =>
                args.lift(index) match {
                  case Some(ExprArg.ExprValue(listExpr: DerivedExpr)) =>
                    resolveListElementShape(
                      listExpr,
                      contextStructure,
                      currentShape,
                      exprString
                    ).map { memberShape: Shape =>
                      FunctionValueType.ShapeValue(memberShape)
                    }
                  case _ =>
                    Left(
                      s"expression '$exprString': function '$name' requires a list argument"
                    )
                }
              case DerivedExprFunctionRegistry.FunctionReturnType.ListOfListArg(index) =>
                args.lift(index) match {
                  case Some(ExprArg.ExprValue(listExpr: DerivedExpr)) =>
                    resolveExprValueType(
                      listExpr,
                      contextStructure,
                      currentShape,
                      exprString
                    ).flatMap {
                      case FunctionValueType.ShapeValue(shape: Shape) =>
                        shape.asListShape().asScala match {
                          case Some(listShape: ListShape) =>
                            Right(FunctionValueType.ShapeValue(listShape))
                          case None =>
                            Left(
                              s"expression '$exprString': function '$name' requires a list argument"
                            )
                        }
                      case _ =>
                        Left(
                          s"expression '$exprString': function '$name' requires a list argument"
                        )
                    }
                  case _ =>
                    Left(
                      s"expression '$exprString': function '$name' requires a list argument"
                    )
                }
              case DerivedExprFunctionRegistry.FunctionReturnType.ListOfMapKeys(index) =>
                args.lift(index) match {
                  case Some(ExprArg.ExprValue(mapExpr: DerivedExpr)) =>
                    resolveExprValueType(
                      mapExpr,
                      contextStructure,
                      currentShape,
                      exprString
                    ).flatMap {
                      case FunctionValueType.ShapeValue(shape: Shape) =>
                        shape.asMapShape().asScala match {
                          case Some(mapShape: MapShape) =>
                            val keyTarget: ShapeId = mapShape.getKey().getTarget()
                            val listShape: ListShape = buildListShape(keyTarget)
                            Right(FunctionValueType.ShapeValue(listShape))
                          case None =>
                            Left(
                              s"expression '$exprString': function '$name' requires a map argument"
                            )
                        }
                      case _ =>
                        Left(
                          s"expression '$exprString': function '$name' requires a map argument"
                        )
                    }
                  case _ =>
                    Left(
                      s"expression '$exprString': function '$name' requires a map argument"
                    )
                }
              case DerivedExprFunctionRegistry.FunctionReturnType.ListOfMapValues(index) =>
                args.lift(index) match {
                  case Some(ExprArg.ExprValue(mapExpr: DerivedExpr)) =>
                    resolveExprValueType(
                      mapExpr,
                      contextStructure,
                      currentShape,
                      exprString
                    ).flatMap {
                      case FunctionValueType.ShapeValue(shape: Shape) =>
                        shape.asMapShape().asScala match {
                          case Some(mapShape: MapShape) =>
                            val valueTarget: ShapeId = mapShape.getValue().getTarget()
                            val listShape: ListShape = buildListShape(valueTarget)
                            Right(FunctionValueType.ShapeValue(listShape))
                          case None =>
                            Left(
                              s"expression '$exprString': function '$name' requires a map argument"
                            )
                        }
                      case _ =>
                        Left(
                          s"expression '$exprString': function '$name' requires a map argument"
                        )
                    }
                  case _ =>
                    Left(
                      s"expression '$exprString': function '$name' requires a map argument"
                    )
                }
              case DerivedExprFunctionRegistry.FunctionReturnType.ListOfExprRef(index) =>
                resolvedArgs.lift(index) match {
                  case Some(FunctionValueType.ShapeValue(shape: Shape)) =>
                    val listShape: ListShape =
                      buildListShape(shape.getId())
                    Right(FunctionValueType.ShapeValue(listShape))
                  case Some(FunctionValueType.LiteralValue(literalType)) =>
                    shapeForLiteralType(literalType) match {
                      case Some(shape: Shape) =>
                        val listShape: ListShape =
                          buildListShape(shape.getId())
                        Right(FunctionValueType.ShapeValue(listShape))
                      case None =>
                        Left(
                          s"expression '$exprString': function '$name' return type could not be resolved"
                        )
                    }
                  case _ =>
                    Left(
                      s"expression '$exprString': function '$name' return type could not be resolved"
                    )
                }
            }
          }
        }
    }
  }

  private val defaultRenderMode =
    model
      .getMetadata()
      .asScala
      .get("smithy4sDefaultRenderMode")
      .flatMap(_.asStringNode().asScala)
      .flatMap(f => DefaultRenderMode.fromString(f.getValue))
      .getOrElse(DefaultRenderMode.Full)

  private val smithy4sRenderDynamicHintNamespacePatterns
      : Set[NamespacePattern] =
    model
      .getMetadata()
      .asScala
      .get("smithy4sRenderDynamicHintNamespacePatterns")
      .toSet
      .flatMap((n: Node) => n.asArrayNode().asScala)
      .flatMap(_.getElements().asScala)
      .flatMap(_.asStringNode().asScala.map(n => NamespacePattern(n.getValue)))

  private def fieldModifier(member: MemberShape): Field.Modifier = {
    val hasRequired = member.hasTrait(classOf[RequiredTrait])
    val hasNullable = member.hasTrait(classOf[alloy.NullableTrait])
    val defaultNode =
      member.getTrait(classOf[DefaultTrait]).asScala.map(_.toNode)
    val defaultTypedNode = defaultRenderMode match {
      case DefaultRenderMode.Full       => maybeDefault(member).map(_.typedNode)
      case DefaultRenderMode.OptionOnly => None
      case DefaultRenderMode.NoDefaults => None
    }
    Field.Modifier(
      hasRequired,
      hasNullable,
      defaultNode.map(Field.Default(_, defaultTypedNode))
    )
  }

  def allDecls = allShapes
    .filter(_.getId().getNamespace() == namespace)
    // Only structure mixins should be generated
    .filterNot { s => s.hasTrait(classOf[MixinTrait]) && !s.isStructureShape() }
    .flatMap(_.accept(toIRVisitor(renderAdtMemberStructures = false)))
    .toList

  def toIRVisitor(
      renderAdtMemberStructures: Boolean
  ): ShapeVisitor.Default[Option[Decl]] =
    new ShapeVisitor.Default[Option[Decl]] {

      override protected def getDefault(shape: Shape): Option[Decl] = {
        val hints = SmithyToIR.this.hints(shape)

        val recursive = hints.exists {
          case Hint.Trait => true
          case _          => false
        }

        shape.tpe.flatMap {
          case Type.Alias(_, name, tpe: Type.ExternalType, isUnwrapped) =>
            val newHints = hints.filterNot(_ sameNativeTrait tpe.refinementHint)
            TypeAlias(
              shape.getId(),
              name,
              tpe,
              isUnwrapped,
              recursive,
              newHints
            ).some
          case Type.Alias(_, name, tpe, isUnwrapped) =>
            TypeAlias(
              shape.getId(),
              name,
              tpe,
              isUnwrapped,
              recursive,
              hints
            ).some
          case Type.ValidatedAlias(_, name, tpe) =>
            ValidatedTypeAlias(
              shape.getId(),
              name,
              tpe,
              recursive,
              hints
            ).some
          case Type.PrimitiveType(_) => None
          case other =>
            TypeAlias(
              shape.getId(),
              shape.name,
              other,
              isUnwrapped = false,
              recursive,
              hints
            ).some
        }
      }

      override def memberShape(x: MemberShape): Option[Decl] = None

      private def doFieldsMatch(
          mixinId: ShapeId,
          fields: List[Field]
      ): Boolean = {
        val mixin: StructureShape =
          model
            .getShape(mixinId)
            .asScala
            .flatMap(_.asStructureShape.asScala)
            .getOrElse(
              throw new IllegalArgumentException(
                s"Unable to find mixin with id: $mixinId"
              )
            )
        val mixinMembers = mixin.getAllMembers().asScala
        mixinMembers.forall { case (memberName, member) =>
          fields
            .find(_.name == memberName)
            .forall { field =>
              field.modifier.typeMod == fieldModifier(member).typeMod
            }
        }
      }

      override def structureShape(shape: StructureShape): Option[Decl] = {
        val hints = SmithyToIR.this.hints(shape)
        val isTrait = hints.exists {
          case Hint.Trait => true
          case _          => false
        }
        val rec = isRecursive(shape.getId()) || isTrait

        val fields = shape.fields
        val filteredMixins = getMixinsMatchingFields(shape)
        val mixins = filterMixinsExistOnParentAdt(filteredMixins.toSet, shape)
          .flatMap(_.tpe)
          .toList
        val isMixin = shape.hasTrait(classOf[MixinTrait])
        val referenceConstructors = extractReferenceConstructors(shape)
        val derivedConstructors = extractDerivedConstructors(shape, fields)

        val p =
          Product(
            shape.getId(),
            shape.name,
            fields,
            mixins,
            rec,
            hints,
            isMixin,
            referenceConstructors,
            derivedConstructors
          ).some
        if (isPartOfAdt(shape)) {
          if (renderAdtMemberStructures) p else None
        } else p
      }

      private def getMixins(shape: UnionShape): List[Type] = {
        getMixinShapeIds(shape).flatMap(_.tpe)
      }

      private def getMixinShapeIds(shape: UnionShape): List[ShapeId] = {
        val memberTargets = shape
          .members()
          .asScala
          .toList
          .map(mem => model.expectShape(mem.getTarget))

        val mixins: List[Set[ShapeId]] = memberTargets
          .map(getMixinsMatchingFields)

        val result =
          if (mixins.isEmpty) Set.empty else mixins.reduce(_ intersect _)

        result.toList
      }

      private def getMixinsMatchingFields(shape: Shape): Set[ShapeId] = {
        def allMixinsOf(s: Shape): Set[ShapeId] =
          s.getMixins.asScala.toSet[ShapeId].flatMap { m =>
            allMixinsOf(model.expectShape(m)) + m
          }

        mixinsOfCache
          .computeIfAbsent(
            shape.getId,
            _ =>
              allMixinsOf(shape)
                // This filter is the more intensive part worth caching
                .filter(doFieldsMatch(_, shape.fields))
          )
      }

      // Filters out any mixins which exist on the parent ADT (if it is part of an ADT)
      // This is so the case classes in the ADT won't also extend the same mixins
      // as the parent sealed trait. This leads to cleaner generated code (no redundancy).
      private def filterMixinsExistOnParentAdt(
          mixinIds: Set[ShapeId],
          shape: StructureShape
      ): Set[ShapeId] = {
        getAdtParent(shape) match {
          case None => mixinIds
          case Some(parentId) =>
            model.expectShape(parentId).asUnionShape.asScala match {
              case None => mixinIds
              case Some(union) =>
                val unionMixins = getMixinShapeIds(union)
                mixinIds.filter(!unionMixins.contains(_))
            }
        }
      }

      override def unionShape(shape: UnionShape): Option[Decl] = {
        val rec = isRecursive(shape.getId())

        val mixins =
          if (shape.hasTrait(classOf[AdtTrait])) getMixins(shape)
          else List.empty

        val hints = SmithyToIR.this.hints(shape)
        val isTrait = hints.exists {
          case Hint.Trait => true
          case _          => false
        }
        NonEmptyList.fromList(shape.alts).map { case alts =>
          Union(shape.getId(), shape.name, alts, mixins, rec || isTrait, hints)
        }
      }

      override def stringShape(shape: StringShape): Option[Decl] =
        (shape match {
          case T.enumeration(e) => {
            val pseudoEnumShape =
              EnumShape.fromStringShape(shape, true).asScala match {
                case Some(shape) =>
                  shape
                    .toBuilder()
                    .asInstanceOf[EnumShape.Builder]
                    .build()
                case None => {
                  val namedEnumTrait = {
                    val defs = e.getValues().asScala.zipWithIndex.map {
                      case (enumDef, idx) =>
                        enumDef.getName().asScala match {
                          case Some(_) => enumDef
                          case None =>
                            enumDef
                              .toBuilder()
                              .name(
                                EnumUtil
                                  .enumValueClassName(
                                    None,
                                    enumDef.getValue,
                                    idx
                                  )
                              )
                              .build()
                        }
                    }
                    val builder = e.toBuilder().clearEnums()
                    defs.foreach(builder.addEnum)
                    builder.build()
                  }
                  EnumShape
                    .builder()
                    .id(shape.getId())
                    .source(shape.getSourceLocation())
                    .addTraits(
                      shape
                        .getAllTraits()
                        .values()
                        .asScala
                        .filterNot(
                          _.toShapeId() == ShapeId.from("smithy.api#enum")
                        )
                        .asJavaCollection
                    )
                    .asInstanceOf[EnumShape.Builder]
                    .setMembersFromEnumTrait(namedEnumTrait)
                    .build()
                }
              }
            enumShape(pseudoEnumShape)
          }
          case _ => this.getDefault(shape)
        })

      override def enumShape(shape: EnumShape): Option[Decl] = {
        val enumValues = shape.getEnumValues()
        val values = shape
          .members()
          .asScala
          .zipWithIndex
          .map { case (member, index) =>
            val name = member.getMemberName()
            val value = enumValues.get(name)
            EnumValue(
              value = value,
              intValue = index,
              name = name,
              realName = name,
              hints = hints(member)
            )
          }
          .toList

        val isOpen = shape.hasTrait(classOf[alloy.OpenEnumTrait])
        val openEnumHint = if (isOpen) List(Hint.OpenEnum) else List.empty

        Enumeration(
          shape.getId(),
          shape.name,
          if (isOpen) EnumTag.OpenStringEnum else EnumTag.StringEnum,
          values,
          hints = hints(shape) ++ openEnumHint
        ).some
      }

      override def intEnumShape(shape: IntEnumShape): Option[Decl] = {
        val enumValues = shape.getEnumValues()
        val values = shape
          .members()
          .asScala
          .map { member =>
            val name = member.getMemberName()
            val value = enumValues.get(name)
            EnumValue(
              value = name,
              intValue = value,
              name = name,
              realName = name,
              hints = hints(member)
            )
          }
          .toList

        val isOpen = shape.hasTrait(classOf[alloy.OpenEnumTrait])
        val openEnumHint = if (isOpen) List(Hint.OpenEnum) else List.empty

        Enumeration(
          shape.getId(),
          shape.name,
          if (isOpen) EnumTag.OpenIntEnum else EnumTag.IntEnum,
          values,
          hints(shape) ++ openEnumHint
        ).some
      }

      override def serviceShape(shape: ServiceShape): Option[Decl] = {
        val generalErrors: List[Type] =
          shape
            .getErrors()
            .asScala
            .toList
            .map(_.tpe)
            .collect { case Some(tpe) => tpe }

        // Aggregates both the operations of the current entity and the ones
        // in the sub-entities.
        def recursiveOperations(
            service: ServiceShape
        ): List[ShapeId] =
          TopDownIndex
            .of(model)
            .getContainedOperations(service)
            .asScala
            .map(_.getId())
            .toList

        val operations = recursiveOperations(shape)
          .map(model.getShape(_).asScala)
          .collect { case Some(S.Operation(op)) =>
            val inputType =
              op.getInputShape().tpe.getOrElse(Type.unit)

            val params =
              op.getInputShape()
                .shape
                .toList
                .flatMap(_.fields)

            def streamedMember(shapeId: ShapeId) =
              shapeId.shape
                .map(_.members().asScala.toList)
                .flatMap(_.collectFirstSome(streamingField))
            val streamedInput = streamedMember(op.getInputShape())
            val streamedOutput = streamedMember(op.getOutputShape())

            val errorTypes = {
              generalErrors ++ op
                .getErrors()
                .asScala
                .flatMap(_.tpe)
                .toList
            }.distinct

            val outputType =
              op.getOutputShape().tpe.getOrElse(Type.unit)

            Operation(
              op.getId(),
              op.name,
              uncapitalise(op.name),
              params,
              inputType,
              errorTypes,
              outputType,
              streamedInput,
              streamedOutput,
              hints(op)
            )
          }

        val serviceHints = hints(shape)
        val maybeSdkId =
          shape
            .getTrait(classOf[ServiceTrait])
            .asScala
            .flatMap(st => Option(st.getSdkId()))
            .filterNot(_.isEmpty)

        val prettyName = SmithyToIR.prettifyName(maybeSdkId, shape.name)

        Service(
          shape.getId(),
          prettyName,
          operations,
          serviceHints,
          shape.getVersion()
        ).some
      }
    }

  private def isRecursive(id: ShapeId): Boolean = {
    // A shape is recursive if there is a relationship from itself to itself.
    val shape = model.expectShape(id)
    val paths = finder.search(shape, List(shape).asJava)
    !paths.isEmpty()
  }

  private val toType: ShapeVisitor[Option[Type]] =
    new ShapeVisitor[Option[Type]] {
      // See https://awslabs.github.io/smithy/1.0/spec/core/prelude-model.html?highlight=primitiveboolean#prelude-shapes
      val primitiveAliases = List(
        "PrimitiveBoolean",
        "PrimitiveByte",
        "PrimitiveInteger",
        "PrimitiveLong",
        "PrimitiveFloat",
        "PrimitiveDouble"
      )
      val smithyNamespace = "smithy.api"

      private def isUnboxedPrimitive(shapeId: ShapeId): Boolean =
        shapeId.getNamespace() == smithyNamespace && primitiveAliases.contains(
          shapeId.getName()
        )

      private sealed trait ExternalTypeInfo
      private object ExternalTypeInfo {
        case class RefinementInfo(trt: RefinementTrait) extends ExternalTypeInfo
        case class StructurePatternInfo(trt: StructurePatternTrait)
            extends ExternalTypeInfo
      }

      private def getExternalTypeInfo(
          shape: Shape
      ): Option[(Trait, ExternalTypeInfo)] = {
        shape
          .getAllTraits()
          .asScala
          .flatMap { case (_, trt) =>
            val refinement = model
              .getShape(trt.toShapeId)
              .asScala
              .flatMap(_.getTrait(classOf[RefinementTrait]).asScala)
              .map(rt => trt -> ExternalTypeInfo.RefinementInfo(rt))
            def idRef =
              if (trt.toShapeId == IdRefTrait.ID) {
                val rt = RefinementTrait
                  .builder()
                  .targetType("smithy4s.ShapeId")
                  .build()
                Some(trt -> ExternalTypeInfo.RefinementInfo(rt))
              } else None
            refinement.orElse(idRef)
          }
          .headOption // Shapes can have at most ONE trait that has the refined trait
          .orElse {
            shape.getTrait(classOf[StructurePatternTrait]).asScala.map { trt =>
              trt -> ExternalTypeInfo.StructurePatternInfo(trt)
            }
          }
      }

      private def getExternalOrBase(shape: Shape, base: Type): Type =
        getExternalTypeInfo(shape)
          .map {
            case (trt, ExternalTypeInfo.RefinementInfo(refined)) =>
              val baseTypeParams = base match {
                case c: Type.Collection => List(c.member)
                case m: Type.Map        => List(m.key, m.value)
                case other              => List(other)
              }
              Type.ExternalType(
                shape.name,
                refined.getTargetType(),
                if (refined.isParameterised) baseTypeParams else List.empty,
                refined.getProviderImport().asScala,
                base,
                unfoldTrait(trt)
              )
            case (trt, ExternalTypeInfo.StructurePatternInfo(pattern)) =>
              Type.ExternalType(
                shape.name,
                s"${pattern.getTarget.namespace}.${pattern.getTarget.name}",
                List.empty,
                Some("smithy4s.internals.StructurePatternRefinementProvider._"),
                base,
                unfoldTrait(trt)
              )
          }
          .getOrElse(base)

      private def isExternal(tpe: Type): Boolean = tpe match {
        case _: Type.ExternalType => true
        case _                    => false
      }

      private def isUnwrappedShape(shape: Shape): Boolean = {
        shape.hasTrait(classOf[smithy4s.meta.UnwrapTrait])
      }

      def primitive(
          shape: Shape,
          primitiveId: String,
          primitive: Primitive
      ): Option[Type] = {
        val externalOrBase =
          getExternalOrBase(shape, Type.PrimitiveType(primitive))
        if (
          shape.getId() != ShapeId.from(primitiveId) &&
          !isUnboxedPrimitive(shape.getId())
        ) {
          val shouldValidate =
            shape.hasTrait(classOf[ValidateNewtypeTrait])
          if (shouldValidate) {
            Type
              .ValidatedAlias(
                shape.getId().getNamespace(),
                shape.getId().getName(),
                externalOrBase
              )
              .some
          } else {
            Type
              .Alias(
                shape.getId().getNamespace(),
                shape.getId().getName(),
                externalOrBase,
                isUnwrappedShape(shape)
              )
              .some
          }
        } else externalOrBase.some
      }

      def blobShape(x: BlobShape): Option[Type] =
        if (x.getTrait(classOf[StreamingTrait]).isPresent()) {
          Type
            .Alias(
              x.getId().getNamespace(),
              x.getId().getName,
              Type.PrimitiveType(Primitive.Byte),
              isUnwrappedShape(x)
            )
            .some
        } else {
          primitive(x, "smithy.api#Blob", Primitive.Blob)
        }

      def booleanShape(x: BooleanShape): Option[Type] =
        primitive(x, "smithy.api#Boolean", Primitive.Bool)

      def getHints(tpe: Type, shape: Shape): List[Hint] = {
        val h = hints(shape)
        tpe match {
          case e: Type.ExternalType =>
            h.filterNot(_ sameNativeTrait e.refinementHint)
          case _ => h
        }
      }

      def listShape(x: ListShape): Option[Type] = {
        x.getMember()
          .accept(this)
          .map { tpe =>
            if (x.hasTrait(classOf[SparseTrait])) {
              Type.Nullable(tpe)
            } else tpe
          }
          .map { tpe =>
            val _hints = hints(x)
            val memberHints = getHints(tpe, x.getMember)
            if (_hints.contains(Hint.UniqueItems)) {
              Type.Collection(CollectionType.Set, tpe, memberHints)
            } else if (_hints.contains(Hint.SpecializedList.Vector)) {
              Type.Collection(CollectionType.Vector, tpe, memberHints)
            } else if (_hints.contains(Hint.SpecializedList.IndexedSeq)) {
              Type.Collection(CollectionType.IndexedSeq, tpe, memberHints)
            } else {
              Type.Collection(CollectionType.List, tpe, memberHints)
            }
          }
          .map { tpe =>
            val externalOrBase =
              getExternalOrBase(x, tpe)
            val isUnwrapped = !isExternal(externalOrBase) || isUnwrappedShape(x)
            Type.Alias(x.namespace, x.name, externalOrBase, isUnwrapped)
          }
      }

      @nowarn("msg=class SetShape in package shapes is deprecated")
      override def setShape(x: SetShape): Option[Type] = {
        x.getMember()
          .accept(this)
          .map(mem =>
            Type
              .Collection(CollectionType.Set, mem, getHints(mem, x.getMember()))
          )
          .map { tpe =>
            val externalOrBase =
              getExternalOrBase(x, tpe)
            val isUnwrapped = !isExternal(externalOrBase) || isUnwrappedShape(x)
            Type.Alias(
              x.namespace,
              x.name,
              externalOrBase,
              isUnwrapped
            )
          }
      }

      def mapShape(x: MapShape): Option[Type] = (for {
        k <- x.getKey().accept(this)
        v <- x.getValue().accept(this).map { tpe =>
          if (x.hasTrait(classOf[SparseTrait])) Type.Nullable(tpe) else tpe
        }
      } yield Type.Map(
        k,
        getHints(k, x.getKey()),
        v,
        getHints(v, x.getValue())
      )).map { tpe =>
        val externalOrBase =
          getExternalOrBase(x, tpe)
        val isUnwrapped = !isExternal(externalOrBase) || isUnwrappedShape(x)
        Type.Alias(x.namespace, x.name, externalOrBase, isUnwrapped)
      }

      def byteShape(x: ByteShape): Option[Type] =
        primitive(x, "smithy.api#Byte", Primitive.Byte)

      def shortShape(x: ShortShape): Option[Type] =
        primitive(x, "smithy.api#Short", Primitive.Short)

      def integerShape(x: IntegerShape): Option[Type] =
        primitive(x, "smithy.api#Integer", Primitive.Int)

      def longShape(x: LongShape): Option[Type] =
        primitive(x, "smithy.api#Long", Primitive.Long)

      def floatShape(x: FloatShape): Option[Type] = {
        primitive(x, "smithy.api#Float", Primitive.Float)
      }

      def documentShape(x: DocumentShape): Option[Type] =
        primitive(x, "smithy.api#Document", Primitive.Document)

      def doubleShape(x: DoubleShape): Option[Type] =
        primitive(x, "smithy.api#Double", Primitive.Double)

      def bigIntegerShape(x: BigIntegerShape): Option[Type] =
        primitive(x, "smithy.api#BigInteger", Primitive.BigInteger)

      def bigDecimalShape(x: BigDecimalShape): Option[Type] =
        primitive(x, "smithy.api#BigDecimal", Primitive.BigDecimal)

      def operationShape(x: OperationShape): Option[Type] = None

      def resourceShape(x: ResourceShape): Option[Type] = None

      def serviceShape(x: ServiceShape): Option[Type] = None

      override def enumShape(x: EnumShape): Option[Type] =
        Type.Ref(x.namespace, x.name).some

      override def intEnumShape(x: IntEnumShape): Option[Type] =
        Type.Ref(x.namespace, x.name).some

      def stringShape(x: StringShape): Option[Type] = x match {
        case T.enumeration(_) => Type.Ref(x.namespace, x.name).some
        case shape if shape.getId() == uuidShapeId =>
          Type.PrimitiveType(Primitive.Uuid).some
        case T.uuidFormat(_) =>
          Type
            .Alias(
              x.namespace,
              x.name,
              Type.PrimitiveType(Primitive.Uuid),
              isUnwrapped = false
            )
            .some
        case _ =>
          primitive(x, "smithy.api#String", Primitive.String)
      }

      def structureShape(x: StructureShape): Option[Type] =
        if (x.getId() == ShapeId.fromParts("smithy.api", "Unit"))
          Some(Type.unit)
        else Type.Ref(x.namespace, x.name).some

      def unionShape(x: UnionShape): Option[Type] =
        Type.Ref(x.namespace, x.name).some

      def memberShape(x: MemberShape): Option[Type] =
        model.getShape(x.getTarget()).asScala.flatMap { shape =>
          val builder =
            (Shape.shapeToBuilder(shape: Shape): AbstractShapeBuilder[_, _])

          builder
            .addTraits(x.getAllTraits().asScala.map(_._2).asJavaCollection)

          builder
            .build()
            .accept(this)
        }

      def timestampShape(x: TimestampShape): Option[Type] =
        primitive(x, "smithy.api#Timestamp", Primitive.Timestamp)

    }

  private def imputeZeroValuesOnDefaultTraits(shape: Shape)(
      tr: Trait
  ): Trait = tr match {
    case default: DefaultTrait if default.toNode == Node.nullNode =>
      val tpe = shape.asMemberShape().asScala match {
        case Some(memShape) => model.getShape(memShape.getTarget).get.getType
        case None           => shape.getType
      }
      val newNode = tpe match {
        case ShapeType.STRING      => Node.from("")
        case ShapeType.MAP         => Node.objectNode()
        case ShapeType.LIST        => Node.arrayNode()
        case ShapeType.INTEGER     => Node.from(0)
        case ShapeType.BIG_DECIMAL => Node.from(0)
        case ShapeType.BIG_INTEGER => Node.from(0)
        case ShapeType.LONG        => Node.from(0L)
        case ShapeType.DOUBLE      => Node.from(0.0d)
        case ShapeType.SHORT       => Node.from(0: Short)
        case ShapeType.FLOAT       => Node.from(0.0f)
        case ShapeType.BOOLEAN     => Node.from(false)
        case ShapeType.BLOB        => Node.from("")
        case ShapeType.BYTE        => Node.from(0)
        case ShapeType.TIMESTAMP =>
          shape
            .getTrait(classOf[TimestampFormatTrait])
            .asScala
            .map(_.getValue) match {
            case Some(TimestampFormatTrait.DATE_TIME) =>
              Node.from("1970-01-01T00:00:00.00Z")
            case Some(TimestampFormatTrait.HTTP_DATE) =>
              Node.from("Thu, 01 Jan 1970 00:00:00 GMT")
            case _ => Node.from(0)
          }
        case _ => default.toNode
      }
      new DefaultTrait(newNode)
    case other => other
  }

  def toTypeRef(id: ToShapeId): Type.Ref = {
    val shapeId = id.toShapeId()
    Type.Ref(shapeId.getNamespace(), shapeId.getName())
  }

  object ConstraintTrait {
    def unapply(tr: Trait): Option[Trait] =
      tr match {
        case t: RangeTrait   => Some(t)
        case t: LengthTrait  => Some(t)
        case t: PatternTrait => Some(t)
        case _               => None
      }
  }

  // Captures the data representing the default value of a member shape.
  private def maybeDefault(shape: MemberShape): Option[Hint.Default] = {
    val maybeTrait = shape.getTrait(classOf[DefaultTrait])
    if (maybeTrait.isPresent()) {
      val tr = maybeTrait.get()
      // We're short-circuiting when encountering any external type,
      // as we do not have the means to instantiate them in a safe manner.
      def unfoldNodeAndTypeIfNotExternal(nodeAndType: NodeAndType) = {
        nodeAndType.tpe match {
          case _: Type.ExternalType => None
          case _                    => Some(unfoldNodeAndType(nodeAndType))
        }
      }
      val node = tr.toNode()
      val targetTpe = shape.tpe.get
      // Constructing the initial value for the refold
      val nodeAndType = targetTpe match {
        case Alias(_, _, tpe, true) => NodeAndType(node, tpe)
        case _                      => NodeAndType(node, targetTpe)
      }
      val maybeTree =
        recursion.anaM(unfoldNodeAndTypeIfNotExternal)(nodeAndType)
      maybeTree.map(Hint.Default(_))
    } else {
      None
    }
  }

  def maybeTypeclassesHint(shape: Shape): List[Hint.Typeclass] = {
    shape
      .getAllTraits()
      .asScala
      .flatMap { case (_, trt) =>
        model
          .getShape(trt.toShapeId)
          .asScala
          .flatMap(_.getTrait(classOf[TypeclassTrait]).asScala)
          .map(trt -> _)
      }
      .map { case (typeclassName, typeclassInfo) =>
        Hint.Typeclass(
          typeclassName.toShapeId,
          typeclassInfo.getTargetType,
          typeclassInfo.getInterpreter
        )
      }
      .toList
  }

  @annotation.nowarn(
    "msg=class UniqueItemsTrait in package traits is deprecated"
  )
  private def traitToHint(shape: Shape): PartialFunction[Trait, Hint] = {
    case _: ErrorTrait => Hint.Error
    case t: ProtocolDefinitionTrait =>
      val shapeIds = t.getTraits()
      val refs = shapeIds.asScala.map(shapeId =>
        Type.Ref(shapeId.getNamespace(), shapeId.getName())
      )
      Hint.Protocol(refs.toList)
    case _: PackedInputsTrait =>
      Hint.PackedInputs
    case d: DeprecatedTrait =>
      Hint.Deprecated(d.getMessage.asScala, d.getSince.asScala)
    case _: ErrorMessageTrait =>
      Hint.ErrorMessage
    case _: NoStackTraceTrait =>
      Hint.NoStackTrace
    case _: VectorTrait =>
      Hint.SpecializedList.Vector
    case _: IndexedSeqTrait =>
      Hint.SpecializedList.IndexedSeq
    case _: UniqueItemsTrait =>
      Hint.UniqueItems
    case _: GenerateServiceProductTrait =>
      Hint.GenerateServiceProduct
    case _: GenerateOpticsTrait =>
      Hint.GenerateOptics
    case s: ScalaImportsTrait =>
      Hint.ScalaImports(s.getImports().asScala.toList)
    case _: ValidateNewtypeTrait =>
      Hint.ValidateNewtype
    case _: TraitDefinition =>
      Hint.Trait
    case ConstraintTrait(tr) => Hint.Constraint(toTypeRef(tr), unfoldTrait(tr))
    case _: BincompatFriendlyTrait =>
      Hint.BincompatFriendly
    case b: BincompatAddedTrait =>
      Hint.BincompatAdded(VersionNumber.parse(b.getVersion()))

  }

  private def documentationHint(shape: Shape): Option[Hint] = {
    def split(s: String) =
      s.replace("*/", "\\*\\/").linesIterator.toList
    val shapeDocs = shape
      .getTrait(classOf[DocumentationTrait])
      .asScala
      .foldMap(doc => split(doc.getValue()))
    val httpDocs = shape
      .getTrait(classOf[HttpTrait])
      .asScala
      .map { http =>
        List(s"HTTP ${http.getMethod} ${http.getUri.toString}")
      }
      .getOrElse(List.empty)
    def getMemberDocs(shape: Shape): Map[String, List[String]] =
      shape match {
        case _: UnionShape => Map.empty
        case op: OperationShape =>
          op.getInput()
            .asScala
            .map(id => getMemberDocs(model.expectShape(id)))
            .getOrElse(Map.empty)
        case _ =>
          shape
            .members()
            .asScala
            .map { member =>
              val memberDocs =
                member.getTrait(classOf[DocumentationTrait]).asScala
              def targetDocs = model
                .expectShape(member.getTarget)
                .getTrait(classOf[DocumentationTrait])
                .asScala

              (
                member.getMemberName(),
                memberDocs.orElse(targetDocs)
              )
            }
            .collect { case (name, Some(v)) => (name, split(v.getValue())) }
            .toMap

      }

    val memberDocs = getMemberDocs(shape)
    val protocolSpecific = List(httpDocs).filter(_.nonEmpty)
    if (
      shapeDocs.nonEmpty || memberDocs.nonEmpty || protocolSpecific.nonEmpty
    ) {
      Some(Hint.Documentation(shapeDocs, memberDocs, protocolSpecific))
    } else None
  }

  private def hints(shape: Shape): List[Hint] = {
    val allTraits = shape.getAllTraits().asScala.values.toList
    val isNullable = allTraits.exists(_.toShapeId == alloy.NullableTrait.ID)
    val traits =
      if (isNullable) allTraits
      else allTraits.map(imputeZeroValuesOnDefaultTraits(shape))
    val nonMetaTraits =
      traits
        .filterNot(_.toShapeId().getNamespace() == "smithy4s.meta")
        // traits from the synthetic namespace, e.g. smithy.synthetic.enum
        // don't have shapes in the model - so we can't generate hints for them.
        .filterNot(_.toShapeId().getNamespace() == "smithy.synthetic")
        // enumValue can be derived from enum schemas anyway, so we're removing it from hints
        .filterNot(_.toShapeId() == EnumValueTrait.ID)
        // remove box trait
        .filterNot(_.toShapeId() == BoxTrait.ID): @nowarn(
        "msg=class BoxTrait in package traits is deprecated"
      )

    val nonConstraintNonMetaTraits = nonMetaTraits.collect {
      case t if ConstraintTrait.unapply(t).isEmpty => t
    }
    traits.collect(traitToHint(shape)) ++
      documentationHint(shape) ++
      nonConstraintNonMetaTraits
        .filter(tr =>
          tr.toShapeId != RequiredTrait.ID && tr.toShapeId != alloy.NullableTrait.ID
        )
        .map(unfoldTraitNonConstraint) ++
      maybeTypeclassesHint(shape)
  }

  case class AltInfo(name: String, tpe: Type, isAdtMember: Boolean) {
    def isUnit: Boolean = tpe == Type.unit
  }

  implicit class ShapeExt(shape: Shape) {
    def name = shape.getId().getName()

    def namespace = shape.getId().getNamespace()

    def tpe: Option[Type] = shape.accept(toType)

    def fields: List[Field] = {
      val noDefault =
        if (defaultRenderMode == DefaultRenderMode.NoDefaults)
          List(Hint.NoDefault)
        else List.empty
      val result = shape
        .members()
        .asScala
        .filterNot(isStreaming)
        .map { member =>
          val default =
            if (defaultRenderMode == DefaultRenderMode.Full)
              maybeDefault(member).toList
            else List.empty
          val modifier = fieldModifier(member)
          (
            member.getMemberName(),
            member.tpe,
            modifier,
            hints(member) ++ default ++ noDefault
          )
        }
        .zipWithIndex
        .collect {
          case ((name, Some(tpe: Type.ExternalType), modifier, hints), index) =>
            val newHints = hints.filterNot(_ sameNativeTrait tpe.refinementHint)
            Field(name, tpe, modifier, index, newHints)
          case ((name, Some(tpe), modifier, hints), index) =>
            Field(name, tpe, modifier, index, hints)
        }
        .toList

      defaultRenderMode match {
        case DefaultRenderMode.Full =>
          implicit val modifierOrder = Field.Modifier.fullOrder
          result.sortBy(_.modifier)
        case DefaultRenderMode.OptionOnly =>
          implicit val modifierOrder = Field.Modifier.optionOnlyOrder
          result.sortBy(_.modifier)
        case DefaultRenderMode.NoDefaults => result
      }
    }

    def alts = {
      shape
        .members()
        .asScala
        .map { member =>
          val memberTarget =
            model.expectShape(member.getTarget)
          if (isPartOfAdt(memberTarget)) {
            val s = memberTarget
              .accept(toIRVisitor(renderAdtMemberStructures = true))
              .map(Left(_))
            (member.getMemberName(), s, hints(member))
          } else {
            (member.getMemberName(), member.tpe.map(Right(_)), hints(member))
          }
        }
        .collect {
          case (name, Some(Right(Type.unit)), h) =>
            Alt(name, UnionMember.UnitCase, h)
          case (name, Some(Right(tpe: Type.ExternalType)), h) =>
            Alt(
              name,
              UnionMember.TypeCase(tpe),
              h.filterNot(_ sameNativeTrait tpe.refinementHint)
            )
          case (name, Some(Right(tpe)), h) =>
            Alt(name, UnionMember.TypeCase(tpe), h)
          case (name, Some(Left(p: Product)), h) =>
            Alt(name, UnionMember.ProductCase(p), h)
        }
        .toList
    }

    def getAltTypes: List[AltInfo] = {
      shape
        .members()
        .asScala
        .flatMap { member =>
          member.tpe.map { tpe =>
            val memberTarget = model.expectShape(member.getTarget)

            AltInfo(
              member.getMemberName(),
              tpe,
              isAdtMember = isPartOfAdt(memberTarget)
            )
          }
        }
        .toList
    }

  }

  private def isStreaming(member: MemberShape): Boolean =
    member
      .getTrait(classOf[StreamingTrait])
      .asScala
      .orElse(
        member
          .getTarget()
          .shape
          .flatMap(_.getTrait(classOf[StreamingTrait]).asScala)
      )
      .isDefined

  private def streamingField(member: MemberShape): Option[StreamingField] = {
    if (isStreaming(member)) {
      member.tpe.map { tpe =>
        StreamingField(member.getId().name, tpe, hints(member))
      }
    } else None
  }

  implicit class ShapeIdExt(shapeId: ShapeId) {
    def name = shapeId.getName()

    def namespace = shapeId.getNamespace()

    def shape: Option[Shape] = model.getShape(shapeId).asScala

    def tpe: Option[Type] =
      model.getShape(shapeId).asScala.flatMap(_.accept(toType))
  }

  private case class NodeAndType(node: Node, tpe: Type)

  private def isPartOfAdt(shape: Shape): Boolean = {
    shape.hasTrait(classOf[AdtMemberTrait]) ||
    getAdtParent(shape).isDefined
  }

  private def getAdtParent(shape: Shape): Option[ShapeId] = {
    val result = model
      .getMemberShapes()
      .asScala
      .toList
      .filter(_.getTarget == shape.toShapeId)
      .find(mem =>
        model.expectShape(mem.getContainer).hasTrait(classOf[AdtTrait])
      )

    result.map(_.getContainer)
  }

  private object UnRef {
    def unapply(tpe: Type): Option[Shape] = tpe match {
      case Type.Ref(ns, name) =>
        val maybeShape = model
          .getShape(ShapeId.fromParts(ns, name))
          .asScala
        maybeShape.map { shape =>
          val fromAdtMember = shape
            .getTrait(classOf[AdtMemberTrait])
            .asScala
            .map(_.getValue)
          val adtParent: Option[ShapeId] =
            fromAdtMember orElse getAdtParent(shape)
          adtParent match {
            case Some(parent) =>
              val cId = shape.getId
              val newNs =
                cId.getNamespace + "." + parent.getName.capitalize
              val error = new Exception(
                s"Shapes annotated with the adtMemberTrait must be structures. $cId is not a structure."
              )
              shape.asStructureShape.asScala
                // This error should never be thrown due to selector on AdtMemberTrait, but is here in case
                .getOrElse(throw error)
                .toBuilder
                .id(ShapeId.fromParts(newNs, cId.getName))
                .build()
            case _ => shape
          }
        }
      case _ => None
    }
  }

  case class UnhandledTraitBinding(node: Node, tpe: Type) extends Throwable {
    override def getMessage(): String =
      s"Unhandled trait binding:\ntype: $tpe\nvalue: ${Node.printJson(node)}"
  }

  private def unfoldNode(node: Node, shapeId: ShapeId): Fix[TypedNode] = {
    val nodeAndType = NodeAndType(node, shapeId.tpe.get)
    recursion.ana(unfoldNodeAndType)(nodeAndType)
  }

  private def unfoldTrait(tr: Trait): Hint.Native = {
    Hint.Native(
      tr.toShapeId,
      cats.Eval.later(unfoldNode(tr.toNode(), tr.toShapeId()))
    )
  }

  // We can only allow dynamic bindings for non-constraint traits, because
  // constraints rely on types (static bindings) to find their refinement providers
  private def unfoldTraitNonConstraint(tr: Trait): Hint = {
    val renderDynamic = model
      .expectShape(tr.toShapeId)
      .hasTrait(
        classOf[smithy4s.meta.RenderAsDynamicBindingTrait]
      ) || smithy4sRenderDynamicHintNamespacePatterns.exists(
      _.matches(tr.toShapeId().namespace)
    )
    if (renderDynamic) Hint.DynamicBinding(tr.toShapeId, tr.toNode)
    else
      Hint.Native(
        tr.toShapeId,
        cats.Eval.later(unfoldNode(tr.toNode(), tr.toShapeId()))
      )
  }

  private def unfoldNodeAndType(layer: NodeAndType): TypedNode[NodeAndType] =
    (layer.node, layer.tpe) match {
      // Struct
      case (N.ObjectNode(map), UnRef(S.Structure(struct))) =>
        val shapeId = struct.getId()
        val ref = Type.Ref(shapeId.getNamespace(), shapeId.getName())
        val structFields = struct.fields
        val fieldNames = struct.fields.map(_.name)
        val fields: List[TypedNode.FieldTN[NodeAndType]] = structFields.map {
          case Field(_, realName, tpe, mod, _, _)
              if mod.typeMod == Field.TypeModification.None =>
            val node = map.get(realName).getOrElse {
              mod.default.get.node
            } // value or default must be present if type is not wrapped
            TypedNode.FieldTN.RequiredTN(NodeAndType(node, tpe))
          case Field(_, realName, tpe, _, _, _) =>
            map.get(realName) match {
              case Some(node) =>
                TypedNode.FieldTN.OptionalSomeTN(NodeAndType(node, tpe))
              case None => TypedNode.FieldTN.OptionalNoneTN
            }
        }
        TypedNode.StructureTN(ref, fieldNames.zip(fields))
      // Union
      case (N.ObjectNode(map), UnRef(S.Union(union))) =>
        val shapeId = union.getId()
        val ref = Type.Ref(shapeId.getNamespace(), shapeId.getName())
        val (name, node) = map.head // unions are encoded as objects
        val alt = union.getAltTypes.find(_.name == name).get
        val a = if (alt.isAdtMember) {
          val t = NodeAndType(node, alt.tpe)
          TypedNode.AltValueTN.ProductAltTN(t)
        } else if (alt.isUnit) {
          TypedNode.AltValueTN.UnitAltTN
        } else {
          val t = NodeAndType(node, alt.tpe)
          TypedNode.AltValueTN.TypeAltTN(t)
        }
        TypedNode.AltTN(ref, name, a)
      // Alias
      case (node, Type.Alias(ns, name, tpe, _)) =>
        TypedNode.NewTypeTN(Type.Ref(ns, name), NodeAndType(node, tpe))
      case (node, Type.ValidatedAlias(ns, name, tpe)) =>
        TypedNode.ValidatedNewTypeTN(Type.Ref(ns, name), NodeAndType(node, tpe))
      // Enumeration (Enum Trait)
      case (N.StringNode(str), UnRef(shape @ T.enumeration(e))) =>
        val (enumDef, index) =
          e.getValues().asScala.zipWithIndex.find(_._1.getValue() == str).get
        val shapeId = shape.getId()
        val ref = Type.Ref(shapeId.getNamespace(), shapeId.getName())
        TypedNode.EnumerationTN(
          ref,
          enumDef.getValue(),
          index,
          EnumUtil.enumValueClassName(
            enumDef.getName().asScala,
            enumDef.getValue,
            index
          )
        )
      // Enumeration
      case (N.StringNode(str), UnRef(S.Enumeration(enumeration))) =>
        val ((enumName, enumValue), index) =
          enumeration
            .getEnumValues()
            .asScala
            .zipWithIndex
            .find { case ((_, value), _) => value == str }
            .get
        val shapeId = enumeration.getId()
        val ref = Type.Ref(shapeId.getNamespace(), shapeId.getName())
        TypedNode.EnumerationTN(
          ref,
          enumValue,
          index,
          enumName
        )
      // Integer enumeration
      case (N.NumberNode(num), UnRef(S.IntEnumeration(enumeration))) =>
        val (enumName, enumValue) =
          enumeration
            .getEnumValues()
            .asScala
            .find { case (_, value) => value == num.intValue }
            .get
        val shapeId = enumeration.getId()
        val ref = Type.Ref(shapeId.getNamespace(), shapeId.getName())
        TypedNode.EnumerationTN(
          ref,
          enumName,
          enumValue,
          enumName
        )
      // List
      case (
            N.ArrayNode(list),
            Type.Collection(collectionType, mem, _)
          ) =>
        TypedNode.CollectionTN(collectionType, list.map(NodeAndType(_, mem)))
      // Map
      case (N.MapNode(map), Type.Map(keyType, _, valueType, _)) =>
        TypedNode.MapTN(map.map { case (k, v) =>
          (NodeAndType(k, keyType) -> NodeAndType(v, valueType))
        })
      // Primitive
      case (node, Type.PrimitiveType(p)) =>
        unfoldNodeAndTypeP(node, p)
      case (node, Type.Collection(collectionType, _, _))
          if node == Node.nullNode =>
        TypedNode.CollectionTN(collectionType, List.empty)
      case (node, Type.Map(_, _, _, _)) if node == Node.nullNode =>
        TypedNode.MapTN(List.empty)
      case (node, IdRefCase()) =>
        val ref = Type.Ref("smithy4s", "ShapeId")
        val namespace :: name :: _ =
          node.asStringNode.get.getValue.split("#").toList
        def toField(value: String) = TypedNode.FieldTN.RequiredTN(
          NodeAndType(
            Node.from(value),
            Type.PrimitiveType(Primitive.String)
          )
        )
        TypedNode.StructureTN(
          ref,
          List("namespace" -> toField(namespace), "name" -> toField(name))
        )
      case (node, tpe) => throw UnhandledTraitBinding(node, tpe)
    }

  private object IdRefCase {
    def unapply(tpe: Type): Boolean = tpe match {
      case Type.ExternalType(
            _,
            fqn,
            _,
            _,
            Type.PrimitiveType(Primitive.String),
            _
          ) if fqn === "smithy4s.ShapeId" =>
        true
      case _ => false
    }
  }

  private def unfoldNodeAndTypeP(
      node: Node,
      p: Primitive
  ): TypedNode[NodeAndType] = {
    def notSupported(nodeAndPrimitive: (Node, Primitive)) =
      throw new NotImplementedError(
        s"Unsupported case: $nodeAndPrimitive"
      )
    (node, p) match {
      // String
      case (N.StringNode(str), Primitive.String) =>
        TypedNode.PrimitiveTN(Primitive.String, str)
      // Numeric
      case (N.NumberNode(num), Primitive.Int) =>
        TypedNode.PrimitiveTN(Primitive.Int, num.intValue())
      case (N.NumberNode(num), Primitive.Long) =>
        TypedNode.PrimitiveTN(Primitive.Long, num.longValue())
      case (N.NumberNode(num), Primitive.Double) =>
        TypedNode.PrimitiveTN(Primitive.Double, num.doubleValue())
      case (N.NumberNode(num), Primitive.Float) =>
        TypedNode.PrimitiveTN(Primitive.Float, num.floatValue())
      case (N.NumberNode(num), Primitive.Short) =>
        TypedNode.PrimitiveTN(Primitive.Short, num.shortValue())
      case (N.NumberNode(num), Primitive.BigDecimal) =>
        TypedNode.PrimitiveTN(
          Primitive.BigDecimal,
          BigDecimal(num.doubleValue())
        )
      case (N.NumberNode(num), Primitive.BigInteger) =>
        TypedNode.PrimitiveTN(Primitive.BigInteger, BigInt(num.intValue()))
      // Boolean
      case (N.BooleanNode(bool), Primitive.Bool) =>
        TypedNode.PrimitiveTN(Primitive.Bool, bool)
      case (node, Primitive.Document) =>
        TypedNode.PrimitiveTN(Primitive.Document, node)
      case (node, Primitive.String) if node == Node.nullNode =>
        TypedNode.PrimitiveTN(Primitive.String, "")
      case (node, Primitive.Int) if node == Node.nullNode =>
        TypedNode.PrimitiveTN(Primitive.Int, 0)
      case (node, Primitive.Long) if node == Node.nullNode =>
        TypedNode.PrimitiveTN(Primitive.Long, 0L)
      case (node, Primitive.Double) if node == Node.nullNode =>
        TypedNode.PrimitiveTN(Primitive.Double, 0.0)
      case (node, Primitive.Float) if node == Node.nullNode =>
        TypedNode.PrimitiveTN(Primitive.Float, 0.0f)
      case (node, Primitive.Short) if node == Node.nullNode =>
        TypedNode.PrimitiveTN(Primitive.Short, 0: Short)
      case (node, Primitive.Byte) if node == Node.nullNode =>
        TypedNode.PrimitiveTN(Primitive.Byte, 0.toByte)
      case (node, Primitive.Blob) if node == Node.nullNode =>
        TypedNode.PrimitiveTN(Primitive.Blob, Array.empty[Byte])
      case (node, Primitive.Bool) if node == Node.nullNode =>
        TypedNode.PrimitiveTN(Primitive.Bool, false)
      case timestamp @ (node, Primitive.Timestamp) =>
        val value = node match {
          case N.StringNode(str) =>
            Try(Instant.parse(str))
              .orElse(
                Try(ZonedDateTime.parse(str, httpDateFormatter).toInstant())
              )
              .toOption
              .getOrElse(notSupported(timestamp))
          case N.NumberNode(num) =>
            Instant.ofEpochSecond(num.longValue)
          case _ if node == Node.nullNode => java.time.Instant.ofEpochSecond(0)
          case _                          => notSupported(timestamp)
        }
        TypedNode.PrimitiveTN(Primitive.Timestamp, value)
      case (_, Primitive.Unit) =>
        TypedNode.PrimitiveTN(
          Primitive.Unit,
          ()
        )
      case (node @ N.StringNode(s), Primitive.Uuid) =>
        Try(UUID.fromString(s))
          .map(TypedNode.PrimitiveTN(Primitive.Uuid, _))
          .adaptErr { case e =>
            new Exception(
              s"UUID failed validation at codegen time. Defined at: ${node.getSourceLocation()}",
              e
            )
          }
          .get
      case other =>
        notSupported(other)
    }
  }

  private val httpDateFormatter = new DateTimeFormatterBuilder()
    .appendPattern("EEE, dd MMM yyyy HH:mm:ss z")
    .parseDefaulting(ChronoField.OFFSET_SECONDS, 0)
    .toFormatter(Locale.ENGLISH);

  private def extractReferenceConstructors(
      structure: StructureShape
  ): List[ReferenceConstructor] = {
    val referencesTrait = structure
      .getAllTraits()
      .asScala
      .find(_._1 == ShapeId.from("smithy.api#references"))
      .map(_._2)

    referencesTrait match {
      case None => Nil
      case Some(traitNode) =>
        val referencesArray = traitNode.toNode().expectArrayNode().asScala.toList

        referencesArray.flatMap { refNode =>
          val refObject = refNode.expectObjectNode()

          val resourceIdNode = refObject.getMember("resource")
          resourceIdNode.asScala match {
            case None => None
            case Some(node) =>
              val referencedId = ShapeId.from(node.expectStringNode().getValue())
              model.getShape(referencedId).asScala.flatMap { referencedShape =>
                extractStructureReferenceConstructor(
                  structure,
                  refObject,
                  referencedId,
                  referencedShape
                )
              }
          }
        }
    }
  }

  private def extractStructureReferenceConstructor(
      structure: StructureShape,
      refObject: software.amazon.smithy.model.node.ObjectNode,
      structureId: ShapeId,
      referencedShape: Shape
  ): Option[ReferenceConstructor] = {
    referencedShape.asStructureShape.asScala.map { referencedStructure =>
      val referenceName: String = structureId.getName()
      val referencedFieldNames: Map[String, String] =
        referencedStructure
          .getAllMembers()
          .asScala
          .keys
          .map { fieldName: String =>
            fieldName -> fieldName
          }
          .toMap

      val fieldMappings: Map[String, String] =
        refObject.getMember("ids").asScala match {
          case Some(idsNode) =>
            idsNode.expectObjectNode().getMembers().asScala.map { case (k, v) =>
              k.getValue() -> v.expectStringNode().getValue()
            }.toMap
          case None =>
            implicitMappings(
              structure,
              referencedFieldNames
            )
        }

      val mappedMemberNames: Set[String] = fieldMappings.values.toSet
      val extraParams: List[Field] = structure.fields.filter { field =>
        !mappedMemberNames.contains(field.name) &&
        field.modifier.required &&
        field.modifier.default.isEmpty
      }

      val referenceType: Type = Type.Ref(
        structureId.getNamespace(),
        structureId.getName()
      )

      ReferenceConstructor(
        referenceName,
        referenceType,
        fieldMappings,
        extraParams
      )
    }
  }

  private def implicitMappings(
      structure: StructureShape,
      sourceFieldNames: Map[String, String]
  ): Map[String, String] = {
    val structureMemberNames: Set[String] = structure.getAllMembers().asScala.keys.toSet
    sourceFieldNames.filter { case (fieldName, _) =>
      structureMemberNames.contains(fieldName)
    }
  }

  private val derivedFromTraitId: ShapeId =
    ShapeId.from("smithy4s.meta#derivedFrom")

  private def extractDerivedConstructors(
      structure: StructureShape,
      targetFields: List[Field]
  ): List[DerivedConstructor] = {
    val derivedFromTrait: Option[Trait] = structure
      .getAllTraits()
      .asScala
      .find(_._1 == derivedFromTraitId)
      .map(_._2)

    derivedFromTrait match {
      case None => Nil
      case Some(traitValue) =>
        val derivationsArray: List[Node] =
          traitValue.toNode().expectArrayNode().asScala.toList

        val resolved: List[(DerivedSource, List[(String, String, DerivedExpr)])] =
          derivationsArray.flatMap { derivationNode: Node =>
            val obj: ObjectNode = derivationNode.expectObjectNode()
            extractSingleDerivationEntry(obj, structure)
          }

        if (resolved.isEmpty) Nil
        else {
          val allSources: List[DerivedSource] = resolved.map(_._1)
          val allFieldExprs: List[(String, String, DerivedExpr)] =
            resolved.flatMap(_._2)

          if (allFieldExprs.isEmpty) Nil
          else {
            val mappedFieldNames: Set[String] =
              allFieldExprs.map(_._1).toSet

            val extraParams: List[Field] = targetFields.filter {
              field: Field =>
                !mappedFieldNames.contains(field.name) &&
                field.modifier.required &&
                field.modifier.default.isEmpty
            }

            List(DerivedConstructor(
              sources = allSources,
              fieldExpressions = allFieldExprs,
              extraParams = extraParams
            ))
          }
        }
    }
  }

  private def extractSingleDerivationEntry(
      obj: ObjectNode,
      targetStructure: StructureShape
  ): Option[(DerivedSource, List[(String, String, DerivedExpr)])] = {
    val sourceIdStr: Option[String] =
      obj.getMember("source").asScala.map(_.expectStringNode().getValue())

    sourceIdStr.flatMap { idStr: String =>
      val sourceShapeId: ShapeId = ShapeId.from(idStr)
      val shapeOpt: Option[Shape] = model.getShape(sourceShapeId).asScala
      if (shapeOpt.isEmpty) {
        System.err.println(
          s"[WARNING] @derivedFrom: source shape '$idStr' not found in model, skipping derivation entry"
        )
      }
      shapeOpt.flatMap { sourceShape: Shape =>
        val structOpt: Option[StructureShape] =
          sourceShape.asStructureShape().asScala
        if (structOpt.isEmpty) {
          System.err.println(
            s"[WARNING] @derivedFrom: source '$idStr' is not a structure shape, skipping derivation entry"
          )
        }
        structOpt.map { sourceStructure: StructureShape =>
            val sourceName: String = sourceShapeId.getName()
            val paramName: String =
              obj
                .getMember("as")
                .asScala
                .map(_.expectStringNode().getValue())
                .getOrElse(uncapitalise(sourceName))

            val mappingsNode: ObjectNode = obj
              .getMember("mappings")
              .asScala
              .map(_.expectObjectNode())
              .getOrElse(ObjectNode.builder().build())

            val fieldExpressions: List[(String, String, DerivedExpr)] =
              mappingsNode
                .getMembers()
                .asScala
                .flatMap { case (key: StringNode, value: Node) =>
                  val targetFieldName: String = key.getValue()
                  val exprString: String = value.expectStringNode().getValue()
                  DerivedExprParser.parse(exprString) match {
                    case Right(expr: DerivedExpr) =>
                      validateExpr(expr, sourceStructure, exprString) match {
                        case Right(_) =>
                          val typeCheckResult: Either[String, Unit] =
                            checkExprTypeCompatibility(
                              expr,
                              sourceStructure,
                              targetFieldName,
                              targetStructure,
                              exprString
                            )
                          typeCheckResult match {
                            case Right(_) =>
                              val resolved: DerivedExpr =
                                resolveExprOptionality(expr, sourceStructure)
                              val exprIsOptional: Boolean =
                                isExprResultOptional(resolved)
                              val targetIsRequired: Boolean =
                                targetStructure
                                  .getMember(targetFieldName)
                                  .asScala
                                  .exists(_.hasTrait(classOf[RequiredTrait]))
                              if (exprIsOptional && targetIsRequired) {
                                System.err.println(
                                  s"[WARNING] @derivedFrom on ${sourceShapeId.getName()}: expression '$exprString' produces an optional value but target field '$targetFieldName' is required"
                                )
                                List.empty[(String, String, DerivedExpr)]
                              } else
                                List((targetFieldName, paramName, resolved))
                            case Left(typeErr: String) =>
                              System.err.println(
                                s"[WARNING] @derivedFrom on ${sourceShapeId.getName()}: $typeErr"
                              )
                              List.empty[(String, String, DerivedExpr)]
                          }
                        case Left(err: String) =>
                          System.err.println(
                            s"[WARNING] @derivedFrom on ${sourceShapeId.getName()}: $err"
                          )
                          List.empty[(String, String, DerivedExpr)]
                      }
                    case Left(parseErr: DerivedExprParser.ParseError) =>
                      System.err.println(
                        s"[WARNING] @derivedFrom on ${sourceShapeId.getName()}: failed to parse expression '$exprString': $parseErr"
                      )
                      List.empty[(String, String, DerivedExpr)]
                  }
                }
                .toList

            val sourceType: Type = Type.Ref(
              sourceShapeId.getNamespace(),
              sourceShapeId.getName()
            )

            val derivedSource: DerivedSource = DerivedSource(
              sourceName = sourceName,
              sourceType = sourceType,
              paramName = paramName
            )

            (derivedSource, fieldExpressions)
        }
      }
    }
  }

  private sealed trait LiteralType

  private object LiteralType {
    case object StringLiteralType extends LiteralType
    case object NumberLiteralType extends LiteralType
    case object BooleanLiteralType extends LiteralType
  }

  private sealed trait FunctionValueType

  private object FunctionValueType {
    case class ShapeValue(shape: Shape) extends FunctionValueType
    case class LiteralValue(literalType: LiteralType) extends FunctionValueType
  }

  private sealed trait PredicateValueType

  private object PredicateValueType {
    case class ShapeValue(shape: Shape) extends PredicateValueType
    case class LiteralValue(literalType: LiteralType) extends PredicateValueType
  }

  private sealed trait ComparisonKind

  private object ComparisonKind {
    case object NumericKind extends ComparisonKind
    case object StringKind extends ComparisonKind
    case object BooleanKind extends ComparisonKind
    case object UnsupportedKind extends ComparisonKind
  }

  private def literalType(literal: LiteralExpr): LiteralType = literal match {
    case LiteralExpr.StringLiteral(_)  => LiteralType.StringLiteralType
    case LiteralExpr.NumberLiteral(_)  => LiteralType.NumberLiteralType
    case LiteralExpr.BooleanLiteral(_) => LiteralType.BooleanLiteralType
  }

  private def isNumericShape(shape: Shape): Boolean = {
    val shapeType: ShapeType = shape.getType()
    shapeType match {
      case ShapeType.BYTE        => true
      case ShapeType.SHORT       => true
      case ShapeType.INTEGER     => true
      case ShapeType.LONG        => true
      case ShapeType.FLOAT       => true
      case ShapeType.DOUBLE      => true
      case ShapeType.BIG_DECIMAL => true
      case ShapeType.BIG_INTEGER => true
      case _                     => false
    }
  }

  private def toComparisonKind(
      valueType: PredicateValueType
  ): ComparisonKind = valueType match {
    case PredicateValueType.ShapeValue(shape: Shape) =>
      val shapeType: ShapeType = shape.getType()
      if (isNumericShape(shape)) ComparisonKind.NumericKind
      else
        shapeType match {
          case ShapeType.STRING  => ComparisonKind.StringKind
          case ShapeType.BOOLEAN => ComparisonKind.BooleanKind
          case _                 => ComparisonKind.UnsupportedKind
        }
    case PredicateValueType.LiteralValue(literalKind: LiteralType) =>
      literalKind match {
        case LiteralType.StringLiteralType  => ComparisonKind.StringKind
        case LiteralType.NumberLiteralType  => ComparisonKind.NumericKind
        case LiteralType.BooleanLiteralType => ComparisonKind.BooleanKind
      }
  }

  private def isBooleanPredicateType(
      valueType: PredicateValueType
  ): Boolean =
    toComparisonKind(valueType) == ComparisonKind.BooleanKind

  private def literalCompatibleWithShape(
      literal: LiteralExpr,
      targetShape: Shape
  ): Boolean = {
    val literalKind: LiteralType = literalType(literal)
    val targetKind: ComparisonKind =
      toComparisonKind(PredicateValueType.ShapeValue(targetShape))
    literalKind match {
      case LiteralType.StringLiteralType =>
        targetKind == ComparisonKind.StringKind
      case LiteralType.NumberLiteralType =>
        targetKind == ComparisonKind.NumericKind
      case LiteralType.BooleanLiteralType =>
        targetKind == ComparisonKind.BooleanKind
    }
  }

  private def resolvePredicateValueType(
      expr: DerivedExpr,
      contextStructure: Option[StructureShape],
      elementShape: Shape,
      exprString: String
  ): Either[String, PredicateValueType] = expr match {
    case DerivedExpr.Identifier(_, _) | DerivedExpr.SubExpr(_, _) =>
      contextStructure match {
        case None =>
          val exprName: String = exprToString(expr)
          Left(
            s"expression '$exprString': predicate expression '$exprName' requires a structure element type"
          )
        case Some(struct: StructureShape) =>
          resolveExprTargetShape(expr, struct) match {
            case Some(target: Shape) =>
              Right(PredicateValueType.ShapeValue(target))
            case None =>
              val exprName: String = exprToString(expr)
              Left(
                s"expression '$exprString': predicate expression '$exprName' cannot resolve its type"
              )
          }
      }
    case DerivedExpr.Current =>
      Right(PredicateValueType.ShapeValue(elementShape))
    case DerivedExpr.Literal(literal: LiteralExpr) =>
      Right(PredicateValueType.LiteralValue(literalType(literal)))
    case _ =>
      val exprName: String = exprToString(expr)
      Left(
        s"expression '$exprString': predicate expression '$exprName' is not supported"
      )
  }

  private def validateComparisonTypes(
      op: ComparisonOp,
      leftType: PredicateValueType,
      rightType: PredicateValueType,
      exprString: String
  ): Either[String, Unit] = {
    val leftKind: ComparisonKind = toComparisonKind(leftType)
    val rightKind: ComparisonKind = toComparisonKind(rightType)
    val orderingOps: Set[ComparisonOp] =
      Set(ComparisonOp.Lt, ComparisonOp.Lte, ComparisonOp.Gt, ComparisonOp.Gte)
    if (orderingOps.contains(op)) {
      if (
        leftKind == ComparisonKind.NumericKind && rightKind == ComparisonKind.NumericKind
      ) Right(())
      else
        Left(
          s"expression '$exprString': '${op.symbol}' requires numeric operands"
        )
    } else {
      if (
        leftKind == rightKind && leftKind != ComparisonKind.UnsupportedKind
      ) Right(())
      else
        Left(
          s"expression '$exprString': '${op.symbol}' operands must have compatible types"
        )
    }
  }

  private def validatePredicate(
      predicate: PredicateExpr,
      contextStructure: Option[StructureShape],
      elementShape: Shape,
      exprString: String
  ): Either[String, Unit] = predicate match {
    case PredicateExpr.Comparison(left, op, right) =>
      for {
        leftType <- resolvePredicateValueType(
          left,
          contextStructure,
          elementShape,
          exprString
        )
        rightType <- resolvePredicateValueType(
          right,
          contextStructure,
          elementShape,
          exprString
        )
        _ <- validateComparisonTypes(op, leftType, rightType, exprString)
      } yield ()
    case PredicateExpr.AndPred(left, right) =>
      validatePredicate(left, contextStructure, elementShape, exprString)
        .flatMap((_: Unit) =>
          validatePredicate(right, contextStructure, elementShape, exprString)
        )
    case PredicateExpr.OrPred(left, right) =>
      validatePredicate(left, contextStructure, elementShape, exprString)
        .flatMap((_: Unit) =>
          validatePredicate(right, contextStructure, elementShape, exprString)
        )
    case PredicateExpr.NotPred(inner) =>
      validatePredicate(inner, contextStructure, elementShape, exprString)
    case PredicateExpr.LiteralPred(literal: LiteralExpr) =>
      literalType(literal) match {
        case LiteralType.BooleanLiteralType => Right(())
        case _ =>
          Left(
            s"expression '$exprString': predicate literal must be boolean"
          )
      }
    case PredicateExpr.ExprPred(expr: DerivedExpr) =>
      resolvePredicateValueType(
        expr,
        contextStructure,
        elementShape,
        exprString
      ).flatMap { valueType: PredicateValueType =>
        if (isBooleanPredicateType(valueType)) Right(())
        else
          Left(
            s"expression '$exprString': predicate expression must evaluate to boolean"
          )
      }
  }

  private[internals] def validateExpr(
      expr: DerivedExpr,
      contextShape: StructureShape,
      exprString: String
  ): Either[String, Unit] =
    validateExprWithContext(expr, Some(contextShape), None, exprString)

  private def validateExprWithContext(
      expr: DerivedExpr,
      contextStructure: Option[StructureShape],
      currentShape: Option[Shape],
      exprString: String
  ): Either[String, Unit] = expr match {
    case DerivedExpr.Identifier(name, _) =>
      contextStructure match {
        case Some(struct: StructureShape) =>
          val memberOpt: Option[MemberShape] =
            struct.getMember(name).asScala
          memberOpt match {
            case None =>
              Left(
                s"expression '$exprString': member '$name' does not exist on ${struct.getId()}"
              )
            case Some(_) => Right(())
          }
        case None =>
          Left(
            s"expression '$exprString': member '$name' cannot be resolved without a structure context"
          )
      }

    case DerivedExpr.SubExpr(left, right) =>
      validateExprWithContext(left, contextStructure, currentShape, exprString)
        .flatMap { _: Unit =>
          contextStructure match {
            case Some(struct: StructureShape) =>
              resolveIdentifierTargetStructure(left, struct) match {
                case Some(nextShape: StructureShape) =>
                  validateExprWithContext(
                    right,
                    Some(nextShape),
                    None,
                    exprString
                  )
                case None =>
                  val leftName: String = exprToString(left)
                  Left(
                    s"expression '$exprString': '$leftName' does not resolve to a structure shape"
                  )
              }
            case None =>
              val leftName: String = exprToString(left)
              Left(
                s"expression '$exprString': '$leftName' does not resolve to a structure shape"
              )
          }
        }

    case DerivedExpr.WildcardProjection(source, projected) =>
      validateExprWithContext(source, contextStructure, currentShape, exprString)
        .flatMap { _: Unit =>
          val sourceName: String = exprToString(source)
          resolveExprTargetShapeWithContext(
            source,
            contextStructure,
            currentShape
          ) match {
            case Some(targetShape: Shape) =>
              targetShape.asListShape().asScala match {
                case None =>
                  Left(
                    s"expression '$exprString': '[*]' requires a list type but '$sourceName' is ${targetShape.getType()}"
                  )
                case Some(listShape: ListShape) =>
                  model
                    .getShape(listShape.getMember().getTarget())
                    .asScala
                    .flatMap(_.asStructureShape().asScala) match {
                    case Some(memberStruct: StructureShape) =>
                      validateExprWithContext(
                        projected,
                        Some(memberStruct),
                        None,
                        exprString
                      )
                    case None => Right(())
                  }
              }
            case None =>
              Left(
                s"expression '$exprString': cannot resolve type of '$sourceName'"
              )
          }
        }

    case DerivedExpr.Flatten(source) =>
      validateExprWithContext(source, contextStructure, currentShape, exprString)
        .flatMap { _: Unit =>
          val sourceName: String = exprToString(source)
          resolveExprTargetShapeWithContext(
            source,
            contextStructure,
            currentShape
          ) match {
            case Some(targetShape: Shape) =>
              targetShape.asListShape().asScala match {
                case None =>
                  Left(
                    s"expression '$exprString': '[]' requires a list type but '$sourceName' is ${targetShape.getType()}"
                  )
                case Some(listShape: ListShape) =>
                  val memberTarget: Option[Shape] =
                    model.getShape(listShape.getMember().getTarget()).asScala
                  memberTarget.flatMap(_.asListShape().asScala) match {
                    case None =>
                      Left(
                        s"expression '$exprString': '[]' requires a list-of-lists but '$sourceName' member is not a list"
                      )
                    case Some(_) => Right(())
                  }
              }
            case None =>
              Left(
                s"expression '$exprString': cannot resolve type of '$sourceName'"
              )
          }
        }

    case DerivedExpr.Current => Right(())

    case DerivedExpr.Literal(_) => Right(())

    case DerivedExpr.FilterExpr(source, predicate) =>
      validateExprWithContext(source, contextStructure, currentShape, exprString)
        .flatMap { _: Unit =>
          val sourceName: String = exprToString(source)
          resolveExprTargetShapeWithContext(
            source,
            contextStructure,
            currentShape
          ) match {
            case Some(targetShape: Shape) =>
              targetShape.asListShape().asScala match {
                case None =>
                  Left(
                    s"expression '$exprString': '[?]' requires a list type but '$sourceName' is ${targetShape.getType()}"
                  )
                case Some(listShape: ListShape) =>
                  val memberTarget: Option[Shape] =
                    model.getShape(listShape.getMember().getTarget()).asScala
                  val memberStructure: Option[StructureShape] =
                    memberTarget.flatMap(_.asStructureShape().asScala)
                  memberTarget match {
                    case None =>
                      Left(
                        s"expression '$exprString': cannot resolve list member type for '$sourceName'"
                      )
                    case Some(elementShape: Shape) =>
                      validatePredicate(
                        predicate,
                        memberStructure,
                        elementShape,
                        exprString
                      )
                  }
              }
            case None =>
              Left(
                s"expression '$exprString': cannot resolve type of '$sourceName'"
              )
          }
        }

    case DerivedExpr.FunctionCall(name: String, args: List[ExprArg]) =>
      resolveFunctionCallValueType(
        name,
        args,
        contextStructure,
        currentShape,
        exprString
      ).map((_: FunctionValueType) => ())

    case DerivedExpr.PipeExpr(left, right) =>
      validateExprWithContext(left, contextStructure, currentShape, exprString)
        .flatMap { _: Unit =>
          val leftValueType: Either[String, FunctionValueType] =
            resolveExprValueType(left, contextStructure, currentShape, exprString)
          leftValueType.flatMap { valueType: FunctionValueType =>
            val nextCurrentShape: Option[Shape] = valueType match {
              case FunctionValueType.ShapeValue(shape: Shape) => Some(shape)
              case FunctionValueType.LiteralValue(literalType: LiteralType) =>
                shapeForLiteralType(literalType)
            }
            nextCurrentShape match {
              case Some(shape: Shape) =>
                val nextContext: Option[StructureShape] =
                  shape.asStructureShape().asScala
                validateExprWithContext(
                  right,
                  nextContext,
                  Some(shape),
                  exprString
                )
              case None =>
                Left(
                  s"expression '$exprString': pipe expression cannot resolve the left-hand side type"
                )
            }
          }
        }

    case DerivedExpr.IndexExpr(source, _) =>
      validateExprWithContext(source, contextStructure, currentShape, exprString)
        .flatMap { _: Unit =>
          resolveExprTargetShapeWithContext(
            source,
            contextStructure,
            currentShape
          ) match {
            case Some(targetShape: Shape) =>
              targetShape.asListShape().asScala match {
                case None =>
                  val sourceName: String = exprToString(source)
                  Left(
                    s"expression '$exprString': index expression requires a list type but '$sourceName' is ${targetShape.getType()}"
                  )
                case Some(_) => Right(())
              }
            case None =>
              val sourceName: String = exprToString(source)
              Left(
                s"expression '$exprString': cannot resolve type of '$sourceName'"
              )
          }
        }
  }

  private[internals] def isExprResultOptional(expr: DerivedExpr): Boolean =
    expr match {
      case DerivedExpr.Identifier(_, isOptional) => isOptional
      case DerivedExpr.SubExpr(left, right) =>
        isExprResultOptional(left) || isExprResultOptional(right)
      case DerivedExpr.WildcardProjection(source, _) =>
        isExprResultOptional(source)
      case DerivedExpr.Flatten(source) =>
        isExprResultOptional(source)
      case DerivedExpr.FilterExpr(source, _) =>
        isExprResultOptional(source)
      case DerivedExpr.IndexExpr(source, _) =>
        isExprResultOptional(source)
      case DerivedExpr.Current  => false
      case DerivedExpr.Literal(_) => false
      case DerivedExpr.FunctionCall(_, _) => false
      case DerivedExpr.PipeExpr(left, right) =>
        isExprResultOptional(left) || isExprResultOptional(right)
    }

  private[internals] def exprToString(expr: DerivedExpr): String = expr match {
    case DerivedExpr.Identifier(name, _) => name
    case DerivedExpr.Current             => "@"
    case DerivedExpr.SubExpr(left, right) =>
      s"${exprToString(left)}.${exprToString(right)}"
    case DerivedExpr.WildcardProjection(src, proj) =>
      s"${exprToString(src)}[*].${exprToString(proj)}"
    case DerivedExpr.Flatten(src) =>
      s"${exprToString(src)}[]"
    case DerivedExpr.Literal(literal: LiteralExpr) =>
      literalToString(literal)
    case DerivedExpr.FilterExpr(source, predicate) =>
      s"${exprToString(source)}[?${predicateToString(predicate)}]"
    case DerivedExpr.FunctionCall(name, args) =>
      val renderedArgs: String = args.map(exprArgToString).mkString(", ")
      s"$name($renderedArgs)"
    case DerivedExpr.PipeExpr(left, right) =>
      s"${exprToString(left)} | ${exprToString(right)}"
    case DerivedExpr.IndexExpr(source, index) =>
      s"${exprToString(source)}[$index]"
  }

  private def literalToString(literal: LiteralExpr): String = {
    val escaped: String = literal match {
      case LiteralExpr.StringLiteral(value: String) =>
        val inner: String = value
          .replace("\\\\", "\\\\\\\\")
          .replace("'", "\\\\'")
        s"'$inner'"
      case LiteralExpr.NumberLiteral(value: BigDecimal) =>
        s"`${value.toString}`"
      case LiteralExpr.BooleanLiteral(value: Boolean) =>
        s"`${value.toString}`"
    }
    escaped
  }

  private def exprArgToString(arg: ExprArg): String = arg match {
    case ExprArg.ExprValue(value: DerivedExpr) => exprToString(value)
    case ExprArg.ExprRef(value: DerivedExpr)   => s"&${exprToString(value)}"
  }

  private def predicateToString(predicate: PredicateExpr): String =
    predicate match {
      case PredicateExpr.Comparison(left, op, right) =>
        s"${exprToString(left)} ${op.symbol} ${exprToString(right)}"
      case PredicateExpr.AndPred(left, right) =>
        s"(${predicateToString(left)} && ${predicateToString(right)})"
      case PredicateExpr.OrPred(left, right) =>
        s"(${predicateToString(left)} || ${predicateToString(right)})"
      case PredicateExpr.NotPred(inner) =>
        s"!(${predicateToString(inner)})"
      case PredicateExpr.LiteralPred(literal: LiteralExpr) =>
        literalToString(literal)
      case PredicateExpr.ExprPred(expr: DerivedExpr) =>
        exprToString(expr)
    }

  private def checkExprTypeCompatibility(
      expr: DerivedExpr,
      sourceStructure: StructureShape,
      targetFieldName: String,
      targetStructure: StructureShape,
      exprString: String
  ): Either[String, Unit] = {
    val targetMemberOpt: Option[MemberShape] =
      targetStructure.getMember(targetFieldName).asScala
    targetMemberOpt match {
      case None =>
        Left(
          s"expression '$exprString': target field '$targetFieldName' does not exist on ${targetStructure.getId()}"
        )
      case Some(targetMember: MemberShape) =>
        val targetShapeId: ShapeId = targetMember.getTarget()
        resolveExprResultShapeId(expr, sourceStructure, targetShapeId)
    }
  }

  private def resolveExprResultShapeId(
      expr: DerivedExpr,
      contextShape: StructureShape,
      targetShapeId: ShapeId
  ): Either[String, Unit] = expr match {
    case DerivedExpr.Identifier(name, _) =>
      val memberOpt: Option[MemberShape] =
        contextShape.getMember(name).asScala
      memberOpt match {
        case None => Right(())
        case Some(member: MemberShape) =>
          val exprShapeId: ShapeId = member.getTarget()
          if (exprShapeId == targetShapeId) Right(())
          else
            Left(
              s"expression '${exprToString(expr)}': type mismatch — expression resolves to '${exprShapeId.getName()}' but target expects '${targetShapeId.getName()}'"
            )
      }

    case DerivedExpr.SubExpr(left, right) =>
      resolveIdentifierTargetStructure(left, contextShape) match {
        case Some(nextShape: StructureShape) =>
          resolveExprResultShapeId(right, nextShape, targetShapeId)
        case None => Right(())
      }

    case DerivedExpr.WildcardProjection(source, projected) =>
      val targetShape: Option[Shape] =
        model.getShape(targetShapeId).asScala
      targetShape.flatMap(_.asListShape().asScala) match {
        case None =>
          Left(
            s"expression '${exprToString(expr)}': target field expects '${targetShapeId.getName()}' but expression produces a list"
          )
        case Some(targetList: ListShape) =>
          val targetMemberShapeId: ShapeId =
            targetList.getMember().getTarget()
          resolveExprTargetShape(source, contextShape).flatMap(
            _.asListShape().asScala
          ) match {
            case None => Right(())
            case Some(sourceList: ListShape) =>
              val sourceMemberTarget: Option[Shape] =
                model.getShape(sourceList.getMember().getTarget()).asScala
              sourceMemberTarget.flatMap(_.asStructureShape().asScala) match {
                case Some(memberStruct: StructureShape) =>
                  resolveExprResultShapeId(
                    projected,
                    memberStruct,
                    targetMemberShapeId
                  )
                case None => Right(())
              }
          }
      }

    case DerivedExpr.Flatten(source) =>
      val targetShape: Option[Shape] =
        model.getShape(targetShapeId).asScala
      targetShape.flatMap(_.asListShape().asScala) match {
        case None =>
          Left(
            s"expression '${exprToString(expr)}': target field expects '${targetShapeId.getName()}' but expression produces a list"
          )
        case Some(targetList: ListShape) =>
          val targetMemberShapeId: ShapeId =
            targetList.getMember().getTarget()
          resolveExprTargetShape(source, contextShape).flatMap(
            _.asListShape().asScala
          ) match {
            case None => Right(())
            case Some(outerList: ListShape) =>
              val innerListOpt: Option[ListShape] =
                model
                  .getShape(outerList.getMember().getTarget())
                  .asScala
                  .flatMap(_.asListShape().asScala)
              innerListOpt match {
                case None => Right(())
                case Some(innerList: ListShape) =>
                  val innerMemberShapeId: ShapeId =
                    innerList.getMember().getTarget()
                  if (innerMemberShapeId == targetMemberShapeId) Right(())
                  else
                    Left(
                      s"expression '${exprToString(expr)}': type mismatch — flattened element type '${innerMemberShapeId.getName()}' doesn't match target list element type '${targetMemberShapeId.getName()}'"
                    )
              }
          }
      }

    case DerivedExpr.Current =>
      if (contextShape.getId() == targetShapeId) Right(())
      else
        Left(
          s"expression '${exprToString(expr)}': type mismatch — expression resolves to '${contextShape.getId().getName()}' but target expects '${targetShapeId.getName()}'"
        )

    case DerivedExpr.Literal(literal: LiteralExpr) =>
      val targetShapeOpt: Option[Shape] =
        model.getShape(targetShapeId).asScala
      targetShapeOpt match {
        case None => Right(())
        case Some(targetShape: Shape) =>
          if (literalCompatibleWithShape(literal, targetShape)) Right(())
          else
            Left(
              s"expression '${exprToString(expr)}': literal type does not match target '${targetShapeId.getName()}'"
            )
      }

    case DerivedExpr.FilterExpr(source, _) =>
      val targetShapeOpt: Option[Shape] =
        model.getShape(targetShapeId).asScala
      targetShapeOpt.flatMap(_.asListShape().asScala) match {
        case None =>
          Left(
            s"expression '${exprToString(expr)}': target field expects '${targetShapeId.getName()}' but expression produces a list"
          )
        case Some(targetList: ListShape) =>
          resolveExprTargetShape(source, contextShape).flatMap(
            _.asListShape().asScala
          ) match {
            case None => Right(())
            case Some(sourceList: ListShape) =>
              val sourceMemberShapeId: ShapeId =
                sourceList.getMember().getTarget()
              val targetMemberShapeId: ShapeId =
                targetList.getMember().getTarget()
              if (sourceMemberShapeId == targetMemberShapeId) Right(())
              else
                Left(
                  s"expression '${exprToString(expr)}': type mismatch — filtered element type '${sourceMemberShapeId.getName()}' doesn't match target list element type '${targetMemberShapeId.getName()}'"
                )
          }
      }

    case DerivedExpr.IndexExpr(source, _) =>
      resolveExprTargetShape(source, contextShape).flatMap(
        _.asListShape().asScala
      ) match {
        case None => Right(())
        case Some(sourceList: ListShape) =>
          val sourceMemberShapeId: ShapeId =
            sourceList.getMember().getTarget()
          if (sourceMemberShapeId == targetShapeId) Right(())
          else
            Left(
              s"expression '${exprToString(expr)}': type mismatch — indexed element type '${sourceMemberShapeId.getName()}' doesn't match target '${targetShapeId.getName()}'"
            )
      }

    case DerivedExpr.FunctionCall(name: String, args: List[ExprArg]) =>
      resolveFunctionCallValueType(
        name,
        args,
        Some(contextShape),
        None,
        exprToString(expr)
      ).flatMap {
        case FunctionValueType.ShapeValue(resultShape: Shape) =>
          val targetShapeOpt: Option[Shape] =
            model.getShape(targetShapeId).asScala
          targetShapeOpt match {
            case None => Right(())
            case Some(targetShape: Shape) =>
              (resultShape.asListShape().asScala, targetShape.asListShape().asScala) match {
                case (Some(resultList: ListShape), Some(targetList: ListShape)) =>
                  val resultMember: ShapeId = resultList.getMember().getTarget()
                  val targetMember: ShapeId = targetList.getMember().getTarget()
                  if (resultMember == targetMember) Right(())
                  else
                    Left(
                      s"expression '${exprToString(expr)}': type mismatch — list element type '${resultMember.getName()}' doesn't match target list element type '${targetMember.getName()}'"
                    )
                case _ =>
                  if (resultShape.getId() == targetShapeId) Right(())
                  else
                    Left(
                      s"expression '${exprToString(expr)}': type mismatch — expression resolves to '${resultShape.getId().getName()}' but target expects '${targetShapeId.getName()}'"
                    )
              }
          }
        case FunctionValueType.LiteralValue(literalType: LiteralType) =>
          val targetShapeOpt: Option[Shape] =
            model.getShape(targetShapeId).asScala
          targetShapeOpt match {
            case None => Right(())
            case Some(targetShape: Shape) =>
              if (literalTypeCompatibleWithShape(literalType, targetShape))
                Right(())
              else
                Left(
                  s"expression '${exprToString(expr)}': literal type does not match target '${targetShapeId.getName()}'"
                )
          }
      }

    case DerivedExpr.PipeExpr(left, right) =>
      val exprString: String = exprToString(expr)
      val leftValueType: Either[String, FunctionValueType] =
        resolveExprValueType(left, Some(contextShape), None, exprString)
      leftValueType.flatMap { valueType: FunctionValueType =>
        val nextCurrentShape: Option[Shape] = valueType match {
          case FunctionValueType.ShapeValue(shape: Shape) => Some(shape)
          case FunctionValueType.LiteralValue(literalType: LiteralType) =>
            shapeForLiteralType(literalType)
        }
        nextCurrentShape match {
          case Some(shape: Shape) =>
            val nextContext: Option[StructureShape] =
              shape.asStructureShape().asScala
            resolveExprValueType(
              right,
              nextContext,
              Some(shape),
              exprString
            ).flatMap {
              case FunctionValueType.ShapeValue(resultShape: Shape) =>
                compareResolvedShapeToTarget(resultShape, targetShapeId, expr)
              case FunctionValueType.LiteralValue(literalType: LiteralType) =>
                val targetShapeOpt: Option[Shape] =
                  model.getShape(targetShapeId).asScala
                targetShapeOpt match {
                  case None => Right(())
                  case Some(targetShape: Shape) =>
                    if (literalTypeCompatibleWithShape(literalType, targetShape))
                      Right(())
                    else
                      Left(
                        s"expression '$exprString': literal type does not match target '${targetShapeId.getName()}'"
                      )
                }
            }
          case None =>
            Left(
              s"expression '$exprString': pipe expression cannot resolve the left-hand side type"
            )
        }
      }
  }

  private def resolveExprTargetShape(
      expr: DerivedExpr,
      contextShape: StructureShape
  ): Option[Shape] =
    resolveExprTargetShapeWithContext(expr, Some(contextShape), None)

  private def resolveExprTargetShapeWithContext(
      expr: DerivedExpr,
      contextStructure: Option[StructureShape],
      currentShape: Option[Shape]
  ): Option[Shape] = expr match {
    case DerivedExpr.Identifier(name, _) =>
      contextStructure.flatMap { struct: StructureShape =>
        for {
          member <- struct.getMember(name).asScala
          target <- model.getShape(member.getTarget()).asScala
        } yield target
      }
    case DerivedExpr.SubExpr(left, right) =>
      contextStructure.flatMap { struct: StructureShape =>
        resolveIdentifierTargetStructure(left, struct).flatMap {
          nextShape: StructureShape =>
            resolveExprTargetShapeWithContext(right, Some(nextShape), None)
        }
      }
    case DerivedExpr.WildcardProjection(source, projected) =>
      resolveExprTargetShapeWithContext(source, contextStructure, currentShape)
        .flatMap(_.asListShape().asScala)
        .flatMap { listShape: ListShape =>
          val memberTargetOpt: Option[Shape] =
            model.getShape(listShape.getMember().getTarget()).asScala
          memberTargetOpt.flatMap(_.asStructureShape().asScala) match {
            case Some(memberStruct: StructureShape) =>
              resolveExprTargetShapeWithContext(
                projected,
                Some(memberStruct),
                None
              ).map { (projectedShape: Shape) =>
                buildListShape(projectedShape.getId())
              }
            case None =>
              Some(buildListShape(listShape.getMember().getTarget()))
          }
        }
    case DerivedExpr.Flatten(source) =>
      resolveExprTargetShapeWithContext(source, contextStructure, currentShape)
        .flatMap(_.asListShape().asScala)
        .flatMap { listShape: ListShape =>
          val memberTargetOpt: Option[Shape] =
            model.getShape(listShape.getMember().getTarget()).asScala
          memberTargetOpt.flatMap(_.asListShape().asScala).map {
            (innerList: ListShape) =>
              buildListShape(innerList.getMember().getTarget())
          }
        }
    case DerivedExpr.Current => currentShape.orElse(contextStructure)
    case DerivedExpr.FilterExpr(source, _) =>
      resolveExprTargetShapeWithContext(source, contextStructure, currentShape)
        .flatMap(_.asListShape().asScala.map((shape: ListShape) => shape))
    case DerivedExpr.IndexExpr(source, _) =>
      resolveExprTargetShapeWithContext(source, contextStructure, currentShape)
        .flatMap(_.asListShape().asScala)
        .flatMap { listShape: ListShape =>
          model.getShape(listShape.getMember().getTarget()).asScala
        }
    case DerivedExpr.FunctionCall(name: String, args: List[ExprArg]) =>
      resolveFunctionCallValueType(
        name,
        args,
        contextStructure,
        currentShape,
        exprToString(expr)
      ).toOption.flatMap {
        case FunctionValueType.ShapeValue(shape: Shape) => Some(shape)
        case FunctionValueType.LiteralValue(literalType: LiteralType) =>
          shapeForLiteralType(literalType)
      }
    case DerivedExpr.PipeExpr(left, right) =>
      val exprString: String = exprToString(expr)
      val leftValueType: Either[String, FunctionValueType] =
        resolveExprValueType(left, contextStructure, currentShape, exprString)
      leftValueType.toOption.flatMap { valueType: FunctionValueType =>
        val nextShape: Option[Shape] = valueType match {
          case FunctionValueType.ShapeValue(shape: Shape) => Some(shape)
          case FunctionValueType.LiteralValue(literalType: LiteralType) =>
            shapeForLiteralType(literalType)
        }
        nextShape.flatMap { shape: Shape =>
          val nextContext: Option[StructureShape] =
            shape.asStructureShape().asScala
          resolveExprTargetShapeWithContext(
            right,
            nextContext,
            Some(shape)
          )
        }
      }
    case _ => None
  }

  private def compareResolvedShapeToTarget(
      resolvedShape: Shape,
      targetShapeId: ShapeId,
      expr: DerivedExpr
  ): Either[String, Unit] = {
    val targetShapeOpt: Option[Shape] =
      model.getShape(targetShapeId).asScala
    targetShapeOpt match {
      case None => Right(())
      case Some(targetShape: Shape) =>
        (resolvedShape.asListShape().asScala, targetShape.asListShape().asScala) match {
          case (Some(resultList: ListShape), Some(targetList: ListShape)) =>
            val resultMember: ShapeId = resultList.getMember().getTarget()
            val targetMember: ShapeId = targetList.getMember().getTarget()
            if (resultMember == targetMember) Right(())
            else
              Left(
                s"expression '${exprToString(expr)}': type mismatch — list element type '${resultMember.getName()}' doesn't match target list element type '${targetMember.getName()}'"
              )
          case _ =>
            if (resolvedShape.getId() == targetShapeId) Right(())
            else
              Left(
                s"expression '${exprToString(expr)}': type mismatch — expression resolves to '${resolvedShape.getId().getName()}' but target expects '${targetShapeId.getName()}'"
              )
        }
    }
  }

  private[internals] def resolveExprOptionality(
      expr: DerivedExpr,
      contextShape: StructureShape
  ): DerivedExpr = expr match {
    case DerivedExpr.Identifier(name, _) =>
      val memberOpt: Option[MemberShape] =
        contextShape.getMember(name).asScala
      val isOpt: Boolean = memberOpt.exists { m: MemberShape =>
        !m.hasTrait(classOf[RequiredTrait])
      }
      DerivedExpr.Identifier(name, isOpt)

    case DerivedExpr.SubExpr(left, right) =>
      val resolvedLeft: DerivedExpr =
        resolveExprOptionality(left, contextShape)
      val nextShape: Option[StructureShape] =
        resolveIdentifierTargetStructure(left, contextShape)
      val resolvedRight: DerivedExpr = nextShape match {
        case Some(s: StructureShape) => resolveExprOptionality(right, s)
        case None                    => right
      }
      DerivedExpr.SubExpr(resolvedLeft, resolvedRight)

    case DerivedExpr.WildcardProjection(source, projected) =>
      val resolvedSource: DerivedExpr =
        resolveExprOptionality(source, contextShape)
      val listMemberStructure: Option[StructureShape] =
        resolveListMemberStructure(source, contextShape)
      val resolvedProjected: DerivedExpr = listMemberStructure match {
        case Some(s: StructureShape) =>
          resolveExprOptionality(projected, s)
        case None => projected
      }
      DerivedExpr.WildcardProjection(resolvedSource, resolvedProjected)

    case DerivedExpr.Flatten(source) =>
      val resolvedSource: DerivedExpr =
        resolveExprOptionality(source, contextShape)
      DerivedExpr.Flatten(resolvedSource)
    case DerivedExpr.FilterExpr(source, predicate) =>
      val resolvedSource: DerivedExpr =
        resolveExprOptionality(source, contextShape)
      val listMemberStructure: Option[StructureShape] =
        resolveListMemberStructure(source, contextShape)
      val resolvedPredicate: PredicateExpr =
        resolvePredicateOptionality(
          predicate,
          listMemberStructure,
          contextShape
        )
      DerivedExpr.FilterExpr(resolvedSource, resolvedPredicate)
    case DerivedExpr.Current => DerivedExpr.Current
    case DerivedExpr.Literal(literal: LiteralExpr) =>
      DerivedExpr.Literal(literal)
    case DerivedExpr.FunctionCall(name: String, args: List[ExprArg]) =>
      val resolvedArgs: List[ExprArg] = args.map {
        case ExprArg.ExprValue(value: DerivedExpr) =>
          ExprArg.ExprValue(resolveExprOptionality(value, contextShape))
        case ExprArg.ExprRef(value: DerivedExpr) =>
          ExprArg.ExprRef(resolveExprOptionality(value, contextShape))
      }
      DerivedExpr.FunctionCall(name, resolvedArgs)
    case DerivedExpr.PipeExpr(left, right) =>
      val resolvedLeft: DerivedExpr =
        resolveExprOptionality(left, contextShape)
      val resolvedRight: DerivedExpr =
        resolveExprOptionality(right, contextShape)
      DerivedExpr.PipeExpr(resolvedLeft, resolvedRight)
    case DerivedExpr.IndexExpr(source, index) =>
      val resolvedSource: DerivedExpr =
        resolveExprOptionality(source, contextShape)
      DerivedExpr.IndexExpr(resolvedSource, index)
  }

  private def resolvePredicateOptionality(
      predicate: PredicateExpr,
      contextStructure: Option[StructureShape],
      contextShape: StructureShape
  ): PredicateExpr = predicate match {
    case PredicateExpr.Comparison(left, op, right) =>
      val resolvedLeft: DerivedExpr = contextStructure match {
        case Some(struct: StructureShape) =>
          resolveExprOptionality(left, struct)
        case None =>
          resolveExprOptionality(left, contextShape)
      }
      val resolvedRight: DerivedExpr = contextStructure match {
        case Some(struct: StructureShape) =>
          resolveExprOptionality(right, struct)
        case None =>
          resolveExprOptionality(right, contextShape)
      }
      PredicateExpr.Comparison(resolvedLeft, op, resolvedRight)
    case PredicateExpr.AndPred(left, right) =>
      val resolvedLeft: PredicateExpr =
        resolvePredicateOptionality(left, contextStructure, contextShape)
      val resolvedRight: PredicateExpr =
        resolvePredicateOptionality(right, contextStructure, contextShape)
      PredicateExpr.AndPred(resolvedLeft, resolvedRight)
    case PredicateExpr.OrPred(left, right) =>
      val resolvedLeft: PredicateExpr =
        resolvePredicateOptionality(left, contextStructure, contextShape)
      val resolvedRight: PredicateExpr =
        resolvePredicateOptionality(right, contextStructure, contextShape)
      PredicateExpr.OrPred(resolvedLeft, resolvedRight)
    case PredicateExpr.NotPred(inner) =>
      val resolvedInner: PredicateExpr =
        resolvePredicateOptionality(inner, contextStructure, contextShape)
      PredicateExpr.NotPred(resolvedInner)
    case PredicateExpr.LiteralPred(literal: LiteralExpr) =>
      PredicateExpr.LiteralPred(literal)
    case PredicateExpr.ExprPred(expr: DerivedExpr) =>
      val resolvedExpr: DerivedExpr = contextStructure match {
        case Some(struct: StructureShape) =>
          resolveExprOptionality(expr, struct)
        case None =>
          resolveExprOptionality(expr, contextShape)
      }
      PredicateExpr.ExprPred(resolvedExpr)
  }

  private def resolveIdentifierTargetStructure(
      expr: DerivedExpr,
      contextShape: StructureShape
  ): Option[StructureShape] = expr match {
    case DerivedExpr.Identifier(name, _) =>
      for {
        member <- contextShape.getMember(name).asScala
        target <- model.getShape(member.getTarget()).asScala
        struct <- target.asStructureShape().asScala
      } yield struct
    case DerivedExpr.SubExpr(left, right) =>
      resolveIdentifierTargetStructure(left, contextShape).flatMap {
        nextShape: StructureShape =>
          resolveIdentifierTargetStructure(right, nextShape)
      }
    case DerivedExpr.Current => Some(contextShape)
    case _ => None
  }

  private def resolveListMemberStructure(
      expr: DerivedExpr,
      contextShape: StructureShape
  ): Option[StructureShape] = expr match {
    case DerivedExpr.Identifier(name, _) =>
      for {
        member <- contextShape.getMember(name).asScala
        target <- model.getShape(member.getTarget()).asScala
        listShape <- target.asListShape().asScala
        memberTarget <- model.getShape(listShape.getMember().getTarget()).asScala
        struct <- memberTarget.asStructureShape().asScala
      } yield struct
    case DerivedExpr.SubExpr(left, right) =>
      resolveIdentifierTargetStructure(left, contextShape).flatMap {
        nextShape: StructureShape =>
          resolveListMemberStructure(right, nextShape)
      }
    case DerivedExpr.FilterExpr(source, _) =>
      resolveListMemberStructure(source, contextShape)
    case _ => None
  }

}
