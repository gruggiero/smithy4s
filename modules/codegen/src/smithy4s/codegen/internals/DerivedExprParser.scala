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

private[internals] object DerivedExprParser {

  sealed trait ParseError
  object ParseError {
    case class UnexpectedChar(pos: Int, expected: String, got: Char)
        extends ParseError {
      override def toString: String =
        s"Unexpected character at position $pos: expected $expected, got '$got'"
    }
    case class UnexpectedEnd(expected: String) extends ParseError {
      override def toString: String =
        s"Unexpected end of expression: expected $expected"
    }
    case class TrailingInput(pos: Int, remaining: String) extends ParseError {
      override def toString: String =
        s"Trailing input at position $pos: '$remaining'"
    }
    case class EmptyExpression() extends ParseError {
      override def toString: String = "Expression is empty"
    }
  }

  def parse(input: String): Either[ParseError, DerivedExpr] = {
    val trimmed: String = input.trim
    if (trimmed.isEmpty) Left(ParseError.EmptyExpression())
    else {
      parsePipeExpr(trimmed, 0).flatMap { case (expr: DerivedExpr, pos: Int) =>
        val endPos: Int = consumeWhitespace(trimmed, pos)
        if (endPos == trimmed.length) Right(expr)
        else Left(ParseError.TrailingInput(endPos, trimmed.substring(endPos)))
      }
    }
  }

  private def parsePipeExpr(
      input: String,
      pos: Int
  ): Either[ParseError, (DerivedExpr, Int)] = {
    parseExprNoPipe(input, pos).flatMap {
      case (expr: DerivedExpr, nextPos: Int) =>
        parsePipeTail(input, nextPos, expr)
    }
  }

  private def parsePipeTail(
      input: String,
      pos: Int,
      left: DerivedExpr
  ): Either[ParseError, (DerivedExpr, Int)] = {
    val nextPos: Int = consumeWhitespace(input, pos)
    if (nextPos < input.length && input.charAt(nextPos) == '|')
      parseExprNoPipe(input, nextPos + 1).flatMap {
        case (right: DerivedExpr, afterRight: Int) =>
          parsePipeTail(
            input,
            afterRight,
            DerivedExpr.PipeExpr(left, right)
          )
      }
    else Right((left, nextPos))
  }

  private def parseExprNoPipe(
      input: String,
      pos: Int
  ): Either[ParseError, (DerivedExpr, Int)] = {
    parsePrimary(input, pos).flatMap {
      case (expr: DerivedExpr, nextPos: Int) =>
        parseSuffix(input, nextPos, expr)
    }
  }

  private def parsePrimary(
      input: String,
      pos: Int
  ): Either[ParseError, (DerivedExpr, Int)] = {
    val startPos: Int = consumeWhitespace(input, pos)
    if (startPos >= input.length)
      Left(ParseError.UnexpectedEnd("expression"))
    else
      input.charAt(startPos) match {
        case '@' => Right((DerivedExpr.Current, startPos + 1))
        case '\'' => parseStringLiteral(input, startPos)
        case '`' => parseBacktickLiteral(input, startPos)
        case '[' => parseBracket(input, startPos, DerivedExpr.Current)
        case _ => parseIdentifierOrFunction(input, startPos)
      }
  }

  private def parseIdentifierOrFunction(
      input: String,
      pos: Int
  ): Either[ParseError, (DerivedExpr, Int)] = {
    parseIdentifier(input, pos).flatMap {
      case (DerivedExpr.Identifier(name: String, _), nextPos: Int) =>
        val afterWs: Int = consumeWhitespace(input, nextPos)
        if (afterWs < input.length && input.charAt(afterWs) == '(')
          parseFunctionArgs(input, afterWs + 1).map {
            case (args: List[ExprArg], endPos: Int) =>
              (DerivedExpr.FunctionCall(name, args), endPos)
          }
        else Right((DerivedExpr.Identifier(name), nextPos))
      case (other: DerivedExpr, nextPos: Int) =>
        Right((other, nextPos))
    }
  }

  private def parseFunctionArgs(
      input: String,
      pos: Int
  ): Either[ParseError, (List[ExprArg], Int)] = {
    val startPos: Int = consumeWhitespace(input, pos)
    if (startPos >= input.length)
      Left(ParseError.UnexpectedEnd(")"))
    else if (input.charAt(startPos) == ')') Right((List.empty, startPos + 1))
    else
      parseExprArg(input, startPos).flatMap {
        case (firstArg: ExprArg, nextPos: Int) =>
          parseFunctionArgTail(input, nextPos, List(firstArg))
      }
  }

  private def parseFunctionArgTail(
      input: String,
      pos: Int,
      acc: List[ExprArg]
  ): Either[ParseError, (List[ExprArg], Int)] = {
    val nextPos: Int = consumeWhitespace(input, pos)
    if (nextPos >= input.length)
      Left(ParseError.UnexpectedEnd(")"))
    else
      input.charAt(nextPos) match {
        case ',' =>
          parseExprArg(input, nextPos + 1).flatMap {
            case (arg: ExprArg, afterArg: Int) =>
              parseFunctionArgTail(input, afterArg, acc :+ arg)
          }
        case ')' => Right((acc, nextPos + 1))
        case other =>
          Left(ParseError.UnexpectedChar(nextPos, "',' or ')'", other))
      }
  }

  private def parseExprArg(
      input: String,
      pos: Int
  ): Either[ParseError, (ExprArg, Int)] = {
    val nextPos: Int = consumeWhitespace(input, pos)
    if (nextPos >= input.length)
      Left(ParseError.UnexpectedEnd("expression argument"))
    else if (input.charAt(nextPos) == '&')
      parseExprNoPipe(input, nextPos + 1).map {
        case (expr: DerivedExpr, endPos: Int) =>
          (ExprArg.ExprRef(expr), endPos)
      }
    else
      parseExprNoPipe(input, nextPos).map {
        case (expr: DerivedExpr, endPos: Int) =>
          (ExprArg.ExprValue(expr), endPos)
      }
  }

  private def parseSuffix(
      input: String,
      pos: Int,
      current: DerivedExpr
  ): Either[ParseError, (DerivedExpr, Int)] = {
    val nextPos: Int = consumeWhitespace(input, pos)
    if (nextPos >= input.length) Right((current, nextPos))
    else
      input.charAt(nextPos) match {
        case '.' =>
          parseExprNoPipe(input, nextPos + 1).flatMap {
            case (right: DerivedExpr, afterRight: Int) =>
              val combined: DerivedExpr = DerivedExpr.SubExpr(current, right)
              Right((combined, afterRight))
          }
        case '[' =>
          parseBracket(input, nextPos, current)
        case _ =>
          Right((current, nextPos))
      }
  }

  private def parseBracket(
      input: String,
      pos: Int,
      current: DerivedExpr
  ): Either[ParseError, (DerivedExpr, Int)] = {
    val afterBracketStart: Int = consumeWhitespace(input, pos + 1)
    if (afterBracketStart >= input.length)
      Left(ParseError.UnexpectedEnd("'*]' or ']'"))
    else
      input.charAt(afterBracketStart) match {
        case '*' =>
          val afterStar: Int = consumeWhitespace(input, afterBracketStart + 1)
          if (afterStar >= input.length)
            Left(ParseError.UnexpectedEnd("']' after '*'"))
          else if (input.charAt(afterStar) != ']')
            Left(
              ParseError.UnexpectedChar(afterStar, "']'", input.charAt(afterStar))
            )
          else {
            val afterBracket: Int = afterStar + 1
            val afterWs: Int = consumeWhitespace(input, afterBracket)
            if (afterWs >= input.length || input.charAt(afterWs) != '.')
              Left(
                ParseError.UnexpectedEnd(
                  "'.' after '[*]' (projection requires a sub-expression)"
                )
              )
            else
              parseExprNoPipe(input, afterWs + 1).flatMap {
                case (projected: DerivedExpr, nextPos: Int) =>
                  val projection: DerivedExpr =
                    DerivedExpr.WildcardProjection(current, projected)
                  Right((projection, nextPos))
              }
          }
        case ']' =>
          val afterBracket: Int = afterBracketStart + 1
          val flattened: DerivedExpr = DerivedExpr.Flatten(current)
          parseSuffix(input, afterBracket, flattened)
        case '?' =>
          parsePredicate(input, afterBracketStart + 1).flatMap {
            case (predicate: PredicateExpr, afterPred: Int) =>
              val afterWs: Int = consumeWhitespace(input, afterPred)
              if (afterWs >= input.length)
                Left(ParseError.UnexpectedEnd("']' after predicate"))
              else if (input.charAt(afterWs) != ']')
                Left(ParseError.UnexpectedChar(afterWs, "']'", input.charAt(afterWs)))
              else {
                val filtered: DerivedExpr =
                  DerivedExpr.FilterExpr(current, predicate)
                parseSuffix(input, afterWs + 1, filtered)
              }
          }
        case '-' | '0' | '1' | '2' | '3' | '4' | '5' | '6' | '7' | '8' | '9' =>
          parseIndexLiteral(input, afterBracketStart).flatMap {
            case (index: Int, afterIndex: Int) =>
              val afterWs: Int = consumeWhitespace(input, afterIndex)
              if (afterWs >= input.length)
                Left(ParseError.UnexpectedEnd("']' after index"))
              else if (input.charAt(afterWs) != ']')
                Left(ParseError.UnexpectedChar(afterWs, "']'", input.charAt(afterWs)))
              else {
                val indexed: DerivedExpr = DerivedExpr.IndexExpr(current, index)
                parseSuffix(input, afterWs + 1, indexed)
              }
          }
        case other =>
          Left(ParseError.UnexpectedChar(afterBracketStart, "'*', '?', ']', or index", other))
      }
  }

  private def parsePredicate(
      input: String,
      pos: Int
  ): Either[ParseError, (PredicateExpr, Int)] =
    parseOrPredicate(input, pos)

  private def parseOrPredicate(
      input: String,
      pos: Int
  ): Either[ParseError, (PredicateExpr, Int)] = {
    parseAndPredicate(input, pos).flatMap {
      case (left: PredicateExpr, nextPos: Int) =>
        val afterWs: Int = consumeWhitespace(input, nextPos)
        if (afterWs + 1 < input.length && input.substring(afterWs, afterWs + 2) == "||")
          parseOrPredicate(input, afterWs + 2).map {
            case (right: PredicateExpr, afterRight: Int) =>
              (PredicateExpr.OrPred(left, right), afterRight)
          }
        else Right((left, nextPos))
    }
  }

  private def parseAndPredicate(
      input: String,
      pos: Int
  ): Either[ParseError, (PredicateExpr, Int)] = {
    parseNotPredicate(input, pos).flatMap {
      case (left: PredicateExpr, nextPos: Int) =>
        val afterWs: Int = consumeWhitespace(input, nextPos)
        if (afterWs + 1 < input.length && input.substring(afterWs, afterWs + 2) == "&&")
          parseAndPredicate(input, afterWs + 2).map {
            case (right: PredicateExpr, afterRight: Int) =>
              (PredicateExpr.AndPred(left, right), afterRight)
          }
        else Right((left, nextPos))
    }
  }

  private def parseNotPredicate(
      input: String,
      pos: Int
  ): Either[ParseError, (PredicateExpr, Int)] = {
    val nextPos: Int = consumeWhitespace(input, pos)
    if (nextPos < input.length && input.charAt(nextPos) == '!')
      parseNotPredicate(input, nextPos + 1).map {
        case (inner: PredicateExpr, afterInner: Int) =>
          (PredicateExpr.NotPred(inner), afterInner)
      }
    else parsePredicateAtom(input, nextPos)
  }

  private def parsePredicateAtom(
      input: String,
      pos: Int
  ): Either[ParseError, (PredicateExpr, Int)] = {
    val nextPos: Int = consumeWhitespace(input, pos)
    if (nextPos >= input.length)
      Left(ParseError.UnexpectedEnd("predicate"))
    else if (input.charAt(nextPos) == '(')
      parsePredicate(input, nextPos + 1).flatMap {
        case (pred: PredicateExpr, afterPred: Int) =>
          val afterWs: Int = consumeWhitespace(input, afterPred)
          if (afterWs < input.length && input.charAt(afterWs) == ')')
            Right((pred, afterWs + 1))
          else if (afterWs >= input.length)
            Left(ParseError.UnexpectedEnd("predicate"))
          else
            Left(ParseError.UnexpectedChar(afterWs, "')'", input.charAt(afterWs)))
      }
    else
      parseExprNoPipe(input, nextPos).flatMap {
        case (left: DerivedExpr, nextPos: Int) =>
          parseComparisonTail(input, nextPos, left)
      }
  }

  private def parseComparisonTail(
      input: String,
      pos: Int,
      left: DerivedExpr
  ): Either[ParseError, (PredicateExpr, Int)] = {
    val nextPos: Int = consumeWhitespace(input, pos)
    parseComparisonOp(input, nextPos) match {
      case Some((op: ComparisonOp, afterOp: Int)) =>
        parseExprNoPipe(input, afterOp).map {
          case (right: DerivedExpr, afterRight: Int) =>
            (PredicateExpr.Comparison(left, op, right), afterRight)
        }
      case None =>
        left match {
          case DerivedExpr.Literal(literal: LiteralExpr) =>
            Right((PredicateExpr.LiteralPred(literal), nextPos))
          case _ => Right((PredicateExpr.ExprPred(left), nextPos))
        }
    }
  }

  private def parseComparisonOp(
      input: String,
      pos: Int
  ): Option[(ComparisonOp, Int)] = {
    if (pos + 1 < input.length) {
      val two: String = input.substring(pos, pos + 2)
      two match {
        case "==" => Some((ComparisonOp.Eq, pos + 2))
        case "!=" => Some((ComparisonOp.Neq, pos + 2))
        case "<=" => Some((ComparisonOp.Lte, pos + 2))
        case ">=" => Some((ComparisonOp.Gte, pos + 2))
        case _ =>
          input.charAt(pos) match {
            case '<' => Some((ComparisonOp.Lt, pos + 1))
            case '>' => Some((ComparisonOp.Gt, pos + 1))
            case _ => None
          }
      }
    } else if (pos < input.length) {
      input.charAt(pos) match {
        case '<' => Some((ComparisonOp.Lt, pos + 1))
        case '>' => Some((ComparisonOp.Gt, pos + 1))
        case _ => None
      }
    } else None
  }

  private def parseStringLiteral(
      input: String,
      pos: Int
  ): Either[ParseError, (DerivedExpr, Int)] = {
    val endPos: Int = input.indexOf('\'', pos + 1)
    if (endPos < 0)
      Left(ParseError.UnexpectedEnd("'"))
    else {
      val value: String = input.substring(pos + 1, endPos)
      Right((DerivedExpr.Literal(LiteralExpr.StringLiteral(value)), endPos + 1))
    }
  }

  private def parseBacktickLiteral(
      input: String,
      pos: Int
  ): Either[ParseError, (DerivedExpr, Int)] = {
    val endPos: Int = input.indexOf('`', pos + 1)
    if (endPos < 0)
      Left(ParseError.UnexpectedEnd("`"))
    else {
      val raw: String = input.substring(pos + 1, endPos).trim
      parseBacktickValue(raw).map { literal: LiteralExpr =>
        (DerivedExpr.Literal(literal), endPos + 1)
      }
    }
  }

  private def parseBacktickValue(
      raw: String
  ): Either[ParseError, LiteralExpr] = raw match {
    case "true" => Right(LiteralExpr.BooleanLiteral(true))
    case "false" => Right(LiteralExpr.BooleanLiteral(false))
    case _ =>
      scala.util.Try(scala.math.BigDecimal(raw)).toOption match {
        case Some(value: scala.math.BigDecimal) =>
          Right(LiteralExpr.NumberLiteral(value))
        case None =>
          Left(ParseError.UnexpectedChar(0, "boolean or number literal", raw.headOption.getOrElse(' ')))
      }
  }

  private def parseIndexLiteral(
      input: String,
      pos: Int
  ): Either[ParseError, (Int, Int)] = {
    val startPos: Int = pos
    val (sign: Int, afterSign: Int) =
      if (input.charAt(startPos) == '-') (-1, startPos + 1)
      else (1, startPos)
    val digitEnd: Int = consumeDigits(input, afterSign)
    if (digitEnd == afterSign)
      Left(ParseError.UnexpectedChar(afterSign, "digit", input.charAt(afterSign)))
    else {
      val raw: String = input.substring(afterSign, digitEnd)
      scala.util.Try(raw.toInt).toOption match {
        case Some(value: Int) => Right((sign * value, digitEnd))
        case None =>
          Left(ParseError.UnexpectedChar(afterSign, "integer", input.charAt(afterSign)))
      }
    }
  }

  private def consumeDigits(input: String, pos: Int): Int =
    if (pos >= input.length || !input.charAt(pos).isDigit) pos
    else consumeDigits(input, pos + 1)

  private def parseIdentifier(
      input: String,
      pos: Int
  ): Either[ParseError, (DerivedExpr, Int)] = {
    val startPos: Int = consumeWhitespace(input, pos)
    if (startPos >= input.length)
      Left(ParseError.UnexpectedEnd("identifier"))
    else {
      val startChar: Char = input.charAt(startPos)
      if (!isIdentStart(startChar))
        Left(
          ParseError.UnexpectedChar(
            startPos,
            "letter or underscore",
            startChar
          )
        )
      else {
        val endPos: Int = consumeIdentChars(input, startPos + 1)
        val name: String = input.substring(startPos, endPos)
        Right((DerivedExpr.Identifier(name), endPos))
      }
    }
  }

  private def isIdentStart(c: Char): Boolean =
    c.isLetter || c == '_'

  private def isIdentChar(c: Char): Boolean =
    c.isLetterOrDigit || c == '_'

  private def consumeIdentChars(input: String, pos: Int): Int = {
    if (pos >= input.length || !isIdentChar(input.charAt(pos))) pos
    else consumeIdentChars(input, pos + 1)
  }

  private def consumeWhitespace(input: String, pos: Int): Int =
    if (pos >= input.length || !input.charAt(pos).isWhitespace) pos
    else consumeWhitespace(input, pos + 1)
}
