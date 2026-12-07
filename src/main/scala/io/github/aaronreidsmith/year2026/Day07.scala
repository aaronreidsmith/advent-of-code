package io.github.aaronreidsmith.year2026

import io.github.aaronreidsmith.{Point, Solution}
import org.apache.commons.math3.fraction.BigFraction

import scala.io.Source

object Day07 extends Solution {
  type I  = Vector[Equation]
  type O1 = String
  type O2 = String

  // Like Point, but with exact fractions instead of Ints
  case class ExactPoint(x: BigFraction, y: BigFraction) {
    infix def -(other: ExactPoint): ExactPoint = ExactPoint(x.subtract(other.x), y.subtract(other.y))
    infix def *(n: BigFraction): ExactPoint    = ExactPoint(x.multiply(n), y.multiply(n))
    infix def /(n: BigFraction): ExactPoint    = ExactPoint(x.divide(n), y.divide(n))

    def toPoint: Point = Point(x.getNumerator.intValueExact, y.getNumerator.intValueExact)
  }

  private object ExactPoint {
    val zero: ExactPoint = ExactPoint(BigFraction.ZERO, BigFraction.ZERO)
  }

  // sum(coefficient * landmark) = constant
  case class Equation(coefficients: Map[String, BigFraction], constant: ExactPoint) {
    def normalizedOn(landmark: String): Equation = {
      val c = coefficients(landmark)
      Equation(coefficients.map((name, coefficient) => name -> coefficient.divide(c)), constant / c)
    }

    def eliminate(landmark: String, pivotRow: Equation): Equation = coefficients.get(landmark) match {
      case None => this
      case Some(factor) =>
        val newCoefficients = pivotRow.coefficients.foldLeft(coefficients) {
          case (acc, (name, c)) =>
            val updated = acc.getOrElse(name, BigFraction.ZERO).subtract(c.multiply(factor))
            if (updated == BigFraction.ZERO) acc - name else acc.updated(name, updated)
        }
        Equation(newCoefficients, constant - pivotRow.constant * factor)
    }
  }

  // A is at x,y          =>          A = x,y
  // A is dx,dy from B    =>      A - B = dx,dy
  // A is between B and C => 2A - B - C = 0
  override def parseInput(file: Source): Vector[Equation] = {
    val known   = """^([A-Z]+) is at (-?\d+),(-?\d+)$""".r
    val derived = """^([A-Z]+) is ([+-]\d+),([+-]\d+) from ([A-Z]+)$""".r
    val between = """^([A-Z]+) is between ([A-Z]+) and ([A-Z]+)$""".r

    def exactPoint(x: String, y: String): ExactPoint = ExactPoint(BigFraction(x.toInt), BigFraction(y.toInt))

    file
      .getLines()
      .map {
        case known(a, x, y) =>
          Equation(Map(a -> BigFraction.ONE), exactPoint(x, y))
        case derived(a, dx, dy, b) =>
          Equation(Map(a -> BigFraction.ONE, b -> BigFraction.MINUS_ONE), exactPoint(dx, dy))
        case between(a, b, c) =>
          Equation(Map(a -> BigFraction.TWO, b -> BigFraction.MINUS_ONE, c -> BigFraction.MINUS_ONE), ExactPoint.zero)
        case other => throw IllegalArgumentException(s"Unknown row pattern: $other")
      }
      .toVector
  }

  override def part1(input: Vector[Equation]): String = solution(input, "SHOVEL")
  override def part2(input: Vector[Equation]): String = solution(input, "X")

  private def solution(equations: Vector[Equation], target: String): String = {
    val Point(x, y) = solve(equations)(target).toPoint
    s"$x,$y"
  }

  // https://en.wikipedia.org/wiki/Gaussian_elimination
  private def solve(equations: Vector[Equation]): Map[String, ExactPoint] = {
    equations.indices
      .foldLeft(equations) { (eqs, i) =>
        eqs(i).coefficients.keys.headOption match {
          case None =>
            eqs
          case Some(pivot) =>
            val pivotRow = eqs(i).normalizedOn(pivot)
            eqs.zipWithIndex.map((eq, j) => if (j == i) pivotRow else eq.eliminate(pivot, pivotRow))
        }
      }
      .collect {
        case Equation(coefficients, constant) if coefficients.size == 1 => coefficients.keys.head -> constant
      }
      .toMap
  }
}
