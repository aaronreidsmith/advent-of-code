package io.github.aaronreidsmith.year2026

import io.github.aaronreidsmith.Solution

import scala.annotation.tailrec
import scala.io.Source

object Day02 extends Solution {
  type I  = List[Waypoint]
  type O1 = Int
  type O2 = Int

  enum Waypoint {
    // Make R last so when sorted it is farthest away from starting point
    case O, Y, G, B, V, R
  }

  private object Waypoint {
    def apply(char: Char): Waypoint = char match {
      case 'r' => R
      case 'o' => O
      case 'y' => Y
      case 'g' => G
      case 'b' => B
      case 'v' => V
      case _   => throw IllegalAccessException(s"Unexpected waypoint: $char")
    }

    def iterator(): Iterator[Waypoint] = Iterator.continually(Waypoint.values).flatten
  }

  override def parseInput(file: Source): List[Waypoint] = file.mkString.toList.map(Waypoint(_))
  override def part1(input: List[Waypoint]): Int        = solution(input)
  override def part2(input: List[Waypoint]): Int        = solution(input.sortBy(waypoint => -waypoint.ordinal))

  private def solution(input: List[Waypoint]): Int = {
    val waypoints = Waypoint.iterator()

    @tailrec
    def helper(program: List[Waypoint], steps: Int = 0): Int = {
      program match {
        case Nil                                      => steps
        case head :: tail if head == waypoints.next() => helper(tail, steps + 1)
        case _                                        => helper(program, steps + 1)
      }
    }

    helper(input)
  }
}
