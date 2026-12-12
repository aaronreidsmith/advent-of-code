package io.github.aaronreidsmith.year2026

import io.github.aaronreidsmith.Solution

import scala.io.Source

object Day11 extends Solution {
  type I  = Seq[Instruction]
  type O1 = Long
  type O2 = Long

  case class Instruction(operation: Long => Long, condition: Long => Boolean)

  override def parseInput(file: Source): Seq[Instruction] = {
    val instruction = """^acc = (?:acc \+ (-?\d+)|(-?\d+) - acc)(?: if acc ([<>]) (-?\d+))?$""".r

    file
      .getLines()
      .collect {
        case instruction(inc, dec, cmp, guard) =>
          val operation: Long => Long = Option(inc) match {
            case Some(n) => _ + n.toLong
            case None    => dec.toLong - _
          }
          val condition: Long => Boolean = cmp match {
            case ">" => _ > guard.toLong
            case "<" => _ < guard.toLong
            case _   => _ => true
          }
          Instruction(operation, condition)
      }
      .toSeq
  }

  override def part1(input: Seq[Instruction]): Long = {
    input.foldLeft(2026L) {
      case (acc, Instruction(operation, condition)) if condition(acc) => operation(acc)
      case (acc, _)                                                   => acc
    }
  }
}
