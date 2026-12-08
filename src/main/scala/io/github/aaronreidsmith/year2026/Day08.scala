package io.github.aaronreidsmith.year2026

import io.github.aaronreidsmith.Solution

import scala.annotation.tailrec
import scala.io.Source

object Day08 extends Solution {
  type I  = Parameters
  type O1 = String
  type O2 = String

  case class Parameters(seed: String, start: Int, length: Int) {
    def charAt(index: Long): Char = {
      @tailrec
      def traceBack(position: Long): Char = {
        val offsetPastSeed = position - seed.length
        if (offsetPastSeed < 0) {
          seed(position.toInt)
        } else {
          // Blocks 1 to (b - 1) hold 1 + 2 + ... + (b - 1) = b(b - 1) / 2 chars in total. So `position` is in the
          // largest block `b` where b(b - 1) / 2 <= offsetPastSeed. The quadratic formula gives
          // b = floor((sqrt(8x + 1) + 1) / 2)
          val block         = (isqrt(8 * offsetPastSeed + 1) + 1) / 2
          val blockStart    = block * (block - 1) / 2
          val offsetInBlock = offsetPastSeed - blockStart

          // A block is a reversed copy of indices (b - 1)..(2b - 2). So its 1st char came from 2b - 2, its 2nd from
          // 2b - 3, and so on
          val sourceEnd = 2 * block - 2
          traceBack(sourceEnd - offsetInBlock)
        }
      }

      traceBack(index)
    }

    // The puzzle counts positions from 1, but `charAt` counts from 0
    def passwordStartingAt(position: Long): String = (0 until length).map(i => charAt(position - 1 + i)).mkString
  }

  override def parseInput(file: Source): Parameters = {
    val parameters = """Seed: ([a-z]+)
                       |Password start: (\d+)
                       |Password length: (\d+)""".stripMargin.r
    file.mkString match {
      case parameters(seed, start, length) => Parameters(seed, start.toInt, length.toInt)
      case other                           => throw IllegalArgumentException(s"Unexpected input: $other")
    }
  }

  override def part1(input: Parameters): String = input.passwordStartingAt(input.start)
  override def part2(input: Parameters): String = input.passwordStartingAt(input.start + 100_000_000_000_000L)

  // Integer square root (rounded down)
  private def isqrt(n: Long): Long = BigInt(n).bigInteger.sqrt().longValue()
}
