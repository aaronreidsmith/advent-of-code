package io.github.aaronreidsmith.year2026

import io.github.aaronreidsmith.Solution
import io.github.aaronreidsmith.extensions.occurrences

import scala.io.Source

object Day01 extends Solution {
  type I  = Seq[Int]
  type O1 = Int
  type O2 = Int

  override def parseInput(file: Source): Seq[Int] = file.getLines().map(_.toInt).toSeq
  override def part1(input: Seq[Int]): Int        = solution(input, mostCommon = true)
  override def part2(input: Seq[Int]): Int        = solution(input, mostCommon = false)

  private def solution(input: Seq[Int], mostCommon: Boolean): Int = {
    input.occurrences.toSeq.sortBy((_, count) => if (mostCommon) -count else count).take(3).map((id, _) => id).product
  }
}
