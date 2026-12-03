package io.github.aaronreidsmith.year2026

import io.github.aaronreidsmith.extensions.toGrid
import io.github.aaronreidsmith.{Grid, Point, Solution}

import scala.io.Source

object Day03 extends Solution {
  type I  = (Grid[Char], List[Point])
  type O1 = Int
  type O2 = Int

  override def parseInput(file: Source): (Grid[Char], List[Point]) = {
    val grid  = file.toGrid
    val trees = grid.collect { case (point, value) if value == '#' => point }.toList.sorted
    (grid, trees)
  }

  override def part1(input: (Grid[Char], List[Point])): Int = solution(input, _.count((a, b) => a.sameRowAs(b)))
  override def part2(input: (Grid[Char], List[Point])): Int = solution(input, _.size)

  private def solution(input: (Grid[Char], List[Point]), countFn: Iterator[(Point, Point)] => Int): Int = {
    val (grid, trees) = input

    def isTree(point: Point): Boolean = grid.get(point).contains('#')

    val squares = for {
      case topLeft :: rest <- trees.tails
      topRight <- rest
      if topLeft.isLeftOf(topRight)
      orthogonal = (topRight - topLeft).clockwise
      if isTree(topLeft + orthogonal) && isTree(topRight + orthogonal)
    } yield (topLeft, topRight)

    countFn(squares)
  }
}
