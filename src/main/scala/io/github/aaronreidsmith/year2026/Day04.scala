package io.github.aaronreidsmith.year2026

import io.github.aaronreidsmith.Solution

import scala.io.Source

object Day04 extends Solution {
  type I  = Seq[String]
  type O1 = Int
  type O2 = Int

  override def parseInput(file: Source): Seq[String] = file.getLines().toSeq
  override def part1(input: Seq[String]): Int        = input.foldLeft(0)(_ + instructions(_))
  override def part2(input: Seq[String]): Int        = instructions(input.mkString)

  private def instructions(barcode: String): Int = {
    barcode.indices.drop(1).find(size => repeat(barcode, size)).getOrElse(barcode.length)
  }

  private def repeat(barcode: String, size: Int): Boolean = {
    (0 until size).forall { i =>
      val colors = barcode.drop(i).iterator.sliding(1, step = size).collect { case Seq(char) if char != '?' => char }
      colors.nextOption().fold(true)(head => colors.forall(_ == head))
    }
  }
}
