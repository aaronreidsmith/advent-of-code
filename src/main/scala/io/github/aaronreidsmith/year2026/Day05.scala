package io.github.aaronreidsmith.year2026

import io.github.aaronreidsmith.{Solution, cartesianProduct}

import scala.annotation.tailrec
import scala.io.Source

object Day05 extends Solution {
  type I  = Seq[Button]
  type O1 = Int
  type O2 = Int

  private case class Microwave(screen: Int) {
    def press(button: Button): Microwave = button match {
      case Button.Append(value)                => copy(screen = (screen * 10) + value)
      case Button.Multiply(value)              => copy(screen = screen * value)
      case Button.Divide(value)                => copy(screen = screen / value)
      case Button.Replace(target, replacement) => copy(screen = screen.toString.replace(target, replacement).toInt)
      case Button.Octal                        => copy(screen = screen.toOctalString.toInt)
      case Button.Backspace                    => copy(screen = screen / 10)
    }
  }

  private object Microwave {
    def initial: Microwave = Microwave(0)
  }

  enum Button {
    case Append(value: Int)
    case Multiply(value: Int)
    case Divide(value: Int)
    case Replace(target: Char, replacement: Char)
    case Octal
    case Backspace
  }

  object Button {
    private val append   = """^\[(\d+)]$""".r
    private val multiply = """^\[\*(\d+)]$""".r
    private val divide   = """^\[/(\d+)]$""".r
    private val replace  = """^\[(\d)->(\d)]$""".r

    def apply(str: String): Button = str match {
      case append(value)                => Append(value.toInt)
      case multiply(value)              => Multiply(value.toInt)
      case divide(value)                => Divide(value.toInt)
      case replace(target, replacement) => Replace(target.head, replacement.head)
      case "[oct]"                      => Octal
      case "[bksp]"                     => Backspace
      case _                            => throw IllegalArgumentException(s"Unknown button: $str")
    }
  }

  override def parseInput(file: Source): Seq[Button] = {
    file.mkString.split(' ').toList.map(Button(_))
  }

  override def part1(input: Seq[Button]): Int = {
    cartesianProduct(input, 3)
      .foldLeft(Set.empty[Int])((acc, buttons) => acc + buttons.foldLeft(Microwave.initial)(_.press(_)).screen)
      .sum
  }

  override def part2(input: Seq[Button]): Int = {
    @tailrec
    def helper(pending: List[Microwave], seen: Set[Int]): Set[Int] = pending match {
      case Nil                                        => seen
      case head :: tail if seen.contains(head.screen) => helper(tail, seen)
      case head :: tail =>
        val next = input.map(head.press).filter(_.screen < 10000).toList
        helper(next ::: tail, seen + head.screen)
    }

    helper(List(Microwave.initial), Set.empty).sum
  }
}
