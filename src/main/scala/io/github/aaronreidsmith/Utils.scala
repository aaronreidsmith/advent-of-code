package io.github.aaronreidsmith

import scala.io.Source
import scala.util.Using

type Grid[T] = Map[Point, T]

def usingFile[T](resourceName: String)(body: Source => T): T = Using.resource(Source.fromResource(resourceName))(body)

// Gives permutations of `xs` with replacement
def cartesianProduct[T](xs: Seq[T], k: Int): Iterator[Seq[T]] = {
  if (k == 0) {
    Iterator(Seq.empty)
  } else {
    cartesianProduct(xs, k - 1).flatMap(p => xs.iterator.map(p :+ _))
  }
}
