package io.github.aaronreidsmith.year2026

import io.github.aaronreidsmith.{Point, Solution}
import org.jgrapht.alg.shortestpath.BFSShortestPath
import org.jgrapht.graph.{DefaultEdge, DefaultUndirectedGraph}

import scala.io.Source
import scala.jdk.CollectionConverters.*

object Day06 extends Solution {
  type I  = Map[Int, Point]
  type O1 = Int
  type O2 = String

  override def parseInput(file: Source): Map[Int, Point] = {
    val graph = DefaultUndirectedGraph[Int, DefaultEdge](classOf[DefaultEdge])

    file.getLines().foreach { line =>
      val Array(id, connections, _*) = line.split('-').runtimeChecked
      val others                     = connections.split(',').map(_.toInt)

      graph.addVertex(id.toInt)
      others.foreach { other =>
        graph.addVertex(other)
        graph.addEdge(id.toInt, other)
      }
    }

    val bfs            = BFSShortestPath(graph)
    val vertices       = graph.vertexSet().asScala
    val corners        = vertices.filter(graph.degreeOf(_) == 2).toSeq
    val origin         = corners.head                               // placed at (0, 0)
    val fromOrigin     = bfs.getPaths(origin)
    val adjacentCorner = corners.tail.minBy(fromOrigin.getWeight)   // nearest corner is along a side, not opposite
    val fromAdjacent   = bfs.getPaths(adjacentCorner)
    val side           = fromOrigin.getWeight(adjacentCorner).toInt // so adjacentCorner is at (side, 0)

    vertices.map { vertex =>
      val originDistance   = fromOrigin.getWeight(vertex).toInt   // x + y
      val adjacentDistance = fromAdjacent.getWeight(vertex).toInt // (side - x) + y
      val x                = (originDistance - adjacentDistance + side) / 2
      val y                = (originDistance + adjacentDistance - side) / 2
      vertex -> Point(x, y)
    }.toMap
  }

  override def part1(input: Map[Int, Point]): Int = {
    val Point(maxX, maxY) = input.values.max
    val center            = Point(maxX / 2, maxY / 2)
    input.collectFirst { case (value, point) if point == center => value }.get
  }

  override def part2(input: Map[Int, Point]): String = {
    val (givens, target) = if (isTest) {
      (Seq(Point(11, 20), Point(10, 22), Point(12, 20)), 7)
    } else {
      (Seq(Point(47, 30), Point(29, 59), Point(56, 35)), 2026)
    }

    val rotations  = Iterator.iterate[Point => Point](identity)(_.andThen(_.clockwise)).take(4).toSeq
    val symmetries = rotations ++ rotations.map(_.andThen(p => Point(p.y, p.x))) // Mirrors the grid
    val place = symmetries.iterator
      .map { symmetry =>
        val offset = givens.head - symmetry(input(1))
        (id: Int) => symmetry(input(id)) + offset
      }
      .find(candidate => Seq(1, 2, 3).map(candidate) == givens)
      .get

    val Point(x, y) = place(target)
    s"$x,$y"
  }
}
