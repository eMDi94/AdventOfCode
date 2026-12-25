package aoc26.day6

import scala.util.Using
import scala.io.Source
import scala.util.Try
import scala.util.Success
import scala.util.Failure
import scala.annotation.tailrec

@main def part1(): Unit =
  parseFile("aoc26/day6/input.txt") match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(system) =>
      val center = system.center
      println(s"The result of part 1 is $center")

@main def part2(): Unit =
  parseFile("aoc26/day6/input.txt").flatMap(
    _.placement((47, 30), (29, 59), (56, 35))
  ) match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(positionOf) =>
      val (x, y) = positionOf(2026)
      println(s"The result of part 2 is $x,$y")

class LightningSystem(connections: Map[Node, Set[Node]]):
  lazy val nodes: Set[Node] = connections.keySet
  lazy val edges: Set[Node] = nodes.filter(connections(_).size <= 3)
  lazy val corners: Set[Node] = nodes.filter(connections(_).size == 2)
  lazy val size: Int = math.sqrt(nodes.size).round.toInt

  lazy val center: Node =
    @tailrec
    def peel(frontier: Set[Node], seen: Set[Node]): Node =
      val next = frontier.flatMap(connections) -- seen
      if (next.isEmpty) then frontier.head
      else peel(next, seen ++ next)

    peel(edges, edges)

  private def distancesFrom(start: Node): Map[Node, Int] =
    @tailrec
    def loop(
        frontier: Set[Node],
        depth: Int,
        distances: Map[Node, Int]
    ): Map[Node, Int] =
      if frontier.isEmpty then distances
      else
        val next = frontier.flatMap(connections) -- distances.keySet
        loop(next, depth + 1, distances ++ next.map(_ -> (depth + 1)))

    loop(Set(start), 0, Map(start -> 0))

  /** (row, col) of every light, in one of the 8 possible orientations. */
  lazy val gridPositions: Map[Node, Point] =
    val a = corners.head // placed at (0, 0)
    val fromA = distancesFrom(a)
    val b =
      (corners - a).minBy(fromA) // same side as A: placed at (0, size - 1)
    val fromB = distancesFrom(b)
    val last = size - 1

    // fromA = row + col, fromB = row + (last - col)
    nodes
      .map: node =>
        val (dA, dB) = (fromA(node), fromB(node))
        node -> ((dA + dB - last) / 2, (dA - dB + last) / 2)
      .toMap

  /** Maps every light to its plane coordinates, given where lights 1, 2 and 3
    * go.
    */
  def placement(at1: Point, at2: Point, at3: Point): Try[Node => Point] =
    val (r1, c1) = gridPositions(1)
    val (r2, c2) = gridPositions(2)
    val (r3, c3) = gridPositions(3)
    val (dr2, dc2) = (r2 - r1, c2 - c1)
    val (dr3, dc3) = (r3 - r1, c3 - c1)
    val det = dr2 * dc3 - dc2 * dr3

    // For one axis, solve with Cramer's rule:
    //   e2 = dr2 * u + dc2 * v
    //   e3 = dr3 * u + dc3 * v
    // u is how far that axis moves per row, v per column.
    def solveAxis(e2: Int, e3: Int): Try[(Int, Int)] =
      val uNum = e2 * dc3 - dc2 * e3
      val vNum = dr2 * e3 - e2 * dr3
      if det == 0 then Failure(Throwable("Lights 1, 2 and 3 are in a line"))
      else if uNum % det != 0 || vNum % det != 0 then
        Failure(Throwable("The anchor coordinates don't fit a grid"))
      else Success((uNum / det, vNum / det))

    for
      (ux, vx) <- solveAxis(at2._1 - at1._1, at3._1 - at1._1)
      (uy, vy) <- solveAxis(at2._2 - at1._2, at3._2 - at1._2)
    yield node =>
      val (r, c) = gridPositions(node)
      val (dr, dc) = (r - r1, c - c1)
      (at1._1 + dr * ux + dc * vx, at1._2 + dr * uy + dc * vy)

type Node = Int
type Point = (Int, Int)

def parseFile(file: String): Try[LightningSystem] =
  Using.resource(Source.fromResource(file)): source =>
    val lineIterator = source.getLines()

    def loop(
        currentConnections: Map[Node, Set[Node]]
    ): Try[Map[Node, Set[Node]]] =
      if (!lineIterator.hasNext) then Success(currentConnections)
      else
        val line = lineIterator.next()
        parseLine(line).flatMap: value =>
          val (node, connections) = value
          val newConnections = (Set((node, connections)) ++ connections.zip(
            Seq.fill(connections.size)(Set(node))
          )).foldLeft(currentConnections): (acc, item) =>
            val (node, connections) = item
            val current =
              acc.getOrElse(node, Set.empty) ++ connections
            acc + (node -> current)
          loop(newConnections)

    loop(Map.empty).map(LightningSystem(_))

def parseLine(line: String): Try[(Node, Set[Node])] =
  line match
    case s"$num-$list" =>
      for
        numInt <- Try(num.toInt)
        values = list.split(",")
        convertedValues <- values.toSet.map(num => Try(num.toInt)).sequence
      yield (numInt, convertedValues)
    case _ => Failure(new Throwable(s"Cannot parse $line"))

extension [T](seq: Set[Try[T]])
  def sequence: Try[Set[T]] =
    seq.foldRight(Try(Set.empty)): (item, acc) =>
      for
        a <- item
        as <- acc
      yield Set(a) ++ as
