package aoc26.day10

import aoc26.day10.Region.*
import scala.annotation.tailrec
import scala.util.Using
import scala.io.Source
import scala.collection.immutable.SortedMap

@main def part1(): Unit =
  val regions = parseFile("aoc26/day10/input.txt")
  val result = regions
    .map: region =>
      region.robots.toSeq.map(region.robotDistance(_).toLong).sum
    .fold(1L)(_ * _)
  println(s"The result of part 1 is $result")

@main def part2(): Unit =
  val regions = parseFile("aoc26/day10/input.txt")
  val result = regions
    .map(_.fewestBroadcastInstructions.map(_.toLong))
    .foldLeft(Option(1L)): (product, instructions) =>
      for
        p <- product
        i <- instructions
      yield p * i
  result match
    case Some(value) => println(s"The result of part 2 is $value")
    case None => println("Some region can't get all its robots into shelters")

case class Region(board: Vector[Char], rows: Int, cols: Int):

  type State = Vector[Point]

  def apply(row: Int, col: Int): Char = board(row * cols + col)
  def apply(p: Point): Char = this(p.y, p.x)

  lazy val robots: Set[Point] =
    board.zipWithIndex.filter(_._1 == robotTile).map(_._2.toPoint).toSet

  lazy val shelters: Set[Point] =
    board.zipWithIndex.filter(_._1 == shelterTile).map(_._2.toPoint).toSet

  lazy val distancesFromShelter: Map[Point, Int] =
    @tailrec
    def loop(
        frontier: Set[Point],
        depth: Int,
        distances: Map[Point, Int]
    ): Map[Point, Int] =
      if frontier.isEmpty || robots.forall(distances.contains) then distances
      else
        val next = frontier
          .flatMap(_.availableCardinalNeighbours)
          .filter(this(_) != crystalTile) -- distances.keySet
        loop(next, depth + 1, distances ++ next.map(_ -> depth))

    loop(shelters, 1, shelters.map(_ -> 0).toMap)

  /** A* over the positions of all robots. The queue is keyed by
    * `steps so far + lower bound`, and the first goal taken from it is the
    * minimum.
    */
  lazy val fewestBroadcastInstructions: Option[Int] =
    val start: State = robots.toVector
    val pairs =
      for
        i <- start.indices
        j <- start.indices if i < j
      yield (i, j, pairDistances(start(i), start(j)))

    // The hardest pair of robots: the group needs at least that many instructions.
    // None if some pair can no longer reach its shelters from this state.
    def lowerBound(state: State): Option[Int] =
      pairs.foldLeft(Option(0)):
        case (bound, (i, j, distances)) =>
          for
            soFar <- bound
            pair <- distances.get((state(i), state(j)))
          yield soFar max pair

    @tailrec
    def search(
        queue: SortedMap[Int, List[(Int, State)]],
        best: Map[State, Int]
    ): Option[Int] =
      queue.headOption match
        case None                  => None
        case Some((priority, Nil)) => search(queue - priority, best)
        case Some((priority, (steps, state) :: rest)) =>
          val remaining =
            if rest.isEmpty then queue - priority
            else queue.updated(priority, rest)
          if steps > best(state) then
            search(remaining, best) // reached more cheaply later
          else if state.forall(this(_) == shelterTile) then Some(steps)
          else
            val nextStates = Direction.values.toSeq
              .map(direction => state.map(_ |+| direction.vector))
              .distinct
              .filter(next => steps + 1 < best.getOrElse(next, Int.MaxValue))
              .flatMap(next => lowerBound(next).map(next -> _))
            val newQueue = nextStates.foldLeft(remaining):
              case (queue, (next, bound)) =>
                val nextPriority = steps + 1 + bound
                queue.updated(
                  nextPriority,
                  (steps + 1, next) :: queue.getOrElse(nextPriority, Nil)
                )
            val newBest =
              best ++ nextStates.map((next, _) => next -> (steps + 1))
            search(newQueue, newBest)

    lowerBound(start).flatMap: bound =>
      search(SortedMap(bound -> List((0, start))), Map(start -> 0))

  /** For two robots starting at `first` and `second`: for every pair of
    * positions they can be in, the fewest broadcast instructions that put both
    * on a shelter. It runs backwards, from the pairs where both are already on
    * a shelter.
    */
  private def pairDistances(
      first: Point,
      second: Point
  ): Map[(Point, Point), Int] =
    val goals =
      for
        a <- area(first) if this(a) == shelterTile
        b <- area(second) if this(b) == shelterTile
      yield (a, b)

    @tailrec
    def loop(
        frontier: Set[(Point, Point)],
        depth: Int,
        distances: Map[(Point, Point), Int]
    ): Map[(Point, Point), Int] =
      if frontier.isEmpty then distances
      else
        val previous = frontier.flatMap: (a, b) =>
          Direction.values.toSeq.flatMap: direction =>
            for
              beforeA <- cameFrom(a, direction)
              beforeB <- cameFrom(b, direction)
            yield (beforeA, beforeB)
        val unseen = previous -- distances.keySet
        loop(unseen, depth + 1, distances ++ unseen.map(_ -> (depth + 1)))

    loop(goals, 0, goals.map(_ -> 0).toMap)

  /** The tiles a robot could have been on, to end up on `point` after moving in
    * `direction`.
    */
  private def cameFrom(point: Point, direction: Direction): Set[Point] =
    val back = Point(point.x - direction.vector.x, point.y - direction.vector.y)
    val steppedIn =
      if back.inBounds && this(back) != crystalTile then Set(back)
      else Set.empty
    val wasBlocked =
      if (point |+| direction.vector) == point then Set(point) else Set.empty
    steppedIn ++ wasBlocked

  /** Every tile a robot starting at `start` can reach. */
  private def area(start: Point): Set[Point] =
    @tailrec
    def loop(frontier: Set[Point], seen: Set[Point]): Set[Point] =
      if frontier.isEmpty then seen
      else
        val next = frontier
          .flatMap(_.availableCardinalNeighbours)
          .filter(this(_) != crystalTile) -- seen
        loop(next, seen ++ next)

    loop(Set(start), Set(start))

  def robotDistance(robot: Point): Int =
    distancesFromShelter(robot)

  extension (point: Point)
    def availableCardinalNeighbours: Set[Point] =
      point.cardinalNeighbours.filter(_.inBounds)

    def inBounds: Boolean =
      point.x >= 0 && point.x < cols && point.y >= 0 && point.y < rows

    def toIndex: Int = point.y * cols + point.x

    def |+|(other: Point): Point =
      val newPoint = Point(point.x + other.x, point.y + other.y)
      if newPoint.inBounds && this(newPoint) != crystalTile then newPoint
      else point

  extension (int: Int) def toPoint: Point = Point(int % cols, int / cols)

object Region:
  type Tile = Char

  private val crystalTile: Tile = '#'
  private val robotTile: Tile = '@'
  private val shelterTile: Tile = 'S'

case class Point(x: Int, y: Int):
  def +(other: Point): Point = Point(x + other.x, y + other.y)

  def cardinalNeighbours: Set[Point] =
    Direction.values.map(_.vector + this).toSet

enum Direction(val vector: Point):
  case North extends Direction(Point(0, -1))
  case East extends Direction(Point(1, 0))
  case South extends Direction(Point(0, 1))
  case West extends Direction(Point(-1, 0))

def parseFile(file: String): Seq[Region] =
  Using.resource(Source.fromResource(file)): source =>
    val content = source.getLines().mkString("\n")
    content
      .split("\n\n")
      .toSeq
      .map: block =>
        val lines = block.linesIterator.filter(_.nonEmpty).toVector
        Region(lines.flatMap(_.toVector), lines.size, lines.head.size)
