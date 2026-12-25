package aoc26.day9

import aoc26.day9.Mainboard.tiles
import aoc26.day9.Mainboard.directionToPoint
import aoc26.day9.Mainboard.damagedTile
import aoc26.day9.Mainboard.pointToDirection
import aoc26.day9.Mainboard.tracesToChar
import scala.util.Using
import scala.io.Source
import aoc26.day9.Mainboard.unprintableTiles
import aoc26.day9.Mainboard.obstructionTile
import scala.annotation.tailrec

@main def part1(): Unit =
  val mainboard = parseFile("aoc26/day9/input.txt")
  val result = Iterator
    .iterate((mainboard, true))(_._1.refine)
    .find(!_._2)
  result match
    case Some((finalMainboard, _)) =>
      val cost = finalMainboard.totalCost
      println("This is the final board")
      println(finalMainboard.printable)
      println(s"The solution of part 1 is $cost")
    case None =>
      println("No mainboard could be found")

@main def part2(): Unit =
  val mainboard = parseFile("aoc26/day9/input.txt")
  val result = Iterator
    .iterate((mainboard, true))(_._1.refineSingleLoop)
    .find(!_._2)
  result match
    case Some((finalMainboard, _)) if finalMainboard.isRepaired =>
      val cost = finalMainboard.totalCost
      println("This is the final board")
      println(finalMainboard.printable)
      println(s"The solution of part 2 is $cost")
    case Some((finalMainboard, _)) =>
      println("Some damaged traces could not be deduced")
      println(finalMainboard.printable)
    case None =>
      println("No mainboard could be found")

case class Mainboard(board: Vector[Char], rows: Int, cols: Int):
  def apply(row: Int, col: Int): Char = board(row * cols + col)
  def apply(point: Point): Char = this(point.y, point.x)

  def refine: (Mainboard, Boolean) = refineAvoiding(Map.empty)

  def refineSingleLoop: (Mainboard, Boolean) = refineAvoiding(
    earlyLoopConnections
  )

  def isRepaired: Boolean = !board.contains(damagedTile)

  /** Same as part 1, except that a '.' tile can't connect to the '.' tiles
    * listed for it in `forbidden`.
    */
  private def refineAvoiding(
      forbidden: Map[Point, Set[Point]]
  ): (Mainboard, Boolean) =
    val (newBoard, changed) = indices
      .filter(this(_) == damagedTile)
      .foldLeft((board, false)): (acc, point) =>
        val (currentBoard, changed) = acc
        board.findCharacter(point, forbidden.getOrElse(point, Set.empty)) match
          case '.'     => (currentBoard, changed || false)
          case newChar => (currentBoard.updated(point.toIndex, newChar), true)
    (copy(board = newBoard), changed)

  /** The known traces form partial paths, and each path ends in two '.' tiles.
    * Connecting those two '.' tiles would close a loop that leaves the other
    * tiles out, so each one is forbidden as a connection for the other. The
    * exception is a path that already covers every other tile: joining its ends
    * completes the real loop.
    */
  private def earlyLoopConnections: Map[Point, Set[Point]] =
    val traceCount = board.count(_ != obstructionTile)
    val (_, forbidden) = indices
      .filter(point => tiles.contains(this(point)))
      .foldLeft((Set.empty[Point], Map.empty[Point, Set[Point]])):
        case ((visited, forbidden), start) if visited(start) =>
          (visited, forbidden)
        case ((visited, forbidden), start) =>
          val Seq(firstDirection, secondDirection) = tiles(this(start)).to.toSeq
          val (firstEnd, firstPath) =
            followPath(start, start, firstDirection, Set.empty)
          val (secondEnd, secondPath) =
            followPath(start, start, secondDirection, Set.empty)
          val path = firstPath ++ secondPath + start
          val newForbidden = (firstEnd, secondEnd) match
            case (Some(a), Some(b)) if a != b && path.size + 2 < traceCount =>
              forbidden.addLink(a, b).addLink(b, a)
            case _ => forbidden
          (visited ++ path, newForbidden)
    forbidden

  /** Walks along known traces from `from` in `direction` until it steps onto a
    * '.' tile. Returns that '.' tile (None if the path closes on itself) and
    * the traces walked over.
    */
  @tailrec
  private def followPath(
      start: Point,
      from: Point,
      direction: Direction,
      walked: Set[Point]
  ): (Option[Point], Set[Point]) =
    val next = from + directionToPoint(direction)
    if !next.inBounds || next == start then (None, walked)
    else if this(next) == damagedTile then (Some(next), walked)
    else
      tiles.get(this(next)) match
        case Some((_, to)) =>
          val nextDirection = to.find(d => next + directionToPoint(d) != from)
          nextDirection match
            case Some(d) => followPath(start, next, d, walked + next)
            case None    => (None, walked + next)
        case None => (None, walked)

  extension (forbidden: Map[Point, Set[Point]])
    private def addLink(from: Point, to: Point): Map[Point, Set[Point]] =
      forbidden.updated(from, forbidden.getOrElse(from, Set.empty) + to)

  def totalCost: Long =
    board
      .zip(indices)
      .filterNot(tileWithIndex => unprintableTiles.contains(tileWithIndex._1))
      .map: tileWithIndex =>
        val (tile, index) = tileWithIndex
        val tileCost = tiles(tile).cost
        val positionCost = 1 + index.y + 1000L * index.x
        tileCost * positionCost
      .sum

  def printable: String =
    board
      .grouped(cols)
      .foldLeft(""): (accBoard, chars) =>
        accBoard + chars.mkString + "\n"

  private def indices: Seq[Point] =
    for
      y <- 0 until rows
      x <- 0 until cols
    yield Point(x, y)

  extension (board: Vector[Char])
    private def findCharacter(point: Point, forbidden: Set[Point]): Char =
      findConnections(point, forbidden).fold(damagedTile): neighbours =>
        val directions =
          neighbours.map(neighbour => pointToDirection(neighbour - point)).toSet
        tracesToChar(directions)

    private def findConnections(
        point: Point,
        forbidden: Set[Point]
    ): Option[Seq[Point]] =
      val blanks =
        point.availableCardinalNeighbours
          .filter(this(_) == damagedTile)
          .filterNot(forbidden)
      val connections = existingConnections(point)
      Option(if connections.size == 2 then connections
      else connections ++ blanks)
        .filter(_.size == 2)

    private def existingConnections(point: Point): Seq[Point] =
      point.availableCardinalNeighbours.filter: neighbour =>
        tiles.get(this(neighbour)) match
          case Some((_, to)) =>
            to.exists: direction =>
              val directionPoint = directionToPoint(direction)
              neighbour + directionPoint == point
          case None => false

  extension (point: Point)
    def availableCardinalNeighbours: Seq[Point] =
      point.cardinalNeighbours.filter(_.inBounds)

    def inBounds: Boolean =
      point.y >= 0 && point.y < rows && point.x >= 0 && point.x < cols

    def toIndex: Int = point.y * cols + point.x

object Mainboard:
  private type Tile = Char
  private type CostAndDirection =
    (cost: Long, to: Set[Direction])

  private val damagedTile: Tile = '.'
  private val obstructionTile: Tile = '#'
  private val unprintableTiles: Set[Tile] = Set(damagedTile, obstructionTile)
  private val tiles: Map[Tile, CostAndDirection] = Map(
    '|' -> (2L -> Set(Direction.North, Direction.South)),
    '-' -> (3L -> Set(Direction.West, Direction.East)),
    'F' -> (5L -> Set(Direction.South, Direction.East)),
    '7' -> (7L -> Set(Direction.West, Direction.South)),
    'L' -> (11L -> Set(Direction.North, Direction.East)),
    'J' -> (13L -> Set(Direction.North, Direction.West))
  )
  private val tracesToChar: Map[Set[Direction], Tile] =
    tiles.map((k, v) => v.to -> k)

  private val directionToPoint: Map[Direction, Point] = Map(
    Direction.North -> (0, -1).toPoint,
    Direction.West -> (-1, 0).toPoint,
    Direction.South -> (0, 1).toPoint,
    Direction.East -> (1, 0).toPoint
  )
  private val pointToDirection: Map[Point, Direction] =
    directionToPoint.map((k, v) => v -> k)

enum Direction:
  case North, East, South, West

case class Point(x: Int, y: Int):
  def +(other: Point): Point = Point(x + other.x, y + other.y)
  def *(scalar: Int): Point = Point(x * scalar, y * scalar)
  def -(other: Point): Point = this + (-1 * other)

  def cardinalNeighbours: Seq[Point] =
    Seq((0, -1).toPoint, (1, 0).toPoint, (0, 1).toPoint, (-1, 0).toPoint)
      .map(_ + this)

extension (t: (Int, Int)) def toPoint: Point = Point(t._1, t._2)
extension (i: Int) def *(point: Point): Point = point * i

def parseFile(file: String): Mainboard =
  Using.resource(Source.fromResource(file)): source =>
    val lines = source.getLines().toVector
    val (rows, cols) = (lines.size, lines.head.size)
    val board = lines.flatMap(_.toVector)
    Mainboard(board, rows, cols)
