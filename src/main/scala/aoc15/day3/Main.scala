package aoc15.day3

import scala.util.Using
import scala.io.Source

@main def part1(): Unit =
  val instructionsList = parseFile("aoc15/day3/input.txt")
  val result = instructionsList
    .map: instructions =>
      val travel = Travel(instructions)
      travel.travel().size
    .zipWithIndex
  result.foreach: item =>
    val (result, index) = item
    println(s"Part 1 line ${index + 1}. Result: $result")

@main def part2(): Unit =
  val instructionsList = parseFile("aoc15/day3/input.txt")
  val result = instructionsList
    .map: instructions =>
      val travel = Travel(instructions)
      travel.travel(1).size
    .zipWithIndex
  result.foreach: item =>
    val (result, index) = item
    println(s"Part 1 line ${index + 1}. Result: $result")

case class Travel(instructions: Instructions):
  import Travel.*

  def travel(numberOfRobots: Int = 0): Set[Point] =
    val groups = instructions.grouped(numberOfRobots + 1)
    groups
      .foldLeft(State.initial(numberOfRobots + 1)): (state, instructionGroup) =>
        val nextPoints = state.currentPositions
          .zip(instructionGroup)
          .map(item => item._1 + item._2.vector)
        State(nextPoints, state.seen ++ nextPoints)
      .seen

object Travel:
  case class State(currentPositions: Seq[Point], seen: Set[Point])

  object State:
    def initial(deliverers: Int): State =
      State(Seq.fill(deliverers)(Point(0, 0)), Set(Point(0, 0)))

case class Point(x: Int, y: Int):
  def +(other: Point): Point = Point(x + other.x, y + other.y)

enum Direction(val identifier: Char, val vector: Point):
  case North extends Direction('^', Point(0, -1))
  case East extends Direction('>', Point(1, 0))
  case South extends Direction('v', Point(0, 1))
  case West extends Direction('<', Point(-1, 0))

type Instructions = Vector[Direction]

def parseFile(file: String): Seq[Instructions] =
  Using.resource(Source.fromResource(file)): source =>
    source.getLines().map(parseLine).toSeq

def parseLine(line: String): Instructions =
  line.iterator
    .map: c =>
      Direction.values
        .collectFirst:
          case direction if direction.identifier == c => direction
        .get
    .toVector
