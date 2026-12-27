package aoc15.day6

import scala.util.Using
import scala.io.Source

@main def part1(): Unit =
  val instructions = parseFile("aoc15/day6/input.txt")
  val transition: Transition[Set[Point]] = (currentlyOn, instruction) =>
    val (toTurnOff, toTurnOn) = instruction.action match
      case Action.TurnOn  => (Set.empty, instruction.rect.points)
      case Action.TurnOff => (instruction.rect.points, Set.empty)
      case Action.Toggle  => instruction.rect.points.partition(currentlyOn)

    currentlyOn -- toTurnOff ++ toTurnOn
  val grid = Grid(Set.empty[Point])

  val result = grid(instructions)(transition)
  println(s"The result for part 1 is $result")

@main def part2(): Unit =
  val instructions = parseFile("aoc15/day6/input.txt")
  val grid = Grid(Map.empty[Point, Int])
  val transition: Transition[Map[Point, Int]] = (currentLights, instruction) =>
    val brightnessFunction: Set[Point] => Map[Point, Int] =
      instruction.action match
        case Action.TurnOn =>
          points =>
            points.foldLeft(currentLights): (acc, light) =>
              val currentBrightness = acc.getOrElse(light, 0) + 1
              acc + (light -> currentBrightness)
        case Action.TurnOff =>
          points =>
            points.foldLeft(currentLights): (acc, light) =>
              val currentBrightness = acc.getOrElse(light, 0) - 1
              if currentBrightness < 0 then acc - light
              else acc + (light -> currentBrightness)
        case Action.Toggle =>
          points =>
            points.foldLeft(currentLights): (acc, light) =>
              val currentBrightness = acc.getOrElse(light, 0) + 2
              acc + (light -> currentBrightness)

    brightnessFunction(instruction.rect.points)

  val result = grid(instructions)(transition).values.sum
  println(s"The result for part 2 is $result")

case class Grid[A](initial: A):

  def apply(instructions: Instructions)(transition: Transition[A]): A =
    instructions.foldLeft(initial)(transition)

type Transition[S] = (S, Instruction) => S
type Instructions = Seq[Instruction]

case class Instruction(rect: Rectangle, action: Action)

case class Rectangle(from: Point, to: Point):
  def points: Set[Point] =
    for
      y <- from.y to to.y
      x <- from.x to to.x
    yield Point(x, y)
  .toSet

enum Action:
  case TurnOn, TurnOff, Toggle

case class Point(x: Int, y: Int)

object Point:
  def unapply(string: String): Option[Point] =
    string match
      case s"${I(x)},${I(y)}" => Some(Point(x, y))
      case _                  => None

object I:
  def unapply(string: String): Option[Int] = string.toIntOption

def parseFile(file: String): Instructions =
  Using.resource(Source.fromResource(file)): source =>
    source
      .getLines()
      .map:
        case s"turn on ${Point(start)} through ${Point(end)}" =>
          Instruction(Rectangle(start, end), Action.TurnOn)
        case s"turn off ${Point(start)} through ${Point(end)}" =>
          Instruction(Rectangle(start, end), Action.TurnOff)
        case s"toggle ${Point(start)} through ${Point(end)}" =>
          Instruction(Rectangle(start, end), Action.Toggle)
      .toSeq
