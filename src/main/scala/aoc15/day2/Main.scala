package aoc15.day2

import scala.util.Using
import scala.io.Source

@main def part1(): Unit =
  val presents = parseFile("aoc15/day2/input.txt")
  val result = presents.map(_.totalArea).sum
  println(s"The result of part 1 is $result")

@main def part2(): Unit =
  val presents = parseFile("aoc15/day2/input.txt")
  val result = presents.map(_.totalRibbon).sum
  println(s"The result of part 2 is $result")

case class Present(length: Int, width: Int, height: Int):
  lazy val area: Int = faces.map(2 * _).sum
  lazy val totalArea: Int = area + minFace

  lazy val ribbonPerimeter: Int =
    sizes.combinations(2).map(_.map(2 * _).sum).min
  lazy val totalRibbon: Int = ribbonPerimeter + length * width * height

  private val sizes: Seq[Int] = Seq(length, width, height).sorted
  private val lengthWidth: Int = length * width
  private val widthHeight: Int = width * height
  private val lengthHeight: Int = length * height
  private val faces: Seq[Int] = Seq(lengthWidth, widthHeight, lengthHeight)
  private val minFace: Int = faces.min

def parseFile(file: String): Seq[Present] =
  Using.resource(Source.fromResource(file)): source =>
    source
      .getLines()
      .map:
        case s"${I(length)}x${I(width)}x${I(height)}" =>
          Present(length, width, height)
      .toSeq

object I:
  def unapply(s: String): Option[Int] =
    s.toIntOption
