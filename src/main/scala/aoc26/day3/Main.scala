package aoc26.day3

import scala.util.Using
import scala.io.Source

@main def part1(): Unit =
  val forest = Forest.fromFile("aoc26/day3/input.txt")
  val result = forest.squares
  println(s"The result of part 1 is $result")

@main def part2(): Unit =
  val forest = Forest.fromFile("aoc26/day3/input.txt")
  val result = forest.everyRotationSquares
  println(s"The result of part 2 is $result")

case class Forest(data: Vector[Char], rows: Int, cols: Int):
  def apply(row: Int, col: Int): Char = data(row * cols + col)

  def squares: Int =
    ((0 until rows)
      .map: row =>
        val treeCols = (0 until cols).filter(this(row, _) == '#')
        treeCols
          .combinations(2)
          .count: items =>
            val (first, second) = (items.head, items.tail.head)
            val difference = second - first
            val nextRow = row + difference
            if nextRow < rows then
              val nextRowFirst = this(nextRow, first)
              val nextRowSecond = this(nextRow, second)
              nextRowFirst == '#' && nextRowSecond == '#'
            else false
      )
      .sum

  def everyRotationSquares: Int =
    val points = (for
      row <- 0 until rows
      col <- 0 until cols if this(row, col) == '#'
    yield Point(row, col)).toSet

    val squaresFound = for
      (p1, i) <- points.zipWithIndex
      p2 <- points.drop(i + 1)
      dx = p2.x - p1.x
      dy = p2.y - p1.y

      bx2 = p1.x + p2.x - dy
      by2 = p1.y + p2.y + dx
      cx2 = p1.x + p2.x + dy
      cy2 = p1.y + p2.y - dx
      if bx2 % 2 == 0 && by2 % 2 == 0
      if cx2 % 2 == 0 && cy2 % 2 == 0

      p3 = Point(bx2 / 2, by2 / 2)
      p4 = Point(cx2 / 2, cy2 / 2)
      if points.contains(p3) && points.contains(p4)
    yield (p1, p2)

    squaresFound.size / 2

object Forest:
  def fromFile(file: String): Forest =
    Using.resource(Source.fromResource(file)): source =>
      val lines = source.getLines().toVector
      val (rows, cols) = (lines.size, lines.head.size)
      val data = lines.flatMap(_.toVector)
      Forest(data, rows, cols)

case class Point(x: Int, y: Int)
