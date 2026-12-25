package aoc15.day1

import scala.util.Using
import scala.io.Source

@main def part1(): Unit =
  val result = parseFile("aoc15/day1/input.txt"): iterator =>
    iterator.sum

  result.zipWithIndex.foreach: item =>
    val (currentResult, index) = item
    println(s"Part 1 line ${index + 1}. Result: $currentResult")

@main def part2(): Unit =
  val result = parseFile("aoc15/day1/input.txt"): iterator =>
    iterator
      .scanLeft(0)(_ + _)
      .zipWithIndex
      .find(_._1 < 0)
      .map(_._2)
  .zipWithIndex

  result.foreach:
    case (Some(index), lineIndex) =>
      println(s"Part 2 line ${lineIndex + 1}. Result: ${index}")
    case (None, lineIndex) =>
      println(s"Part 2 line ${lineIndex + 1}. No Result found")

def parseFile[R](file: String)(fn: Iterator[Int] => R): Seq[R] =
  val mapperFunction: Char => Int =
    case '(' => 1
    case _   => -1

  Using.resource(Source.fromResource(file)): source =>
    source
      .getLines()
      .map: line =>
        fn(line.iterator.map(mapperFunction))
      .toList
