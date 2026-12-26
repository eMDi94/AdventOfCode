package aoc15.day5

import scala.util.Using
import scala.io.Source

@main def part1(): Unit =
  val strings = parseFile("aoc15/day5/input.txt")
  val count = strings.count(Predicates.part1Predicate(_))
  println(s"The result for part 1 is $count")

@main def part2(): Unit =
  val strings = parseFile("aoc15/day5/input.txt")
  val count = strings.count(Predicates.part2Predicate(_))
  println(s"The result for part 2 is $count")

object Predicates:
  val threeVowelsPredicate: Predicate[String] =
    Predicate.Simple(_.iterator.count(_.isVowel) >= 3)

  val repeatedLetterPredicate: Predicate[String] = Predicate.Simple: input =>
    case class State(currentLetter: Char, letters: Set[Char])
    val startLetter = input.head
    input.tail
      .foldLeft(State(startLetter, Set.empty)): (state, currentLetter) =>
        if currentLetter == state.currentLetter then
          state.copy(letters = state.letters + currentLetter)
        else state.copy(currentLetter = currentLetter)
      .letters
      .size > 0

  val notContainsBadStringsPredicate: Predicate[String] = Predicate.Simple:
    input => !Set("ab", "cd", "pq", "xy").exists(input.contains)

  val part1Predicate: Predicate[String] = Seq(
    threeVowelsPredicate,
    repeatedLetterPredicate,
    notContainsBadStringsPredicate
  ).reduce((p1, p2) => p1.and(p2))

  val repeatedPairWithoutOverlapping: Predicate[String] = Predicate.Simple:
    input =>
      input
        .sliding(2)
        .zipWithIndex
        .exists:
          case (pair, index) =>
            input.indexOf(pair, index + 2) >= 0

  val letterWithAtLeastOnLetterBetween: Predicate[String] = Predicate.Simple:
    input =>
      input
        .sliding(3)
        .exists:
          case group => group(0) == group(2)

  val part2Predicate: Predicate[String] =
    repeatedPairWithoutOverlapping.and(letterWithAtLeastOnLetterBetween)

def parseFile(file: String): Seq[String] =
  Using.resource(Source.fromResource(file))(_.getLines().toSeq)

sealed trait Predicate[A]:
  def apply(input: A): Boolean

  def and(other: Predicate[A]): Predicate[A] =
    Predicate.And(this, other)

object Predicate:
  case class Simple[A](run: A => Boolean) extends Predicate[A]:
    override def apply(input: A) = run(input)

  case class And[A](self: Predicate[A], other: Predicate[A])
      extends Predicate[A]:
    override def apply(input: A): Boolean = self(input) && other(input)

  def evaluate[A](predicate: Predicate[A], input: A): Boolean =
    predicate(input)

extension (char: Char)
  def isVowel: Boolean =
    "aeiouAEIOU".contains(char)

extension (string: String)
  def findAllOccurences(searched: String): Iterator[Int] =
    Iterator
      .iterate(string.indexOf(searched)): index =>
        string.indexOf(searched, index + 1)
      .takeWhile(_ >= 0)
