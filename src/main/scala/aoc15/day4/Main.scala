package aoc15.day4

import java.security.MessageDigest

@main def part1(): Unit =
  val secretKeys = Seq("abcdef", "pqrstuv", "bgvyzdsv")
  secretKeys.foreach: secretKey =>
    val result = searchNumber(secretKey, 5)
    println(s"Part 1. Solution for secret key $secretKey is $result")

@main def part2(): Unit =
  val secretKeys = Seq("abcdef", "pqrstuv", "bgvyzdsv")
  secretKeys.foreach: secretKey =>
    val result = searchNumber(secretKey, 6)
    println(s"Part 2. Solution for secret key $secretKey is $result")

def searchNumber(secretKey: String, leadingZeros: Int): Int =
  val prefix = "0" * leadingZeros

  Iterator
    .from(1)
    .find: currentNumber =>
      val input = secretKey + currentNumber
      val hash = md5(input)

      hash.startsWith(prefix)
    .get

def md5(input: String): String =
  val digest = MessageDigest.getInstance("MD5")
  val bytes = digest.digest(input.getBytes("UTF-8"))

  bytes.map(b => f"${b & 0xff}%02x").mkString
