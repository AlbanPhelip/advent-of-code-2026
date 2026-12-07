package fr.sncf.fast.adventofcode2026

import scala.util.Try

object Day07 extends AdventOfCode {

  override def fileName: String = "aoc07.txt"

  trait Instruction

  private case class IsBetween(loc1: String, loc2: String) extends Instruction
  private case class IsFrom(x: Int, y: Int, loc: String) extends Instruction
  private case class IsAt(x: Int, y: Int) extends Instruction

  private def parseButton(instruction: String): Instruction = {
    val isBetweenRegex = """between (\w+) and (\w+)""".r
    val isAtRegex = """at (\d+),(\d+)""".r
    val isFromRegex = """([+-]\d+),([+-]\d+) from (\w+)""".r

    instruction match {
      case isBetweenRegex(loc1, loc2) => IsBetween(loc1, loc2)
      case isAtRegex(x, y) => IsAt(x.toInt, y.toInt)
      case isFromRegex(x, y, loc) => IsFrom(x.toInt, y.toInt, loc)
    }
  }

  val data: Map[String, Instruction] = input
    .map(_.split(" is "))
    .map(x => (x(0), parseButton(x(1))))
    .toMap

  private def getLocation(loc: String): (Int, Int) = {
    data(loc) match {
      case IsBetween(loc1, loc2) =>
        val (x1, y1) = getLocation(loc1)
        val (x2, y2) = getLocation(loc2)
        ((x1 + x2) / 2, (y1 + y2) / 2)
      case IsFrom(x, y, loc) =>
        val (lx, ly) = getLocation(loc)
        (lx + x, ly + y)
      case IsAt(x, y) => (x, y)
    }
  }


  override def execute(): (Any, Any) = {

    val star1 = getLocation("SHOVEL")
    val star2 = 0L

    (star1, star2)
  }
}
