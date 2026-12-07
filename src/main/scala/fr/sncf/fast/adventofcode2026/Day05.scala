package fr.sncf.fast.adventofcode2026

import scala.util.{Failure, Success, Try}

object Day05 extends AdventOfCode {

  trait Button {
    def push(value: Long): Long

    def push2(value: Long): Long = {
      val newValue = push(value)
      if (newValue > 9999L) value else newValue
    }
  }

  private case class DivideButton(divisor: Long) extends Button {
    override def push(value: Long): Long = value / divisor
  }

  private case class MultiplyButton(multiplier: Long) extends Button {
    override def push(value: Long): Long = value * multiplier
  }

  private case class AppendButton(number: Long) extends Button {
    override def push(value: Long): Long = {
      (value.toString + number).toLong
    }
  }

  private case class ReplaceButton(digit1: Long, digit2: Long) extends Button {
    override def push(value: Long): Long = {
      value.toString.replace(digit1.toString, digit2.toString).toLong
    }
  }

  private case class OctalButton() extends Button {
    override def push(value: Long): Long = {
      java.lang.Long.toOctalString(value).toLong
    }
  }

  private case class BackspaceButton() extends Button {
    override def push(value: Long): Long = {
      value.toString.dropRight(1) match {
        case "" => 0L
        case s => s.toLong
      }
    }
  }

  private def parseButton(instruction: String): Button = {
    val numericRegex = """^\[([/*])?(\d+)]$""".r
    val rangeRegex = """^\[(\d+)->(\d+)]$""".r

    instruction match {
      case numericRegex("/", number) => DivideButton(number.toLong)
      case numericRegex("*", number) => MultiplyButton(number.toLong)
      case numericRegex(null, number) => AppendButton(number.toLong)
      case "[bksp]" => BackspaceButton()
      case "[oct]"  => OctalButton()
      case rangeRegex(start, end) => ReplaceButton(start.toLong, end.toLong)
    }
  }

  private def findAllCombinations2(buttons: Array[Button]): Array[Array[Button]] = {
    for(
      button1 <- buttons;
      button2 <- buttons
    ) yield Array(button1, button2)
  }

  private def findAllCombinations3(buttons: Array[Button]): Array[Array[Button]] = {
    for(
      button1 <- buttons;
      button2 <- buttons;
      button3 <- buttons
    ) yield Array(button1, button2, button3)
  }

  override def fileName: String = "aoc05.txt"

  val data: Array[Button] = input.head.split(" ").map(parseButton)

  override def execute(): (Long, Long) = {

   val allCombinations = data.map(Array(_)) ++ findAllCombinations2(data) ++ findAllCombinations3(data)

    val star1 = allCombinations.map { combinations =>
      combinations.foldLeft(0L) { (acc, button) =>
        button.push(acc)
      }
    }.distinct.sum

    val star2 = 0

    (star1, star2)
  }
}
