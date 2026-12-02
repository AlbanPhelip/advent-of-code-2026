package fr.sncf.fast.adventofcode2026

object Day02 extends AdventOfCode {

  override def fileName: String = "aoc02.txt"

  private val colors: Array[Char] = Array('r', 'o', 'y', 'g', 'b', 'v')
  private val data: Array[Char] = input.head.toCharArray

  private def computeDistance(colorStart: Char, colorDestination: Char): Int = {
    val indexStart = colors.indexOf(colorStart)
    val indexDestination = colors.indexOf(colorDestination)

    if (indexDestination > indexStart) {
      indexDestination - indexStart
    } else {
      colors.length + (indexDestination - indexStart)
    }
  }

  private def sumDistance(listOfColors: Array[Char]): Int = {
    listOfColors.foldLeft((0, 'r')) { case ((count, lastColor), color) =>
      (count + computeDistance(lastColor, color), color)
    }._1
  }

  override def execute(): (Long, Long) = {
    // Star 1
    val star1 = sumDistance(data)

    // Star 2
    val newInstructions = data.sortBy {
      case 'r' => -colors.length
      case x => -colors.indexOf(x)
    }

    val star2 = sumDistance(newInstructions)

    (star1, star2)
  }
}
