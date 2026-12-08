package fr.sncf.fast.adventofcode2026

object Day08 extends AdventOfCode {

  override def fileName: String = "aoc08.txt"

  val data: Array[String] = input.map(_.split(": ")(1))

  private val seed: String = data(0)
  private val start: Int = data(1).toInt
  private val length: Int = data(2).toInt

  private def computeStar1() = {
    var currentSize = seed.length
    var currentStack = seed
    var i = 0

    while (currentSize < start + length) {
      currentStack += currentStack.slice(i, 2*i+1).reverse
      i += 1
      currentSize = currentStack.length
    }

    currentStack.slice(start - 1, start + length - 1)
  }

  override def execute(): (Any, Any) = {
    val star1 = computeStar1()
    val star2 = ""

    (star1, star2)
  }
}
