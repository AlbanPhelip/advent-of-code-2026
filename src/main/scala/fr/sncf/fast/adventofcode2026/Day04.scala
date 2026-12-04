package fr.sncf.fast.adventofcode2026

import scala.util.Try

object Day04 extends AdventOfCode {

  override def fileName: String = "aoc04.txt"

  val data: Array[Array[Char]] = input.map(_.toCharArray)

  private def areCharsAllEqual(chars: Array[Char]): Boolean = {
    chars.filter(_ != '?').distinct.length <= 1
  }

  private def findMiniumSequenceLength(barcode: Array[Char]): Int = {
    var sequenceFound = false
    var sequenceLength = 0
    while (!sequenceFound && sequenceLength < barcode.length) {
      sequenceLength += 1
      val chunks = barcode.grouped(sequenceLength).toArray
      sequenceFound = (0 until sequenceLength)
        .map(i => areCharsAllEqual(chunks.map(x => Try(x(i)).getOrElse('?'))))
        .reduce(_ && _)
    }
    sequenceLength
  }

  override def execute(): (Long, Long) = {

    val star1 = data.map(findMiniumSequenceLength).sum
    val star2 = findMiniumSequenceLength(data.flatten)

    (star1, star2)
  }
}
