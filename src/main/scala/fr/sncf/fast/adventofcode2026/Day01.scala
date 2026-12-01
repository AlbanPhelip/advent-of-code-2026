package fr.sncf.fast.adventofcode2026

object Day01 extends AdventOfCode {

  override def fileName: String = "aoc01.txt"
  override def execute(): (Long, Long) = {

    val counts = input
      .groupBy(identity)
      .toSeq
      .sortBy(_._2.length)
      .map(_._1.toLong)

    val star1 = counts.takeRight(3).product
    val star2 = counts.take(3).product

    (star1, star2)
  }
}
