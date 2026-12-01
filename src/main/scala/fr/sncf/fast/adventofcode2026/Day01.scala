package fr.sncf.fast.adventofcode2026

object Day01 extends AdventOfCode {

  override def fileName: String = "aoc01.txt"
  override def execute(): (Long, Long) = {

    val counts = input
      .groupBy(identity)
      .map(x => (x._1.toLong, x._2.length))
      .toArray
      .sortBy(_._2)
      .map(_._1)

    val star1 = counts.takeRight(3).product
    val star2 = counts.take(3).product

    (star1, star2)
  }
}
