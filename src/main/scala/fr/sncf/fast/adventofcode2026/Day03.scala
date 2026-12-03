package fr.sncf.fast.adventofcode2026

import scala.util.Try

object Day03 extends AdventOfCode {

  override def fileName: String = "aoc03.txt"

  val data: Array[Array[Char]] = input.map(_.toCharArray)

  override def execute(): (Long, Long) = {

    var star1 = 0
    for (y <- data.indices) {
      for(x <- data(y).indices) {
        if (data(y)(x) == '#') {
          for (dx <- (x+1) until data(y).length) {
            if (Try(data(y)(dx) == '#' && data(y+dx-x)(x) == '#' && data(y+dx-x)(dx) == '#').getOrElse(false)) {
              star1 += 1
            }
          }
        }
      }
    }

    var star2 = 0
    for (y <- data.indices) {
      for(x <- data(y).indices) {
        if (data(y)(x) == '#') {
          for (dx <- (x+1) until data(y).length) {
            for (dy <- y until data.length) {
              if (Try(data(dy)(dx) == '#' && data(dy+dx-x)(dx-(dy-y)) == '#' && data(y+dx-x)(x-(dy-y)) == '#').getOrElse(false)) {
                star2 += 1
              }
            }
          }
        }
      }
    }

    (star1, star2)
  }
}
