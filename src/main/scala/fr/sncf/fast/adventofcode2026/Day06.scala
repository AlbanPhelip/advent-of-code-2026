package fr.sncf.fast.adventofcode2026

object Day06 extends AdventOfCode {

  override def fileName: String = "aoc06.txt"

  private def buildGraph(input: Seq[String]): Map[String, Set[String]] = {
    val graph = scala.collection.mutable.Map.empty[String, scala.collection.mutable.Set[String]]

    input.foreach { line =>
      val Array(id, connections) = line.split("-", 2)

      graph.getOrElseUpdate(id, scala.collection.mutable.Set.empty)

      connections.split(",").foreach { connectedId =>
        graph.getOrElseUpdate(id, scala.collection.mutable.Set.empty) += connectedId
        graph.getOrElseUpdate(connectedId, scala.collection.mutable.Set.empty) += id
      }
    }

    graph.map { case (id, connections) => id -> connections.toSet }.toMap
  }

  private val graph = buildGraph(input)

  private def bfs(start: String): Map[String, Int] = {

    val distances = scala.collection.mutable.Map(start -> 0)
    val queue = scala.collection.mutable.Queue(start)

    while (queue.nonEmpty) {
      val current = queue.dequeue()

      graph(current).foreach { neighbor =>
        if (!distances.contains(neighbor)) {
          distances(neighbor) = distances(current) + 1
          queue.enqueue(neighbor)
        }
      }
    }

    distances.toMap
  }

  private def findCenter(): Long = {

    val corners = graph.filter(_._2.size == 2).keys.toSeq

    val cornerA = corners.head
    val distancesA = bfs(cornerA)

    val cornerB = corners
      .filter(_ != cornerA)
      .minBy(distancesA)

    val distancesB = bfs(cornerB)

    val size = distancesA(cornerB) + 1

    val center = (size - 1) / 2

    graph.keys.filter { id =>
      val x = (distancesA(id) - distancesB(id) + size - 1) / 2
      val y = distancesA(id) - x
      x == center && y == center
    }.head.toLong
  }

  override def execute(): (Long, Long) = {

    val star1 = findCenter()
    val star2 = 0

    (star1, star2)
  }
}
