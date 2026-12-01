import scala.io.Source
import scala.collection.mutable.{Queue => MutQ, Set => MutSet, Map => MutMap}
import scala.collection.immutable.TreeSet
import scala.annotation.tailrec

object RaceCondition {

  case class Coord(i: Long, j: Long) {
    def neighbors: List[Coord] = List((i+1, j), (i -1, j), (i, j-1), (i, j+1)).map(p => Coord(p._1, p._2))
  }

  implicit val ordCoord: Ordering[Coord] = Ordering.by(c => (c.i, c.j))
  implicit val ordList: Ordering[List[(Int, Coord)]] = Ordering.by(_.headOption)

  implicit class gridOps(grid: Vector[Vector[Char]]) {
    def apply(c: Coord): Char = grid(c.i.toInt)(c.j.toInt)
    def indices2d: Array[Coord] = grid.indices.flatMap(i => grid(i).indices.map(Coord(i, _))).toArray
  }

  @tailrec
  def bfs(
    grid: Vector[Vector[Char]],
    visit: TreeSet[(Int, Coord, List[(Int, Coord)])],
    visited: Set[Coord],
    finish: Coord
  ): List[(Int, Coord)] = {
    val (cost, coord, path) = visit.head
    val toVisit = visit.tail ++ coord.neighbors.map(c => (cost+1, c, (cost+1, c) :: path))
    if(grid(coord) == '#' || visited(coord)) bfs(grid, visit.tail, visited + coord, finish)
    else if(coord == finish) path
    else bfs(grid, toVisit, visited + coord, finish)
  }

  def bfsCheat(maxs: Vector[(Int, Coord)], save: Int): Int = 
    maxs.indices.map { i =>
      val iNeighbors = maxs(i)._2.neighbors.flatMap(_.neighbors).toSet
      ((i+1) until maxs.length).count { j =>
        iNeighbors(maxs(j)._2) && (maxs(i)._1 - maxs(j)._1 -2 >= save)
      }
    }.sum

  def solve(lines: List[String], save: Int): Int = {
    val grid = lines.toVector.map(_.toVector)
    val start = grid.indices2d.find(c => grid(c) == 'S').get
    val finish = grid.indices2d.find(c => grid(c) == 'E').get
    val noCheat = bfs(grid, TreeSet((0, start, List((0, start)))), Set.empty, finish)
    bfsCheat(noCheat.toVector, save)
  }


  def main(args: Array[String]): Unit = {
    val input = Source.fromFile("input2.txt").getLines.toList
    val solution = solve(input, 100)
    println(s"Solution: $solution")
    
  }

}
