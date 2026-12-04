import scala.io.Source
import scala.util.Using

object Solution:
  
  def readInput(filename: String): List[String] =
    Using.resource(Source.fromFile(filename)) { src =>
      src.getLines().map(_.trim).toList
    }

  def parseTrees(lines: List[String]): Set[(Int, Int)] =
    (for {
      (line, i) <- lines.zipWithIndex
      (c, j)    <- line.zipWithIndex
      if c == '#'
    } yield (i, j)).toSet
      

  def partOne(): Unit = 
    val input = readInput("input.txt")
    val rows = input.size
    val cols = input.head.size
    val trees = parseTrees(input)

    val solution = (for 
      (r, c) <- trees.iterator
      s <- (1 until (Math.min(rows - r, cols - c))).iterator
      if Set((r, c), (r, c+s), (r+s, c), (r+s, c+s)).forall(trees)
    yield ((r, c), s)).size

    println(solution)

  @main def partTwo(): Unit =
    val input = readInput("input.txt")
    val rows = input.size
    val cols = input.head.size
    val n = Math.max(rows, cols)
    val trees = parseTrees(input)

    val solution = (for
      (r, c) <- trees.iterator
      a      <- (1 until n).iterator
      b      <- (0 until n).iterator
      if trees((r + a, c + b)) &&
         trees((r + a - b, c + a + b)) &&
         trees((r - b, c + a))
    yield 1).size

    println(solution)

end Solution
