import scala.io.Source
import scala.util.Using
import scala.annotation.tailrec

object Solution:

  def readInput(filename: String): String = 
    Using.resource(Source.fromFile(filename)) { src =>
      src.mkString.trim
    }

  def partOne(): Unit = 
    val colors = "roygbv"
    val input = readInput("input.txt")

    val (_, total) = input.foldLeft((0, 0)) { case ((cur, acc), c) =>
      val t = colors.indexOf(c)
      val d = Math.floorMod(t - cur - 1, 6) + 1
      (t, acc + d)
    }
    println(total)

  @main def partTwo(): Unit =
    val colors = "roygbv"
    val input = readInput("input.txt")
    val counts = colors.map(c => input.count(_ == c)).toVector
    @tailrec
    def helper(cur: Int, counts: Vector[Int], total: Long): Long =
      if counts.forall(_ == 0) then total
      else
        val k = (0 until 6).find(k => counts(Math.floorMod(cur - k, 6)) > 0).get
        val t = Math.floorMod(cur - k, 6)
        helper(t, counts.updated(t, counts(t) - 1), total + (6 - k))
    println(helper(0, counts, 0L))

end Solution
