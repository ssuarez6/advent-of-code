import scala.io.Source
import scala.util.Using

object Solution:

  def readInput(filename: String): Array[Int] =
    Using.resource(Source.fromFile(filename)) { src =>
      src.getLines().map(_.trim).filter(_.nonEmpty).map(_.toInt).toArray
    }

  def leastCommonThree(counts: Array[Int], present: Array[Int], min: Int): Long =
    present.sortBy(i => (counts(i), i)).take(3).map(_ + min).foldLeft(1L)(_ * _)

  def mostCommonThree(counts: Array[Int], present: Array[Int], min: Int): Long =
    present.sortBy(i => (-counts(i), i)).take(3).map(_ + min).foldLeft(1L)(_ * _)

  def main(args: Array[String]): Unit =
    val nums = readInput(args.headOption.getOrElse("input.txt"))

    val min = nums.min
    val counts = new Array[Int](nums.max - min + 1)
    for n <- nums do counts(n - min) += 1

    val present = counts.indices.filter(counts(_) > 0).toArray

    println(s"part one (least common): ${leastCommonThree(counts, present, min)}")
    println(s"part two (most common): ${mostCommonThree(counts, present, min)}")

end Solution
