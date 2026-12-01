import scala.io.Source
import scala.collection.mutable

object WarehouseWoes2 {

  def parseMoves(input: Iterator[String]): Seq[Direction] =
    input.flatMap(_.map(Direction.ofChar)).toSeq

  def parse(inputFile: String, cellMatcher: Char => Seq[WarehouseCell]): (Warehouse, Seq[Direction]) = {
    val file = Source.fromFile(inputFile)
    try {
      val input = file.getLines()
      val cells = input
        .takeWhile(!_.isEmpty)
        .map(l => l.toVector.flatMap(cellMatcher))
        .toVector
        val robotRow = cells.indexWhere(_.contains(WarehouseCell.Robot))
        val robotCol = cells(robotRow).indexOf(WarehouseCell.Robot)
        (new Warehouse(cells, robotRow, robotCol), parseMoves(input))
    } finally {
      file.close()
    }
  }

  def part(cellMatcher: Char => Seq[WarehouseCell])(inputFile: String): Int = {
    val (warehouse, moves) = parse(inputFile, cellMatcher)
    moves.foldLeft(warehouse){case (wh, d) => wh.move(d)}.score
  }

  def main(args: Array[String]): Unit = {
    val solution = part(WarehouseCell.ofChar2)("input.txt")
    println(s"Solution: $solution")
  }


  implicit class WarehouseOps(cells: Vector[Vector[WarehouseCell]]) {
    def updated(updates: Iterable[((Int, Int), WarehouseCell)]): Vector[Vector[WarehouseCell]] = {
      val newCells = cells.map(_.toArray).toArray
      updates.foreach { case ((row, col), cell) => newCells(row)(col) = cell }
      newCells.map(_.toVector).toVector
    }
  }

  sealed trait WarehouseCell {
    def repr: Char
  }

  object WarehouseCell {
    case object Empty extends WarehouseCell {
      val repr: Char = '.'
    }

    case object Wall extends WarehouseCell {
      val repr: Char = '#'
    }

    case object Box extends WarehouseCell {
      val repr: Char = 'O'
    }

    case object LeftBox extends WarehouseCell {
      val repr: Char = '['
    }

    case object RightBox extends WarehouseCell {
      val repr: Char = ']'
    }

    case object Robot extends WarehouseCell {
      val repr: Char = '@'
    }

    val ofChar1 = Map.from(Seq(Wall, Box, Empty, Robot).map(c => (c.repr, Seq(c))))
    val ofChar2 = Map(
      '#' -> Seq(Wall, Wall),
      'O' -> Seq(LeftBox, RightBox),
      '.' -> Seq(Empty, Empty),
      '@' -> Seq(Robot, Empty)
    )
  }

  sealed trait Direction {
    def apply(row: Int, col: Int, n: Int = 1): (Int, Int)
  }

  object Direction {
    case object Up extends Direction {
      def apply(row: Int, col: Int, n: Int): (Int, Int) = (row - n, col)
    }
    case object Down extends Direction {
      def apply(row: Int, col: Int, n: Int): (Int, Int) = (row + n, col)
    }
    case object Left extends Direction {
      def apply(row: Int, col: Int, n: Int): (Int, Int) = (row, col - n)
    }
    case object Right extends Direction {
      def apply(row: Int, col: Int, n: Int): (Int, Int) = (row, col + n)
    }

    val ofChar: Map[Char, Direction] = Map(
      '^' -> Up,
      'v' -> Down,
      '<' -> Left,
      '>' -> Right
    )
  }

  class Warehouse(val cells: Vector[Vector[WarehouseCell]], robotRow: Int, robotCol: Int) {
    def positionsToMove(posRow: Int, posCol: Int, d: Direction): Option[Seq[(Int, Int)]] = {
      val (nextRow, nextCol) = d(posRow, posCol)
      cells.lift(nextRow).flatMap(_.lift(nextCol)).flatMap {
        case WarehouseCell.Empty => Some(Nil)
        case WarehouseCell.Wall => None
        case WarehouseCell.Box | WarehouseCell.LeftBox =>
          positionsToMove(nextRow, nextCol, d).map((nextRow, nextCol) +: _)
        case WarehouseCell.RightBox =>
          positionsToMove(posRow, posCol - 1, d)
        case WarehouseCell.Robot =>
          throw new AssertionError("should not reach robot in traversal")
      }
    }

    def move(d: Direction): Warehouse = positionsToMove(robotRow, robotCol, d) match {
      case None => this
      case Some(positions) =>
        val positionsAndRobot = (robotRow, robotCol) +: positions
        val clearUpdates = positionsAndRobot.map(p => (p, WarehouseCell.Empty))
        val moveUpdates = positionsAndRobot.map{
          case (row, col) => (d(row, col), cells(row)(col))
        }
        val newCells = WarehouseOps(cells).updated(clearUpdates ++ moveUpdates)
        val (newRobotRow, newRobotCol) = d(robotRow, robotCol)
        new Warehouse(newCells, newRobotRow, newRobotCol)
    }

    def score: Int = cells.iterator.zipWithIndex.flatMap { case (row, r) =>
      row.iterator.zipWithIndex.map {
        case (cell, c) => cell match {
          case WarehouseCell.Box | WarehouseCell.LeftBox => 100 * r + c
          case _ => 0
        }
      }
    }.sum
  }

}

