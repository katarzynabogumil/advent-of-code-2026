//> using scala 3.3.6

import java.nio.file.{Files, Path}
import scala.collection.mutable
import scala.io.Source
import scala.util.Using

type Graph = Map[String, Set[String]]
type Grid = Array[Array[String]]

case class Point(x: Int, y: Int):
  def +(p: Point): Point = Point(x + p.x, y + p.y)
  def -(p: Point): Point = Point(x - p.x, y - p.y)

private val EmptyCell = "."

def printGrid(grid: Grid): Unit =
  println(grid.map(_.mkString("-")).mkString(s"\n"))

def isCorner(x: Int, y: Int, size: Int): Boolean =
  (x == 0 || x == size - 1) && (y == 0 || y == size - 1)

def isBorder(x: Int, y: Int, size: Int): Boolean =
  !isCorner(x, y, size) && (x == 0 || y == 0 || x == size - 1 || y == size - 1)

def getNeighbours(x: Int, y: Int, size: Int): IndexedSeq[Point]=
  for
      x2 <- math.max(0, x - 1) to math.min(x + 1, size - 1)
      y2 <- math.max(0, y - 1) to math.min(y + 1, size - 1)
      if !(x2 == x && y2 == y) && !(x2 != x && y2 != y)
  yield Point(x2, y2)

def fillInGrid(grid: Grid, graph: Graph): Unit =
  val size = grid.length
  val start = graph.find((s, next) => next.size == 2).get
  val visited = mutable.Set(start._1)
  grid(0)(0) = start._1
  
  for
    y <- 0 until size
    x <- 0 until size
  yield 
    getNeighbours(x, y, size)
      .filter(p => grid(p.y)(p.x) == EmptyCell)
      .foreach(p => {
        // Finding value for this point p
        val neighboursCount= if isCorner(p.x, p.y, size) then 2 else if isBorder(p.x, p.y, size) then 3 else 4
        val filledNeighbours = getNeighbours(p.x, p.y, size)
          .filter(p2 => grid(p2.y)(p2.x) != EmptyCell)
          .map(p2 => grid(p2.y)(p2.x))
          .toSet
        grid(p.y)(p.x) = graph.find((s, sSet) => {
          filledNeighbours.subsetOf(sSet) && !visited.contains(s) && neighboursCount == sSet.size
          }).get._1
        visited += grid(p.y)(p.x)
      })

def findValue(grid: Grid, goal: String): Point =
  (for
    y <- grid.indices
    x <- grid(y).indices
    if grid(y)(x) == goal
  yield Point(x, y)).headOption.get

def rotateClockwise(grid: Grid): Grid =
  val height = grid.length
  val width = if height == 0 then 0 else grid(0).length
  Array.tabulate(width, height) { (y, x) =>
    grid(height - 1 - x)(y)
  }

def transpose(grid: Grid): Grid =
  val height = grid.length
  val width = if height == 0 then 0 else grid(0).length
  Array.tabulate(width, height) { (y, x) =>
    grid(x)(y)
  }

def findMatchingOrientation(start: Grid)(isMatch: Grid => Boolean): Option[Grid] = {
  var current = start
  var step = 0
  var found: Option[Grid] = None

  while (step < 4 && found.isEmpty) {
    val transposed = transpose(current)

    if (isMatch(current)) {
      found = Some(current)
    } else if (isMatch(transposed)) {
      found = Some(transposed)
    } else {
      current = rotateClockwise(current)
      step += 1
    }
  }

  found
}

def part2(grid: Grid): String =
  val goal = "2026"
  val p1 = Point(47,30)
  val p2 = Point(29,59)
  val p3 = Point(56,35)
  val v1to2= p2 - p1
  val v2to3= p3 - p2

  val matchingGrid = findMatchingOrientation(grid)(g => {
    val newP1 = findValue(g, "1")
    val newP2 = findValue(g, "2")
    val newP3 = findValue(g, "3")
    val newV1to2 = newP2 - newP1
    val newV2to3 = newP3 - newP2
    newV1to2 == v1to2 && newV2to3 == v2to3
  }).get
  // printGrid(matchingGrid)

  val newP1 = findValue(matchingGrid, "1")
  val shift = p1 - newP1

  val result = findValue(matchingGrid, goal) + shift
  s"${result.x},${result.y}"

def part1(grid: Grid): String =
  grid(grid.length/2)(grid.length/2)

def readLines(path: Path): Graph =
  require(Files.exists(path), s"File not found: $path")
  Using.resource(Source.fromFile(path.toFile, "UTF-8"))(_.getLines().toList)
    .flatMap { entry =>
      entry.split("-", 2) match {
        case Array(src, targetsStr) if targetsStr.trim.nonEmpty =>
          val s = src.trim
          val targets = targetsStr.split(",").map(_.trim).filter(_.nonEmpty).toList
          targets.flatMap(t => List(s -> t, t -> s))
        case _ =>
          Nil
      }
    }
    .groupMap(_._1)(_._2)
    .view
    .mapValues(_.toSet)
    .toMap

@main def run(): Unit =
  val graph = readLines(Path.of("input.txt"))
  val length = math.sqrt(graph.size).toInt
  val grid: Grid = Array.fill(length, length)(EmptyCell)
  fillInGrid(grid, graph)
  
  println(s"Part 1: ${part1(grid)}")
  println(s"Part 2: ${part2(grid)}")