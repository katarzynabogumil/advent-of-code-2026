//> using scala 3.3.6

import java.nio.file.{Files, Path}
import scala.io.Source
import scala.util.Using

case class Point(x: Int, y: Int):
  def +(dx: Int, dy: Int): Point = Point(x + dx, y + dy)

type Forest = Set[Point]

object Forest:
  def fromPoints(points: Set[Point]): Forest = points

extension (forest: Forest)
  def hasTrees(p1: Point, p2: Point): Boolean =
    forest.contains(p1) && forest.contains(p2)

def isSquare(forest: Forest, a: Point, b: Point): Boolean =
  val Point(x1, y1) = a
  val Point(x2, y2) = b
  x2 > x1 &&
  y2 > y1 &&
  (y2 - y1) == (x2 - x1) &&
  forest.hasTrees(Point(x1, y2), Point(x2, y1))

def part1(forest: Forest): Int =
  val trees = forest.toList
  trees.map { a =>
    trees.count(b => isSquare(forest, a, b))
  }.sum

def findSquare(forest: Forest, a: Point, b: Point): Option[Set[Point]] =
  Option.when(isSquare(forest, a, b)) {
    Set(a, b, Point(a.x, b.y), Point(b.x, a.y))
  }

def findRotatedSquare(forest: Forest, a: Point, b: Point): Option[Set[Point]] =
  val dx = b.x - a.x
  val dy = a.y - b.y
  Option.when(dx > 0 && dy > 0) {
    val c = a + (dy, dx)
    val d = b + (dy, dx)
    Option.when(forest.hasTrees(c, d))(Set(a, b, c, d))
  }.flatten

def part2(forest: Forest): Int =
  val trees = forest.toList
  val squares = for
    a <- trees
    b <- trees
    square <- findSquare(forest, a, b) ++ findRotatedSquare(forest, a, b)
  yield square
  squares.toSet.size

def parseInput(path: Path): Forest =
  val lines = readLines(path)
  val points = for
    (row, y) <- lines.zipWithIndex
    (char, x) <- row.zipWithIndex
    if char == '#'
  yield Point(x, y)
  Forest.fromPoints(points.toSet)

def readLines(path: Path): List[String] =
  require(Files.exists(path), s"File not found: $path")
  Using.resource(Source.fromFile(path.toFile, "UTF-8"))(_.getLines().toList)

@main def run(): Unit =
  val forest = parseInput(Path.of("input.txt"))
  println(s"Part 1: ${part1(forest)}")
  println(s"Part 2: ${part2(forest)}")