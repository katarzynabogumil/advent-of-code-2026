//> using scala 3.3.6
//> using dep org.scalanlp::breeze:2.1.0

import breeze.linalg._
import java.nio.file.{Files, Path}
import scala.io.Source
import scala.util.Using

type PointMap = Map[String, PointMapValue]
type PointMapValue = (List[String], Point)
type PointEntries = List[(String, PointMapValue)]

case class Point(x: Int, y: Int):
  def +(p: Point): Point = Point(x + p.x, y + p.y)
  def /(n: Int): Point = Point(x / n, y / n)

def computePoint(points: PointMap, p: String): Option[Point] =
  if !points.contains(p) then None
  else
    val (sources, pointValue) = points(p)
    sources match
      case Nil =>
        Some(pointValue)
      case src :: Nil =>
        Some(computePoint(points, src).get + pointValue)
      case a :: b :: Nil =>
        val p1 = computePoint(points, a).get
        val p2 = computePoint(points, b).get
        Some((p1 + p2) / 2)
      case _ =>
        None

def part1(): Point =
  val points = readRuleLines(Path.of("input.txt")).toMap
  computePoint(points, "SHOVEL").get

// Only solved after hints about treating it as a system of linear equations
// and researching Scala libraries for linear algebra / matrix operations
def solveEntries(entries: PointEntries): Map[String, Point] =
  val names = (entries.iterator.map(_._1) ++ entries.iterator.flatMap(_._2._1))
    .toList
    .distinct

  val idx  = names.zipWithIndex.toMap
  val rows = entries.size
  val cols = names.size

  val A  = DenseMatrix.zeros[Double](rows, cols)
  val bx = DenseVector.zeros[Double](rows)
  val by = DenseVector.zeros[Double](rows)

  for (((name, (deps, p)), row) <- entries.zipWithIndex) do
    deps match
      case Nil =>
        A(row, idx(name)) = 1.0
        bx(row) = p.x.toDouble
        by(row) = p.y.toDouble

      case List(src) =>
        A(row, idx(name)) = 1.0
        A(row, idx(src)) = -1.0
        bx(row) = p.x.toDouble
        by(row) = p.y.toDouble

      case List(a, b) =>
        A(row, idx(name)) = 2.0
        A(row, idx(a)) = -1.0
        A(row, idx(b)) = -1.0
        bx(row) = 0.0
        by(row) = 0.0

      case other =>
        throw new IllegalArgumentException(s"Unexpected entry for $name: $other")

  val solX = A \ bx
  val solY = A \ by

  names.zipWithIndex.map { case (n, i) =>
    n -> Point(math.round(solX(i)).toInt, math.round(solY(i)).toInt)
  }.toMap

def part2(): Point =
  val entries = readRuleLines(Path.of("input.txt"))
  val coords  = solveEntries(entries)
  coords("X")

def parseRuleLine(line: String): (String, PointMapValue) =
  line.trim match
    case s"$name is at $x,$y" =>
      name.trim -> (Nil -> Point(x.trim.toInt, y.trim.toInt))
    case s"$name is $dx,$dy from $src" =>
      name.trim -> (List(src.trim) -> Point(dx.trim.toInt, dy.trim.toInt))
    case s"$name is between $a and $b" =>
      name.trim -> (List(a.trim, b.trim) -> Point(0, 0))
    case other =>
      throw new IllegalArgumentException(s"Bad line: $other")

def readRuleLines(path: Path): List[(String, PointMapValue)] =
  require(Files.exists(path), s"File not found: $path")
  Using.resource(Source.fromFile(path.toFile, "UTF-8")): src =>
    src.getLines()
      .map(parseRuleLine)
      .toList

@main def run(): Unit =
  val p1 = part1()
  println(s"Part 1: ${p1.x},${p1.y}")

  val p2 = part2()
  println(s"Part 2: ${p2.x},${p2.y}")