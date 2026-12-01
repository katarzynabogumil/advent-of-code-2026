//> using scala 3.3.6

import java.nio.file.{Files, Paths}
import scala.io.Source
import scala.util.Using

def countLines(lines: Seq[String]): Map[String, Int] =
  lines
    .map(_.trim)
    .filter(_.nonEmpty)
    .groupMapReduce(identity)(_ => 1)(_ + _)

def part1(counts: Map[String, Int]): Long =
  val topThree = counts
    .toVector
    .sortBy(_._2)(Ordering.Int.reverse)
    .take(3)
  topThree.map(_._1.toLong).product

def part2(counts: Map[String, Int]): Long =
  val bottomThree = counts
    .toVector
    .sortBy(_._2)
    .take(3)
  bottomThree.map(_._1.toLong).product

def readLines(path: String): List[String] =
  val filePath = Paths.get(path)
  require(Files.exists(filePath), s"File not found: $path")
  Using.resource(Source.fromFile(filePath.toFile, "UTF-8"))(_.getLines().toList)

@main def run(): Unit =
  val counts = countLines(readLines("input.txt"))
  println(s"Part 1: ${part1(counts)}")
  println(s"Part 2: ${part2(counts)}")