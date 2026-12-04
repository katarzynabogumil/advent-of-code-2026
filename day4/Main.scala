//> using scala 3.3.6

import java.nio.file.{Files, Path}
import scala.io.Source
import scala.util.Using

def part1(lines: List[String]): Int =
  lines.map(findNum).sum

def part2(line: String): Int =
  findNum(line)

def findNum(s: String): Int =
  (1 until s.length)
    .find { n =>
      val chunks = s.grouped(n).toList
      chunks.zipWithIndex.forall { case (chunk, idx) =>
        chunks.take(idx).forall(areSame(_, chunk))
      }
    }
    .getOrElse(s.length)

def areSame(a: String, b: String): Boolean =
  a.zip(b).forall { case (x, y) => x == y || x == '?' || y == '?' }

def readLines(path: Path): List[String] =
  require(Files.exists(path), s"File not found: $path")
  Using.resource(Source.fromFile(path.toFile, "UTF-8"))(_.getLines().toList)

@main def run(): Unit =
  val lines = readLines(Path.of("input.txt"))
  println(s"Part 1: ${part1(lines)}")
  println(s"Part 2: ${part2(lines.mkString)}")