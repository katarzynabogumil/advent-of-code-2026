//> using scala 3.3.6

import java.nio.file.{Files, Path}
import scala.io.Source
import scala.util.Using

def part1(lines: List[String]): Int =
  lines.map(s => findNum(s)).sum

def part2(line: String): Int =
  findNum(line)

def findNum(s: String): Int =
  var n = 1

  while n < s.length do
    var pos = 0
    var seenChunks = List.empty[String]
    var allMatch = true

    while pos < s.length && allMatch do
      val end = math.min(pos + n, s.length)
      val nextChunk = s.substring(pos, end)

      if !seenChunks.forall(prev => areSame(prev, nextChunk)) then
        allMatch = false
      else
        seenChunks = nextChunk :: seenChunks
        pos = end

    if allMatch then
      return n

    n += 1

  s.length

def areSame(a: String, b: String): Boolean = 
  val minLen = math.min(a.length, b.length)
  var i = 0
  while i < minLen do
    if a.charAt(i) != b.charAt(i) && !(a.charAt(i) == '?' || b.charAt(i) == '?') then
      return false
    i += 1
  true


def readLines(path: Path): List[String] =
  require(Files.exists(path), s"File not found: $path")
  Using.resource(Source.fromFile(path.toFile, "UTF-8"))(_.getLines().toList)

@main def run(): Unit =
  val lines = readLines(Path.of("input.txt"))
  println(s"Part 1: ${part1(lines)}")
  println(s"Part 2: ${part2(lines.mkString)}")