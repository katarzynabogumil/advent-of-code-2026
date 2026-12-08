//> using scala 3.3.6

import java.nio.file.{Files, Path}
import scala.annotation.tailrec
import scala.io.Source
import scala.util.Using

case class Input(seed: String, start: Int, length: Int)

// Previous version - new string on each iteration
// def transformString(in: Input): String = 
//   var s = in.seed
//   var step = 0
//   while s.length < in.start + in.length do {
//     s += s.substring(step, step + step + 1).reverse
//     step += 1
//   }
//   s

// Mutable string
def transformString(in: Input): String =
  val sb = new StringBuilder(in.seed)
  var step = 0
  while sb.length < in.start + in.length do
    val chunk = sb.substring(step, step + step + 1).reverse
    sb.append(chunk)
    step += 1
  sb.toString

def part1(in: Input): String =
  val s = transformString(in)
  s.substring(in.start - 1, in.start + in.length - 1)

def stepsToExceed(target: Long): Long =
  @tailrec
  def loop(remaining: Long, step: Long): Long = {
    if (remaining < 0) step - 1
    else loop(remaining - step, step + 1)
  }
  loop(target, 1)

def additiveFactorial(n: Long): Long = 
  @tailrec
  def loop(acc: Long, current: Long): Long = {
    if (current <= 0) acc
    else loop(acc + current, current - 1)
  }
  loop(0, n)

// Assumes the password is included within one step due to its size of 14_142_136
def part2(in: Input): String =
  val start = in.start + 100_000_000_000_000L

  val lastStep = stepsToExceed(start + in.length - in.seed.length)
  val lastStepStartIdx = in.seed.length + additiveFactorial(lastStep - 1)

  val s = transformString(Input(in.seed, lastStep.toInt, lastStep.toInt))
  val lastStepString = s.substring((lastStep - 1).toInt, (lastStep * 2 - 1).toInt).reverse
  
  val diff = (start - lastStepStartIdx).toInt
  lastStepString.substring(diff - 1, diff + in.length - 1)
  
def readLines(path: Path): Input =
  require(Files.exists(path), s"File not found: $path")
  val fields = Using.resource(Source.fromFile(path.toFile, "UTF-8")) { src =>
    src
      .getLines()
      .map {
        case s"$key: $value" => key.trim -> value.trim
        case other => throw new IllegalArgumentException(s"Bad line: $other")
      }
      .toMap
  }
  Input(
    seed = fields("Seed"),
    start = fields("Password start").toInt,
    length = fields("Password length").toInt
  )

@main def run(): Unit =
  val input = readLines(Path.of("input.txt"))
  println(s"Part 1: ${part1(input)}")

  val t = System.nanoTime()
  println(s"Part 2: ${part2(input)}")
  val elapsedMs = (System.nanoTime() - t) / 1_000_000.0
  println(f"Part 2 done in: $elapsedMs%.3f ms")