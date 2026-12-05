//> using scala 3.3.6

import java.nio.file.{Files, Path}
import scala.io.Source
import scala.util.Using

def transform(n: Int, s:String): Option[Int] =
  val ArrowPattern = """(\d+)->(\d+)""".r
  val SingleDigit = """(\d)""".r
  val Multiplication = """\*(\d+)""".r
  val Division = """/(\d+)""".r

  s match {
    case SingleDigit(x) =>
      Some(n * 10 + x.toInt)

    case Multiplication(x) =>
      Some(n * x.toInt)

    case Division(x) =>
       Some(n / x.toInt)

    case ArrowPattern(a, b) =>
      Some(n.abs.toString.replaceAll(a, b).toInt)

    case "oct" =>
      Some(n.toOctalString.toInt)

    case "bksp" =>
      if n >= 10 then Some(n / 10)
      else Some(0)

    case _ =>
      None
  }

def findNum(a: String, b: String, c: String): Option[Set[Int]] =
  val start = 0
  val first = transform(start, a).getOrElse(0)
  val second = transform(first, b).getOrElse(0)
  val third = transform(second, c).getOrElse(0)
  Option(Set(first, second, third))

def part1(buttons: List[String]): Int =
  val nums = for
    a <- buttons
    b <- buttons
    c <- buttons
    num <- findNum(a, b, c)
  yield num
  nums.flatten.toSet.sum

def part2(buttons: List[String]): Int =
  def step(nums: Set[Int]): Set[Int] =
    for 
      n <- nums
      b <- buttons
    yield
      val num = transform(n, b).getOrElse(0)
      if num <= 9999 then num else 0
      
  def loop(nums: Set[Int]): Set[Int] =
    val nextNums = nums ++ step(nums)
    if nextNums.size == nums.size then nextNums else loop(nextNums)

  loop(Set(0)).sum

def readLines(path: Path): List[String] =
  require(Files.exists(path), s"File not found: $path")
  Using.resource(Source.fromFile(path.toFile, "UTF-8"))(_.getLines().mkString)
    .trim
    .split("\\s+")
    .map(_.stripPrefix("[").stripSuffix("]"))
    .toList

@main def run(): Unit =
  val buttons = readLines(Path.of("input.txt"))
  
  println(s"Part 1: ${part1(buttons)}")

  val t = System.nanoTime()
  println(s"Part 2: ${part2(buttons)}")
  val elapsedMs = (System.nanoTime() - t) / 1_000_000.0
  println(f"Part 2 done in: $elapsedMs%.3f ms")