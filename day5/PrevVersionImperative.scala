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

def findNumPart1(a: String, b: String, c: String): Option[Set[Int]] =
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
    num <- findNumPart1(a, b, c)
  yield num
  nums.flatten.toSet.sum

def part2(buttons: List[String]): Int =
  var prevNums: Set[Int] = Set()
  var nums = Set(0)

  while (nums.size != prevNums.size) do
    prevNums = nums
    nums = for 
      n <- nums
      b <- buttons
    yield
      val num = transform(n, b).getOrElse(0)
      if num <= 9999 then num else 0
      
    nums

  nums.sum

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
  println(s"Part 2: ${part2(buttons)}")