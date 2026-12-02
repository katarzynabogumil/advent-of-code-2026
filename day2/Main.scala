//> using scala 3.3.6

import java.nio.file.{Files, Paths}

type Distances = Map[(Char, Char), Int]

def getDistances(): Distances =
  val positions = "roygbv".zipWithIndex
  (for
    (a, posA) <- positions
    (b, posB) <- positions
  yield
    val dist = if posA >= posB then posB - posA + 6 else posB - posA
    (a, b) -> dist
  ).toMap

def part1(program: String, distances: Distances): Int =
  program
    .zip(program.tail)
    .map((prev, curr) => distances((prev, curr)))
    .sum

def maxNext(
    distances: Distances,
    from: Char,
    included: Set[Char]
): Option[(Char, Int)] =
  distances
    .collect { case ((src, to), dist) if src == from && included.contains(to) => (to, dist) }
    .maxByOption(_._2)

def part2(program: String, distances: Distances): Int =
  var counter = 0
  var currProgram = program
  var curr = program.head

  while currProgram.nonEmpty do
    val occurrences = currProgram.count(_ == curr)
    counter += (occurrences - 1) * 6
    currProgram = currProgram.filterNot(_ == curr)

    maxNext(distances, from = curr, included = currProgram.toSet) match
      case Some((dest, maxDist)) =>
        counter += maxDist
        curr = dest
      case None => ()

  counter

def readFile(path: String): String =
  val filePath = Paths.get(path)
  require(Files.exists(filePath), s"File not found: $path")
  Files.readString(filePath).trim

@main def run(): Unit =
  val start = 'r'
  val program = s"$start${readFile("input.txt")}"
  val distances = getDistances()
  println(s"Part 1: ${part1(program, distances)}")
  println(s"Part 2: ${part2(program, distances)}")