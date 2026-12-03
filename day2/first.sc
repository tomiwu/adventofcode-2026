//> using file ../project.scala
//> using file ../common.scala
//> using file common.scala

import aoc.*
import aoc.day2.*

def finalPosition(source: Program^)(using Road): Position = drive(source.read())

def main(): Unit =
  given FileSystem = FileSystem()
  given Road = Road("r", "o", "y", "g", "b", "v")
  val console = Console()

  val distance = finalPosition(fromString("obbvb")).distance
  assert(distance == 16, s"obbvb: expected 16, got $distance")

  console.println(describe(finalPosition(fromFile("day2/input.txt"))))

main()
