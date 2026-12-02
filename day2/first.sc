//> using file ../project.scala
//> using file ../common.scala
//> using file common.scala

import aoc.*
import aoc.day2.*

def finalPosition: Task[Position] = drive(program)

def main(): Unit =
  given fs: FileSystem = FileSystem()
  val console = Console()
  val road = Road("r", "o", "y", "g", "b", "v")

  val distance = finalPosition(using road)(using StringSource("obbvb")(parseProgram)).distance
  assert(distance == 16, s"obbvb: expected 16, got $distance")

  console.println(describe(using road)(finalPosition(using road)(using FileSource("day2/input.txt")(parseProgram))))

main()
