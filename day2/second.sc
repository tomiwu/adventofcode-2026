//> using file ../project.scala
//> using file ../common.scala
//> using file common.scala

import aoc.*
import aoc.day2.*

val rearrange: Road ?-> Seq[String] -> Seq[String] = program =>
  val road = summon[Road]
  def loop(at: Int, left: Map[String, Int], acc: List[String]): List[String] =
    if left.isEmpty then acc.reverse
    else
      val next = left.keys.maxBy(colour => forward(at, road.indexOf(colour)))
      loop(
        road.indexOf(next),
        left.updatedWith(next)(_.map(_ - 1).filter(_ > 0)),
        next :: acc
      )

  val coloursCount = program.groupMapReduce(identity)(_ => 1)(_ + _)
  loop(0, coloursCount, Nil)

def longestDrive: Task[Position] = drive(rearrange(program))

def main(): Unit =
  given fs: FileSystem = FileSystem()
  val console = Console()
  val road = Road("r", "o", "y", "g", "b", "v")

  val examples = Seq(
    "rybryb" -> 32,
    "vrvbvg" -> 33,
    "groovyyoyo" -> 55,
    "roygbvroygbvroygbv" -> 103
  )
  for (program, expected) <- examples do
    val distance = longestDrive(using road)(using
      StringSource(program)(parseProgram)
    ).distance
    assert(distance == expected, s"$program: expected $expected, got $distance")

  console.println(
    describe(using road)(
      longestDrive(using road)(using FileSource("day2/input.txt")(parseProgram))
    )
  )

main()
