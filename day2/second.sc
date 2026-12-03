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

def longestDrive(source: Program^)(using Road): Position = drive(rearrange(source.read()))

def main(): Unit =
  given FileSystem = FileSystem()
  given Road = Road("r", "o", "y", "g", "b", "v")
  val console = Console()

  val examples = Seq(
    "rybryb" -> 32,
    "vrvbvg" -> 33,
    "groovyyoyo" -> 55,
    "roygbvroygbvroygbv" -> 103
  )
  for (program, expected) <- examples do
    val distance = longestDrive(fromString(program)).distance
    assert(distance == expected, s"$program: expected $expected, got $distance")

  console.println(describe(longestDrive(fromFile("day2/input.txt"))))

main()
