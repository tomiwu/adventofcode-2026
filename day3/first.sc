//> using file ../project.scala
//> using file ../common.scala
//> using file common.scala

import aoc.*
import aoc.day3.*

val examples = Seq(
  """|#...#
     |.....
     |.....
     |.....
     |#...#""".stripMargin -> 1,
  """|.#..#
     |.....
     |.....
     |.#..#
     |.....""".stripMargin -> 1,
  """|.....
     |.....
     |.##..
     |.##..
     |.....""".stripMargin -> 1,
  """|#.#.#
     |.....
     |#.#.#
     |.....
     |#.#.#""".stripMargin -> 5,
  """|#####
     |#####
     |#####
     |#####
     |#####""".stripMargin -> 30
)

def main(): Unit =
  given FileSystem = FileSystem()
  given Rotation = Rotation.Upright
  val console = Console()

  for (grid, expected) <- examples do
    val count = countSquares(fromString(grid))
    assert(count == expected, s"expected $expected squares, got $count in\n$grid")

  console.println(s"squares: ${countSquares(fromFile("day3/input.txt"))}")

main()
