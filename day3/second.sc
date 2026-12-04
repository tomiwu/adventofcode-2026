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
  """|.#...
     |....#
     |.....
     |#....
     |...#.""".stripMargin -> 1,
  """|....#..
     |.......
     |#......
     |.......
     |......#
     |.......
     |..#....""".stripMargin -> 1,
  """|..#....
     |....#..
     |.#....#
     |...#...
     |#....#.
     |..#....
     |....#..""".stripMargin -> 6,
  """|#######
     |#######
     |#######
     |#######
     |#######
     |#######
     |#######""".stripMargin -> 196
)

def main(): Unit =
  given FileSystem = FileSystem()
  given Rotation = Rotation.Rotated
  val console = Console()

  for (grid, expected) <- examples do
    val count = countSquares(fromString(grid))
    assert(count == expected, s"expected $expected squares, got $count in\n$grid")

  console.println(s"squares: ${countSquares(fromFile("day3/input.txt"))}")

main()
