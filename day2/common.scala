package aoc
package day2

case class Road(colours: String*):
  val size: Int = colours.size
  private val index: Map[String, Int] = colours.zipWithIndex.toMap
  def indexOf(colour: String): Int = index(colour)

case class Position(distance: Int, index: Int)

val forward: Road ?-> (Int, Int) -> Int = (from, to) =>
  val size = summon[Road].size
  val steps = (to - from + size) % size
  if steps == 0 then size else steps

val step: Road ?-> (Position, Int) -> Position = (pos, target) =>
  Position(pos.distance + forward(pos.index, target), target)

val drive: Road ?-> Seq[String] -> Position = program =>
  val road = summon[Road]
  program.map(road.indexOf).foldLeft(Position(0, 0))(step)

val parseProgram: Iterator[String]^ -> Seq[String] =
  _.mkString.trim.map(_.toString)

val describe: Road ?-> Position -> String = pos =>
  s"distance: ${pos.distance}"

type Program = Source[Seq[String]]

def fromString(input: String): Program = StringSource(input)(parseProgram)
def fromFile(path: String)(using fs: FileSystem): Program^{fs} = FileSource(path)(parseProgram)
