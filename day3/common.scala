package aoc
package day3

case class Tree(x: Int, y: Int)

case class Square(corner: Tree, side: (Int, Int))

type Grid = Source[Set[Tree]]

val parseTrees: Iterator[String]^ -> Set[Tree] = lines =>
  lines.zipWithIndex.flatMap { (line, y) =>
    line.zipWithIndex.collect { case ('#', x) => Tree(x, y) }
  }.toSet

enum Rotation:
  case Upright, Rotated

val squares: Rotation ?-> Set[Tree] -> Seq[Square] = trees =>
  val rotation = summon[Rotation]
  for
    a <- trees.toSeq
    b <- trees.toSeq
    (dx, dy) = (b.x - a.x, b.y - a.y)
    if dx > 0 && dy >= 0
    if dy == 0 || rotation == Rotation.Rotated
    if trees(Tree(a.x - dy, a.y + dx)) && trees(Tree(b.x - dy, b.y + dx))
  yield Square(a, (dx, dy))

def fromString(input: String): Grid = StringSource(input)(parseTrees)
def fromFile(path: String)(using fs: FileSystem): Grid^{fs} = FileSource(path)(parseTrees)

def countSquares(source: Grid^)(using Rotation): Int = squares(source.read()).size
