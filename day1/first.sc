//> using scala "3.10.1"
//> using options -experimental -language:experimental.captureChecking

import caps.SharedCapability

class FileSystem extends SharedCapability:
  def open(path: String): io.BufferedSource = io.Source.fromFile(path)

class Console extends SharedCapability:
  def println(x: Any): Unit = Predef.println(x)

enum Ordering(val sort:Byte):
  case Ascending extends Ordering(1)
  case Descending extends Ordering(-1)

val commonNumbers: Ordering ?-> Seq[Long] -> Seq[Long] = numbers =>
  val ordering = summon[Ordering]
  numbers
    .groupMapReduce(identity)(_ => 1)(_ + _)
    .toSeq
    .sortBy((n, count) => (ordering.sort * count, n))
    .take(3)
    .map(_._1)

val product: Seq[Long] -> Long = _.product

trait Source:
  def numbers(): Seq[Long]

class StringSource(input: String) extends Source:

  private val parseWords: String -> Seq[Long] = _.trim.split("\\s+").toSeq.map(_.toLong)
  def numbers(): Seq[Long] = parseWords(input)

class FileSource(path: String)(using val fs: FileSystem) extends Source:

  private def parseLines(lines: Iterator[String]^): Seq[Long] = lines.map(_.trim.toLong).toList

  private def withLines[T](path: String)(op: Iterator[String]^ => T)(using fs: FileSystem): T =
    val src = fs.open(path)
    try op(src.getLines())
    finally src.close()

  def numbers(): Seq[Long] = withLines(path)(parseLines)

type Task[A] = Ordering ?=> Source^ ?=> A

def top3: Task[Seq[Long]] = commonNumbers(summon[Source].numbers())
def answer: Task[Long] = product(top3)


def main(): Unit =
  given fs: FileSystem = FileSystem()
  val console = Console()

  val example: Source = StringSource("57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76")
  val real: Source^{fs} = FileSource("day1/input.txt")

  def task: Task[Unit] =
    console.println(s"Task: ${summon[Ordering].toString} top3:")
    console.println(top3.mkString(" "))
    console.println("product:")
    console.println(answer)

  task(using Ordering.Descending)(using example)
  task(using Ordering.Descending)(using real)

  task(using Ordering.Ascending)(using example)
  task(using Ordering.Ascending)(using real)

main()