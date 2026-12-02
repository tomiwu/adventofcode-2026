//> using file ../project.scala
//> using file ../common.scala

import aoc.*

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

val parseNumbers: Iterator[String]^ -> Seq[Long] =
  _.flatMap(_.trim.split("\\s+")).filter(_.nonEmpty).map(_.toLong).toList

type Task[A] = Ordering ?=> Source[Seq[Long]]^ ?=> A

def top3: Task[Seq[Long]] = commonNumbers(summon[Source[Seq[Long]]].read())
def answer: Task[Long] = product(top3)

def main(): Unit =
  given fs: FileSystem = FileSystem()
  val console = Console()

  val example: Source[Seq[Long]] =
    StringSource("57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76")(parseNumbers)
  val real: Source[Seq[Long]]^{fs} = FileSource("day1/input.txt")(parseNumbers)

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
