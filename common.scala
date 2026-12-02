package aoc

import caps.SharedCapability

class FileSystem extends SharedCapability:
  def exists(path: String): Boolean = java.io.File(path).exists()

  def withLines[T](path: String)(op: Iterator[String]^ => T): T =
    val src = io.Source.fromFile(path)
    try op(src.getLines())
    finally src.close()

class Console extends SharedCapability:
  def println(x: Any): Unit = Predef.println(x)

trait Source[A]:
  def read(): A

class StringSource[A](input: String)(parse: Iterator[String]^ -> A) extends Source[A]:
  def read(): A = parse(input.linesIterator)

class FileSource[A](path: String)(parse: Iterator[String]^ -> A)(using val fs: FileSystem)
    extends Source[A]:
  def read(): A = fs.withLines(path)(parse)
