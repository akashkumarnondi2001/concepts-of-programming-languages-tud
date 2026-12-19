package interpreters.oo
1
import interpreters.oo.ObjectOrientation.*
import interpreters.oo.ObjectOrientation.Basic
import interpreters.oo.ObjectOrientation.Basic.{Class, interp}

import java.nio.file.Path
import scala.language.implicitConversions

/** Runs the examples of the V07 slides and writes every [[PrintMemory]] snapshot as `<name>.json` into the given directory.
  *
  * {{{ sbt "runMain interpreters.oo.SlideMemoryViews ../../../Lehren/COPL/Slides/astroslides/src/memviews" }}}
  */
object SlideMemoryViews {

  given Conversion[String, Expr] = Id(_)
  given Conversion[Int, Expr]    = Num(_)

  val point = Map("Point" -> Class(List("x", "y"), Map()))
  val line  = point + ("Line" -> Class(List("start", "end"), Map()))
  val list  = Map(
    "Nil"  -> Class(List.empty, Map("length" -> Method(List.empty, 0))),
    "Cons" -> Class(
      List("head", "tail"),
      Map("length" -> Method(List.empty, Add(1, Call(GetField(This, "tail"), "length"))))
    )
  )

  val line68 = New("Line", New("Point", 1, 2), New("Point", 3, 4)) // allocates the line at location 6

  /** snapshots of the store after evaluating all expressions (from left to right), no variables.
    * The receiver is `Ref(6)`, thus `This` refers to the line allocated by `line68` (used instead of a variable to keep the layout).
    */
  val stores: List[(String, List[Expr], Map[String, Class])] = List(
    // V07 data structures: “Interpreter: construct”, the store after evaluating the arguments of the line
    ("construct-s1", List(New("Point", 1, 2), New("Point", 3, 4)), line),
    // V07 data structures: “Interpreter: construct / field access”
    ("construct-s2", List(New("Line", New("Point", 1, 2), New("Point", 3, 4))), line),
    // V07 data structures: “Interpreter: field update”, after evaluating the new value, and after the update
    ("setfield-s2", List(line68, New("Point", 5, 6)), line),
    ("setfield-s3", List(line68, SetField(This, "end", New("Point", 5, 6))), line),
    // V07 data structures: “Objects: method calls”, the receiver
    ("list", List(New("Cons", 1, New("Cons", 2, New("Nil")))), list),
  )

  /** the examples, kept in sync with the slides */
  val examples: List[(Expr, Map[String, Class])] = List(
    // V07 data structures: “Example”
    Let("p", New("Point", 1, 2), PrintMemory("point", Mult(GetField("p", "x"), GetField("p", "y")))) -> point,
    // V07 data structures: “Nested objects in memory” (by reference)
    Let("l", New("Line", New("Point", 1, 2), New("Point", 3, 4)), PrintMemory("line", "l")) -> line,
    // V07 data structures: “Copying an object”
    Let("p", New("Point", 1, 2), Let("q", "p", PrintMemory("copy", "q"))) -> point,
    // V07 data structures: “Sharing an object”, a line whose start and end are the same point
    Let("p", New("Point", 1, 2), Let("l", New("Line", "p", "p"), PrintMemory("shared", "l"))) -> line,
    // V07 data structures: “Mutating a shared object”, both ends of the line move
    Let(
      "p",
      New("Point", 1, 2),
      Let("l", New("Line", "p", "p"), PrintMemory("shared-moved", SetField("p", "x", 5)))
    ) -> line,
    // V07 data structures: “Replacing a field”, the line changes, the point does not
    Let(
      "p",
      New("Point", 1, 2),
      Let("l", New("Line", "p", "p"), PrintMemory("shared-replaced", SetField("l", "start", New("Point", 3, 4))))
    ) -> line,
  )

  def main(args: Array[String]): Unit = {
    MemoryView.writeTo(Path.of(args.headOption.getOrElse("memviews")))
    examples.foreach((expr, classes) => interp(expr, Ref(-1), Map(), Map(), classes))
    stores.foreach { (name, exprs, classes) =>
      val (_, store) = Basic.interpAll(exprs, Ref(6), Map(), Map(), classes)
      MemoryView.sink(MemoryView.of(name, Map(), store, Basic.labels(Map(), store, classes)))
    }
  }
}
