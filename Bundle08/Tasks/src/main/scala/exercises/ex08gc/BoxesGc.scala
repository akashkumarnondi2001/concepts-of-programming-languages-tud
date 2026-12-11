package exercises.ex08gc

import homework.assignment08stores.MovingMarkAndSweep
import interpreters.memory.GarbageCollection as G
import interpreters.memory.GarbageCollection.*
import interpreters.memory.RootedEnv
import interpreters.memory.stores.{MarkAndSweepStore, Store, VirtualMemoryStore}
import interpreters.oo.MemoryView

import java.nio.file.Path
import scala.language.implicitConversions

/** Exercise 8, Task 2: the program of the exercise sheet in the garbage collected language of the lecture.
  *
  * Runs the program, then collects garbage once with the non-moving mark & sweep store of the lecture,
  * and once with the moving store of homework 8 (`MovingMarkAndSweep`, compacts only once the homework is solved).
  * Shows (and optionally writes as JSON) the memory before and after each collection.
  *
  * {{{ sbt "runMain exercises.ex08gc.BoxesGc Sheets/Exercises/ex08-gc-refcount/memviews" }}}
  */
object BoxesGc {

  given Conversion[String, Expr] = Id(_)
  given Conversion[Int, Expr]    = Num(_)

  /** a box is an object with a single field */
  val classes: Classes = Map(
    "Box" -> Class(List("value"), Map())
  )

  /** the program of the exercise sheet; `rest` is evaluated in the scope of `res` */
  def program(rest: Expr): Expr =
    Let(
      "res",
      Let(
        "x1",
        New("Box", 10),
        Let(
          "x2",
          New("Box", "x1"),
          Let(
            "x3",
            New("Box", 11),
            Let(
              "x4",
              New("Box", "x3"),
              Let(
                "x5",
                New("Box", "x1"),
                Let(
                  "x6",
                  New("Box", "x4"),
                  Let(
                    "x7",
                    New("Box", "x6"),
                    New("Box", "x6")
                  )
                )
              )
            )
          )
        )
      ),
      rest
    )

  /** large enough that no collection happens while the program runs */
  val size = 40

  /** runs the program on `store`, then collects garbage explicitly with the roots at that point (only `res`) */
  def runWith(name: String, store: VirtualMemoryStore[Cell]): Unit =
      var captured: Option[(RootedEnv, Store[Cell])] = None
      G.inspect = (_, env, store, _) => captured = Some((env, store))
      G.interp(program(PrintMemory("gc", 0)), store, classes): Unit
      val (env, before) = captured.get
      val after         = before.gc(env.roots)
      // the store before the collection is the same for both stores
      if name == "nonmoving" then MemoryView.sink(G.snapshot("before", env, before, classes))
      MemoryView.sink(G.snapshot(s"$name-after", env, after, classes))

  def main(args: Array[String]): Unit =
      args.headOption.foreach(dir => MemoryView.writeTo(Path.of(dir)))
      runWith("nonmoving", MarkAndSweepStore(size, G.locationsInCell, alwaysGc = false))
      runWith("moving", MovingMarkAndSweep(size, G.locationsInCell))
}
