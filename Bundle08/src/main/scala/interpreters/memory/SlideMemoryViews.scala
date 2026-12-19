package interpreters.memory
1
import interpreters.oo.MemoryView

import java.nio.file.Path
import scala.language.implicitConversions

/** Runs the memory management examples of the V08 slides and writes every `PrintMemory` snapshot as `<name>.json` into the given directory.
  * The V07 examples are in [[interpreters.oo.SlideMemoryViews]].
  *
  * {{{ sbt "runMain interpreters.memory.SlideMemoryViews ../../../Lehren/COPL/Slides/astroslides/src/memviews" }}}
  */
object SlideMemoryViews {

  /** V08 memory management: examples of [[interpreters.memory.Ownership]] */
  object Manual {
    import interpreters.memory.Ownership as M
    import interpreters.memory.Ownership.{Dealloc, Let, New, Num, PrintMemory, Seqn}

    given Conversion[String, M.Expr] = M.Id(_)
    given Conversion[Int, M.Expr]    = M.Num(_)

    val point = Map("Point" -> M.Class(List("x", "y")))
    val line  = point + ("Line" -> M.Class(List("start", "end")))
    val rect  = point + ("Rect" -> M.Class(List("x", "y", "w", "h")))

    /** “What does this do?”, every point stays in the store; snapshot at the end */
    def whatDoesThisDo(n: Int): M.Expr =
        var v: M.Expr = PrintMemory(s"leak-$n", Num(17))
        for i <- 1 to n do v = Seqn(New("Point", i, i), v)
        v

    /** the same with dealloc; snapshot of the store when the last point (i = 1) is allocated */
    def withDealloc(n: Int): M.Expr =
        var v: M.Expr = Num(17)
        for i <- 1 to n do
            val point = if i == 1 then PrintMemory(s"dealloc-$n", New("Point", i, i)) else New("Point", i, i)
            v = Seqn(Dealloc(point), v)
        v

    val examples: List[(M.Expr, M.Classes)] = List(
      whatDoesThisDo(10) -> point,
      withDealloc(10)    -> point,
      // memory leak: dealloc is shallow, the points of the line are lost
      Let("l", New("Line", New("Point", 1, 2), New("Point", 3, 4)), PrintMemory("leak-shallow", Dealloc("l"))) -> line,
      // dangling pointer: q reuses the locations of p
      // snapshots after each step: dangling-1 (p allocated), dangling-2 (p deallocated), dangling (q allocated)
      Let(
        "p",
        New("Point", 1, 2),
        Seqn(
          PrintMemory("dangling-1", 0),
          Seqn(
            Dealloc("p"),
            Seqn(
              PrintMemory("dangling-2", 0),
              Let("q", New("Point", 3, 4), PrintMemory("dangling", M.GetField("p", "x")))
            )
          )
        )
      ) -> point,
      // double free: the second dealloc of p frees q, r reuses its locations
      // double free: q is an alias of p, both are deallocated; snapshots after each step, the second dealloc fails
      Let(
        "p",
        New("Point", 1, 2),
        Let(
          "q",
          "p",
          Seqn(
            PrintMemory("double-free-1", 0),
            Seqn(
              Dealloc("p"),
              PrintMemory("double-free-2", 0)
            )
          )
        )
      ) -> point,
      // fragmentation: two points are deallocated, the rectangle does not fit into their holes
      Let(
        "p",
        New("Point", 1, 2),
        Let(
          "a",
          New("Point", 3, 4),
          Let(
            "q",
            New("Point", 5, 6),
            Let(
              "b",
              New("Point", 7, 8),
              Seqn(
                Dealloc("a"),
                Seqn(
                  Dealloc("b"),
                  Seqn(
                    PrintMemory("fragmented-1", 0),
                    Let("r", New("Rect", 0, 0, 0, 0), PrintMemory("fragmented", 0))
                  )
                )
              )
            )
          )
        )
      ) -> rect,
    )

    def run(): Unit =
      examples.foreach((expr, classes) => M.Manual.interp(expr, classes))
  }

  /** V08 memory management: destructors and copy constructors with [[interpreters.memory.Ownership.Lifecycle]] */
  object Destructors {
    import interpreters.memory.Ownership as M
    import interpreters.memory.Ownership.{Dealloc, GetField, Let, New, Num, PrintMemory, Seqn, This}
    import interpreters.memory.Ownership.{Class, Classes, Method}

    given Conversion[String, M.Expr] = M.Id(_)
    given Conversion[Int, M.Expr]    = M.Num(_)

    val point: Classes          = Map("Point" -> Class(List("x", "y")))
    val lineDestructor: Classes = point + ("Line" -> Class(
      List("start", "end"),
      Map("destructor" -> Method(List.empty, Seqn(Dealloc(GetField(This, "start")), Dealloc(GetField(This, "end")))))
    ))
    val pointCopy: Classes = lineDestructor + ("Point" -> Class(
      List("x", "y"),
      Map("copy" -> Method(List.empty, New("Point", GetField(This, "x"), GetField(This, "y"))))
    ))

    val newLine: M.Expr = New("Line", New("Point", 1, 2), New("Point", 3, 4))

    /** s is a copy of l.start; snapshots inside the scope of s (-1) and after it (-2) */
    def copyExample(name: String): M.Expr =
      Let(
        "l",
        newLine,
        Seqn(
          Let("s", GetField("l", "start"), PrintMemory(s"$name-1", GetField("s", "x"))),
          Seqn(PrintMemory(s"$name-2", 0), GetField(GetField("l", "start"), "x"))
        )
      )

    val examples: List[(M.Expr, Classes)] = List(
      // the scope of p ends: the point is deallocated
      PrintMemory(
        "dtor-scope-2",
        Let("p", PrintMemory("dtor-scope-0", New("Point", 1, 2)), PrintMemory("dtor-scope-1", GetField("p", "x")))
      ) -> point,

      // the destructor of the line deallocates its points
      PrintMemory(
        "dtor-line-2",
        Let("l", newLine, PrintMemory("dtor-line-1", GetField(GetField("l", "end"), "y")))
      ) -> lineDestructor,
      // without a copy constructor, the end of the scope of s deallocates l.start (the last step crashes)
      copyExample("dtor-copy") -> lineDestructor,
      // with a copy constructor, s has its own point
      copyExample("dtor-copyctor") -> pointCopy,
      // returning a variable returns a copy: dtor-return-1 after the copy, dtor-return after the scope of p
      Let(
        "q",
        Let("p", New("Point", 1, 2), PrintMemory("dtor-return-1", "p")),
        PrintMemory("dtor-return", GetField("q", "x"))
      ) -> pointCopy,
    )

    val rc: Classes   = M.Lifecycle.Rc.classes ++ lineDestructor
    val node: Classes = M.Lifecycle.Rc.classes + ("Node" -> Class(
      List("next"),
      Map("destructor" -> Method(List.empty, M.SetField(This, "next", 0)))
    ))

    val rcExamples: List[(M.Expr, Classes)] = List(
      // p is shared by the two fields of the line, the result is (a copy of) l.start
      // snapshots: after p (rcc-1), after l (rcc-2), the result copied (rcc-3), after l (rcc-4), at the end (rcc-5)
      PrintMemory(
        "rcc-5",
        Let(
          "p",
          M.Lifecycle.Rc(New("Point", 1, 2)),
          Seqn(
            PrintMemory("rcc-1", 0),
            PrintMemory(
              "rcc-4",
              Let(
                "l",
                New("Line", "p", "p"),
                Seqn(PrintMemory("rcc-2", 0), PrintMemory("rcc-3", GetField("l", "start")))
              )
            )
          )
        )
      ) -> rc,
      // a cycle: snapshots after a (rc-cycle-1), after b (-2), after the SetField (-3), after the scope of b (-4), at the end (-5)
      PrintMemory(
        "rc-cycle-5",
        Let(
          "a",
          M.Lifecycle.Rc(New("Node", 0)),
          Seqn(
            PrintMemory("rc-cycle-1", 0),
            PrintMemory(
              "rc-cycle-4",
              Let(
                "b",
                M.Lifecycle.Rc(New("Node", "a")),
                Seqn(
                  PrintMemory("rc-cycle-2", 0),
                  Seqn(M.SetField(M.Lifecycle.Rc.get("a"), "next", "b"), PrintMemory("rc-cycle-3", 0))
                )
              )
            )
          )
        )
      ) -> node,
    )

    def run(): Unit =
      (examples ++ rcExamples).foreach { (expr, classes) =>
        try M.Lifecycle.interp(expr, classes)
        catch case e: RuntimeException => println(s"(expected) ${e.getMessage}")
      }
  }

  /** V08 memory management: mark & sweep, fragmentation, and moving with [[interpreters.memory.GarbageCollection]] */
  object Gc {
    import interpreters.memory.{GarbageCollection as G, RootedEnv}
    import interpreters.memory.GarbageCollection.{Let, New, PrintMemory}
    import interpreters.memory.stores.{MarkAndSweepStore, Store}
    import homework.assignment08stores.MovingMarkAndSweep

    given Conversion[String, G.Expr] = G.Id(_)
    given Conversion[Int, G.Expr]    = G.Num(_)

    val classes: G.Classes = Map(
      "Point" -> G.Class(List("x", "y"), Map()),
      "Node"  -> G.Class(List("left", "right"), Map()),
      "Rect"  -> G.Class(List("x", "y", "w", "h"), Map()),
    )

    /** 18 locations: a point shared by everyone, a live cycle a <-> b, a dead cycle c <-> d that refers to the point */
    def program(rest: G.Expr): G.Expr =
      Let(
        "p",
        New("Point", 1, 2),
        Let(
          "a",
          New("Node", "p", 0),
          G.Seqn(
            Let(
              "c",
              New("Node", "p", 0),
              G.Seqn(
                G.SetField("a", "right", New("Node", "a", "p")),
                G.SetField("c", "right", New("Node", "c", 0))
              )
            ),
            rest
          )
        )
      )

    val box: G.Expr = New("Rect", 0, 0, 0, 0)

    val size = 18

    def run(): Unit =
        val write = (s: MemoryView.Snapshot) => MemoryView.sink(s)
        // non-moving: capture the store before the gc, then mark and sweep by hand to show the steps
        var captured: Option[(RootedEnv, Store[G.Cell])] = None
        G.inspect = (_, env, store, _) => captured = Some((env, store))
        G.interp(
          program(PrintMemory("gc-before", 0)),
          MarkAndSweepStore(size, G.locationsInCell, alwaysGc = false),
          classes
        )
        val (env, store) = captured.get
        write(G.snapshot("gc-before", env, store, classes))
        val markAndSweep = store.asInstanceOf[MarkAndSweepStore[G.Cell]]
        val marked       = markAndSweep.mark(env.roots)
        println(s"marked: ${marked.toList.sorted}")
        write(G.snapshot("gc-swept", env, markAndSweep.sweep(marked), classes))
        // non-moving: 7 free locations after the gc, but no 5 consecutive ones
        try
            G.interp(program(box), MarkAndSweepStore(size, G.locationsInCell, alwaysGc = false), classes)
            sys.error("the rectangle should not fit")
        catch case e: RuntimeException => println(s"as expected: ${e.getMessage}")
            // moving: the gc compacts, the rectangle fits
        G.inspect = (name, env, store, classes) => write(G.snapshot(name, env, store, classes))
        G.interp(
          program(Let("r", box, PrintMemory("gc-moved", 0))),
          MovingMarkAndSweep(size, G.locationsInCell),
          classes
        ): Unit
  }

  def main(args: Array[String]): Unit = {
    MemoryView.writeTo(Path.of(args.headOption.getOrElse("memviews")))
    Manual.run()
    Destructors.run()
    Gc.run()
  }
}
