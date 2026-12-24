package homework.assignment08stores
11111
import interpreters.memory.GarbageCollection.*
import interpreters.memory.RootedEnv
import interpreters.memory.stores.VirtualMemoryStore
import munit.FunSuite

import scala.language.implicitConversions

class MovingMarkAndSweepTest extends FunSuite {

  given Conversion[String, Id]                       = id => Id(id)
  given Conversion[Int, Num]                         = n => Num(n)
  given Conversion[Map[String, Location], RootedEnv] = dict => RootedEnv(dict, dict.values.toSet)

  def interp2(
      expr: Expr,
      maxSize: Int = 100
  ): Value = {
    val (v, s) = interp(expr, MovingMarkAndSweep(maxSize, locationsInCell), classes)
    v
  }

  val classes: Classes = Map(
    "Pair" -> Class(
      List("fst", "snd"),
      Map("swap" -> Method(Nil, New("Pair", GetField(This, "snd"), GetField(This, "fst"))))
    ),
  )

  val garbage: Value = Num(-42)
  val v: Value       = Num(100)

  def emptyEnv: RootedEnv = RootedEnv.empty

  def emptyStack: List[RootedEnv] = emptyEnv :: Nil

  class StoreTester(maxSize: Int) {
    private var store: VirtualMemoryStore[Cell] = MovingMarkAndSweep(maxSize, locationsInCell)

    def addGarbage(): Unit =
      store = store.allocate(garbage, Set.empty)._2

    def addValue(value: Cell, stack: RootedEnv = RootedEnv.empty): Location = {
      val (location, st) = store.allocate(value, stack.roots)
      store = st
      location
    }

    def addObject(cells: Cell*): Location = {
      val (location, st) = store.allocate(cells.toList, Set.empty)
      store = st
      location
    }

    def runGC(stack: List[Map[String, Location]])(using loc: munit.Location): Unit = {
      store = store.gc(stack.flatMap(env => env.values).toSet)
      val used = store.memory.keySet
      assertEquals(used, Range(0, used.size).toSet, s"expected store to be compacted, but it uses $used")
    }

    def getStore: VirtualMemoryStore[Cell] = store

  }

  test("compacts on gc") {
    val st = new StoreTester(10)
    st.addGarbage()
    st.addGarbage()
    val vLoc = st.addValue(v)
    st.addGarbage()
    st.runGC(Map("x" -> vLoc) :: Nil)
    assertEquals(st.getStore.lookup(vLoc), v, s"GC does not compact ($vLoc, ${st.getStore.virtualMemory}")
  }

  test("updates references on gc") {
    val st = new StoreTester(10)
    st.addGarbage()
    val targetLoc = st.addValue(v)
    st.addGarbage()
    val boxLoc = st.addValue(Ref(targetLoc))
    st.runGC(Map("b" -> boxLoc) :: Nil)
    assertEquals(st.getStore.lookup(boxLoc), Ref(1))
    assertEquals(st.getStore.lookup(1), v)
  }

  test("updates object fields on gc") {
    val st = new StoreTester(10)
    st.addGarbage()
    st.addGarbage()
    val targetLoc = st.addValue(v)
    st.addGarbage()
    val objLoc = st.addObject(ObjectHeader("C", 2), Num(7), Ref(targetLoc))
    st.addGarbage()
    st.runGC(Map("o" -> objLoc) :: Nil)
    // fields are reachable via the header, and keep their (virtual) locations
    assertEquals(st.getStore.lookup(objLoc), ObjectHeader("C", 2))
    assertEquals(st.getStore.lookup(objLoc, 1), Num(7))
    assertEquals(st.getStore.lookup(objLoc, 2), Ref(2))
    assertEquals(st.getStore.lookup(2), v)
    assertEquals(st.getStore.memory.size, 4)
  }

  test("updates stack on gc") {
    val st = new StoreTester(10)
    st.addGarbage()
    st.addGarbage()
    val vLoc = st.addValue(v)
    st.addGarbage()
    val stack = Map("x" -> vLoc) :: Nil
    st.runGC(stack)
    assertEquals(st.getStore.lookup(vLoc), v)
  }

  test("sample from description works") {
    val st = new StoreTester(6)
    st.addValue(Num(23))
    st.addValue(Num(42))
    st.addValue(Ref(1))
    st.addValue(Ref(2))
    st.addValue(Num(-1))
    st.addValue(Ref(4))
    val stack = Map("b" -> 2, "f" -> 5) :: Nil
    st.runGC(stack)
    assertEquals(st.getStore.lookup(1), Num(42))
    assertEquals(st.getStore.lookup(2), Ref(1))
    assertEquals(st.getStore.lookup(4), Num(-1))
    assertEquals(st.getStore.lookup(5), Ref(4))
  }

  test("nextFreeAddr points at correct position after gc") {
    val st = new StoreTester(6)
    st.addValue(Num(23))
    st.addValue(Num(42))
    st.addValue(Ref(1))
    st.addValue(Ref(2))
    st.addValue(Num(-1))
    st.addValue(Ref(4))
    val stack = Map("b" -> 2, "f" -> 5) :: Nil
    st.runGC(stack)
    assertEquals(st.getStore.nextFreeLocation, Some(4))
  }

  test("does not erroneously reset object if position keeps the same") {
    val st = new StoreTester(6)
    st.addValue(Num(23))
    st.addValue(Ref(0))
    st.addValue(Ref(1))
    val stack = Map("b" -> 2) :: Nil
    st.runGC(stack)
    assertEquals(st.getStore.lookup(0), Num(23))
  }

  test("correctly compacts Let forward references") {
    val st = new StoreTester(6)
    st.addValue(Num(23))
    st.addValue(Ref(2))
    st.addValue(Num(42))
    val stack = Map("b" -> 1) :: Nil
    st.runGC(stack)
    assert(st.getStore.memory(0).isInstanceOf[Ref])
    assertEquals(st.getStore.memory(1), Num(42))
  }

  test("correctly updates forward references in store") {
    val st = new StoreTester(6)
    st.addGarbage()
    st.addValue(Ref(3))
    st.addGarbage()
    st.addValue(Num(42))
    val stack = Map("b" -> 1) :: Nil
    st.runGC(stack)
    assertEquals(st.getStore.memory(0), Ref(3))
    assertEquals(st.getStore.lookup(3), Num(42))
  }

  test("correctly updates forward references in stack") {
    val st = new StoreTester(6)
    st.addValue(Num(23))
    st.addValue(Ref(2))
    st.addValue(Num(42))
    val stack = Map("b" -> 1) :: Nil
    st.runGC(stack)
    assertEquals(stack, Map("b" -> 1) :: Nil)
    assertEquals(st.getStore.memory(0), Ref(2))
    assertEquals(st.getStore.lookup(2), Num(42))
  }

  test("no values are garbage collected or changed") {
    val st = new StoreTester(6)
    st.addValue(Num(23))
    st.addValue(Ref(0))
    st.addValue(Num(42))
    val stack = Map("b" -> 1, "n" -> 2) :: Nil
    st.runGC(stack)
    assertEquals(stack, Map("b" -> 1, "n" -> 2) :: Nil)
    assertEquals(st.getStore.lookup(0), Num(23))
    assertEquals(st.getStore.lookup(1), Ref(0))
    assertEquals(st.getStore.lookup(2), Num(42))
  }

  test("gc during allocate is handled correctly") {
    val st = new StoreTester(2)
    st.addGarbage()
    val numL = st.addValue(Num(999))
    val boxL = st.addValue(Ref(numL))
    // println(st.getStore)
    val box = st.getStore.lookup(boxL)
    assert(box.isInstanceOf[Ref])
    assertEquals(st.getStore.lookup(box.asInstanceOf[Ref].location), Num(999))
  }

  test("interp with gc") {
    // each swap allocates a new pair, the old ones become garbage
    val swaps = Call(Call(Call(Call(New("Pair", 1, New("Pair", 2, 3)), "swap"), "swap"), "swap"), "swap")
    assertEquals(interp2(GetField(GetField(swaps, "snd"), "fst"), 12), Num(2))
  }

  test("let bound objects survive gc") {
    assertEquals(
      interp2(Let("p", New("Pair", 4, 5), Add(GetField(Call("p", "swap"), "fst"), GetField("p", "fst"))), 10),
      Num(9)
    )
  }

  test("test6") {
    assertEquals(
      interp2(
        Let("b", 0, If0(Seqn(SetId("b", 5), "b"), 1, "b"))
      ),
      Num(5)
    )
  }

  test("test7") {
    assertEquals(interp2(Let("b", 4, Add("b", Seqn(SetId("b", 5), "b")))), Num(9))
  }
}
