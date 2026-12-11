package homework.assignment07objectstate

object Arrays {
  sealed trait Expr
  case class Num(n: Int)                                                  extends Expr
  case class Add(lhs: Expr, rhs: Expr)                                    extends Expr
  case class Let(name: String, namedExpr: Expr, body: Expr)               extends Expr
  case class Id(name: String)                                             extends Expr
  case class If0(test: Expr, posBody: Expr, negBody: Expr)                extends Expr
  case class Fun(param: String, body: Expr)                               extends Expr
  case class App(funExpr: Expr, argExpr: Expr)                            extends Expr
  case class Seqn(e1: Expr, e2: Expr)                                     extends Expr
  case class SetId(id: String, valueExpr: Expr)                           extends Expr
  case class NewArray(size: Expr)                                         extends Expr
  case class SetArrayIndex(arrayExpr: Expr, index: Expr, valueExpr: Expr) extends Expr
  case class GetArrayIndex(arrayExpr: Expr, index: Expr)                  extends Expr

  type Location = Int

  type Env = Map[String, Location]

  case class Closure(param: String, body: Expr, env: Env)

  // note, I do shadow the built in Array type here … that’s fine :-)
  /** an array value: points to the header of the array */
  case class Array(location: Location)

  /** first location of an array, followed by `size` elements (like the header of an object) */
  case class ArrayHeader(size: Int)

  type Value = Num | Closure | Array
  type Cell  = Value | ArrayHeader

  type Store = Map[Location, Cell]

  /** reads a value, headers are not values */
  def read(store: Store, loc: Location): Value = store(loc) match {
    case header: ArrayHeader => sys.error(s"tried to read header $header as a value")
    case v: Value            => v
  }

  /** the size of an array is stored in its header */
  def sizeOf(array: Array, store: Store): Int = store(array.location) match {
    case ArrayHeader(size) => size
    case other             => sys.error(s"not an array: $other")
  }

  def nextLocation(store: Store): Location = store.keys.maxOption.getOrElse(-1) + 1

  /** allocates a run of consecutive locations, returns the first one */
  def allocate(cells: List[Cell], store: Store): (Location, Store) =
      val start = nextLocation(store)
      (start, store ++ cells.zipWithIndex.map((cell, i) => (start + i) -> cell))

  /** a single location */
  def allocate(value: Value, store: Store): (Location, Store) = allocate(List(value), store)

  def interp(expr: Expr): (Value, Store) = interp(expr, Map.empty, Map.empty)

  def interp(
      expr: Expr,
      env: Env,
      store: Store
  ): (Value, Store) = expr match {

    case Num(n) => (Num(n), store)

    case Add(lhs, rhs) =>
      val (lv, s1) = interp(lhs, env, store)
      val (rv, s2) = interp(rhs, env, s1)
      (lv, rv) match {
        case (Num(m), Num(n)) => (Num(m + n), s2)
        case _                => sys.error(s"Can only do arithmetic with numbers, but got $lhs and $rhs")
      }

    case Let(boundId, namedExpr, boundBody) =>
      val (namedVal, s1) = interp(namedExpr, env, store)
      val (newLoc, s2)   = allocate(namedVal, s1)
      interp(boundBody, env + (boundId -> newLoc), s2)

    case Id(name) => (read(store, env(name)), store)

    case Fun(arg, body) => (Closure(arg, body, env), store)

    case If0(testExpr, thenExpr, elseExpr) =>
      val (testV, s1) = interp(testExpr, env, store)
      testV match {
        case Num(n) =>
          if n == 0 then interp(thenExpr, env, s1)
          else interp(elseExpr, env, s1)
        case _ => sys.error("can only test numbers, but got: " + testV)
      }

    case App(funExpr, argExpr) =>
      val (funV, funStore) = interp(funExpr, env, store)
      val (argV, argStore) = interp(argExpr, env, funStore)
      funV match {
        case Closure(fParam, fBody, fEnv) =>
          val (newLoc, s1) = allocate(argV, argStore)
          interp(fBody, fEnv + (fParam -> newLoc), s1)
        case _ => sys.error("can only apply functions, but got: " + funV)
      }

    case Seqn(e1, e2) =>
      val (_, s1) = interp(e1, env, store)
      interp(e2, env, s1)

    case SetId(id, valExpr) =>
      val (value, s1) = interp(valExpr, env, store)
      (value, s1 + (env(id) -> value))

    // BEGIN MODIFICATION
    case NewArray(sizeExpr) =>
      val (sizeV, s1) = interp(sizeExpr, env, store)
      sizeV match {
        case Num(size) =>
          if size > 0 then
            val cells        = ArrayHeader(size) :: List.fill(size)(Num(0))
            val (newLoc, s2) = allocate(cells, s1)
            (Array(newLoc), s2)
          else
            sys.error(s"Array size must be positive, but got: $size")
        case _ => sys.error(s"Array size was not a number, but got: $sizeV")
      }

    // interpretation order: 1. arrayExpr, 2. indexExpr, 3. valueExpr
    case SetArrayIndex(arrayExpr, indexExpr, valueExpr) =>
      val (arrayV, s1) = interp(arrayExpr, env, store)
      val (indexV, s2) = interp(indexExpr, env, s1)
      val (valueV, s3) = interp(valueExpr, env, s2)
      arrayV match {
        case array: Array =>
          indexV match {
            case Num(n) =>
              if n >= 0 && n < sizeOf(array, s3) then
                (valueV, s3 + ((array.location + 1 + n) -> valueV))
              else
                sys.error("Array index out of bounds: " + n)
            case _ => sys.error("Array index was not a number but: " + indexV)
          }
        case _ => sys.error("can only set in arrays, but got: " + arrayV)
      }
    // END MODIFICATION

    // interpretation order: 1. arrayExpr, 2. indexExpr
    case GetArrayIndex(arrayExpr, indexExpr) =>
      val (arrayV, s1) = interp(arrayExpr, env, store)
      val (index, s2)  = interp(indexExpr, env, s1)
      arrayV match {
        case array: Array =>
          index match {
            case Num(n) =>
              if n >= 0 && n < sizeOf(array, s2) then
                  (read(s2, array.location + 1 + n), s2)
              else
                  sys.error("Array index out of bounds: " + n)
            case _ => sys.error("Array index was not a number but: " + index)
          }
        case _ => sys.error("can only get from arrays, but got: " + arrayV)
      }
  }
}
