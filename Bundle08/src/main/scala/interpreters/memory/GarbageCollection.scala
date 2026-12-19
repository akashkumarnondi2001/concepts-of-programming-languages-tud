package interpreters.memory
1
import interpreters.memory.stores.{Header, Store}
import interpreters.oo.MemoryView

/** The object language of [[interpreters.oo.ObjectOrientation]] (with inheritance and assignment),
  * on a garbage collected [[Store]]. The roots are tracked by the [[RootedEnv]].
  */
object GarbageCollection {

  sealed trait Expr
  case class Num(n: Int)                                       extends Expr
  case class Add(lhs: Expr, rhs: Expr)                         extends Expr
  case class Mult(lhs: Expr, rhs: Expr)                        extends Expr
  case class Let(name: String, namedExpr: Expr, body: Expr)    extends Expr
  case class Id(name: String)                                  extends Expr
  case class If0(test: Expr, posBody: Expr, negBody: Expr)     extends Expr
  case class LetRec(name: String, namedExpr: Expr, body: Expr) extends Expr
  case class Seqn(e1: Expr, e2: Expr)                          extends Expr
  case class SetId(id: String, valueExpr: Expr)                extends Expr
  case object This                                             extends Expr

  case class New(className: String, args: Expr*)                         extends Expr
  case class GetField(objExpr: Expr, fieldName: String)                  extends Expr
  case class Call(objExpr: Expr, methodName: String, args: Expr*)        extends Expr
  case class SetField(objExpr: Expr, fieldName: String, valueExpr: Expr) extends Expr

  /** debugging: evaluates `body`, then passes the environment and the store to [[inspect]] */
  case class PrintMemory(name: String, body: Expr) extends Expr

  case class Method(params: List[String], body: Expr)
  case class Class(fields: List[String], methods: Map[String, Method], superClass: String = "Object")
  type Classes = Map[String, Class]

  /** an object value: points to the location of the object */
  case class Ref(location: Location)

  /** fields of the superclass first, then the own fields (as in [[interpreters.oo.ObjectOrientation.Inheritance]]) */
  def fieldsOf(className: String, classes: Classes): List[String] =
    classes.get(className) match {
      case None      => Nil
      case Some(cls) => fieldsOf(cls.superClass, classes) ++ cls.fields
    }

  /** the offset of a field from the header of the object `ref` */
  def fieldOffset(ref: Ref, fieldName: String, store: Store[Cell], classes: Classes): Location =
      val className = classOf(ref, store)
      val fields    = fieldsOf(className, classes)
      // later fields shadow earlier ones (subclass fields shadow superclass fields), thus search from the end
      val index = fields.lastIndexOf(fieldName)
      if index < 0 then sys.error(s"no field $fieldName")
      // field i is at offset i + 1 from the header
      1 + index

  /** the first method found on the path from `className` to the root */
  def lookupMethod(methodName: String, className: String, classes: Classes): Option[Method] =
    classes.get(className).flatMap { cls =>
      cls.methods.get(methodName).orElse(lookupMethod(methodName, cls.superClass, classes))
    }

  /** first location of an object, followed by `size` fields */
  case class ObjectHeader(className: String, size: Int) extends Header

  type Value = Num | Ref
  type Cell  = Value | ObjectHeader

  /** the fields of a header are found by the GC via [[Header]], thus headers themselves contain no locations */
  def locationsInCell(c: Cell): Set[Location] = c match {
    case Num(_)             => Set()
    case Ref(loc)           => Set(loc)
    case ObjectHeader(_, _) => Set()
  }

  def locationsInValues(values: Iterable[Value]): Set[Location] = values.flatMap(locationsInCell).toSet

  /** reads a value, headers are not values */
  def read(store: Store[Cell], loc: Location, offset: Int = 0): Value = store.lookup(loc, offset) match {
    case value: Value    => value
    case t: ObjectHeader => sys.error(s"tried to read header $t as a value")
  }

  /** allocates each value in its own location (e.g., the parameters of a call);
    * while allocating, the values not yet stored and the locations already allocated are roots, too
    */
  def allocateEach(values: List[Value], roots: Set[Location], store: Store[Cell]): (List[Location], Store[Cell]) =
      val valueRoots = roots ++ locationsInValues(values)
      values.foldLeft((List.empty[Location], store)) {
        case ((locs, s), v) =>
          val (loc, s1) = s.allocate(v, valueRoots ++ locs)
          (locs :+ loc, s1)
      }
  def classOf(ref: Ref, store: Store[Cell]): String = store.lookup(ref.location) match {
    case ObjectHeader(name, _) => name
    case other                 => sys.error(s"not an object: $other")
  }

  /** called by [[PrintMemory]]; by default prints the physical memory */
  var inspect: (String, RootedEnv, Store[Cell], Classes) => Unit =
    (name, env, store, classes) => println(MemoryView.text(snapshot(name, env, store, classes)))

  /** the physical memory as a [[MemoryView.Snapshot]]: the environment and the references show virtual locations */
  def snapshot(name: String, env: RootedEnv, store: Store[Cell], classes: Classes): MemoryView.Snapshot =
      val cells  = store.physical
      val fields = cells.toList.flatMap {
        case (loc, ObjectHeader(className, _)) =>
          fieldsOf(className, classes).zipWithIndex.map((field, i) => (loc + 1 + i) -> field)
        case _ => Nil
      }
      val shown = cells.view.mapValues {
        case Num(n)                => s"(num $n)"
        case Ref(loc)              => s"(ref $loc)"
        case ObjectHeader(name, _) => name
      }.toMap
      val headers   = cells.collect { case (loc, ObjectHeader(_, _)) => loc }.toSet
      val variables = env.dict.map((name, loc) => store.translate(loc) -> name)
      // the virtual locations of the variables and of all live cells, if any of them is not at the same physical location
      val virtual =
        (env.dict.values ++ cells.values.collect { case Ref(loc) => loc }).map(loc => loc -> store.translate(loc)).toMap
      MemoryView.Snapshot(
        name,
        env.dict,
        shown,
        headers,
        fields.toMap ++ variables,
        if virtual.forall(_ == _) then Map.empty else virtual
      )

  /** Top-level programs have no receiver; we pass an invalid reference, which is not a root. */
  def interp(expr: Expr, store: Store[Cell], classes: Classes): (Value, Store[Cell]) =
    interp(expr, Ref(-1), RootedEnv.empty, store, classes)

  /* In our interpreter, the stack of environments is only implicitly
   * available on the stack of the meta-language. To reify the call-
   * stack we need to make it explicit. We do so by constructing the
   * stack explicitly encoded in the `RootedEnv`.
   * The receiver `self` is always included in the roots of `env` (see `Call`).
   */
  def interp(
      expr: Expr,
      self: Ref,
      env: RootedEnv,
      store: Store[Cell],
      classes: Classes
  ): (Value, Store[Cell]) = {

    /** evaluates all expressions from left to right, already computed values are roots for the remaining ones */
    def interpAll(exprs: Seq[Expr], env: RootedEnv = env, store: Store[Cell] = store): (List[Value], Store[Cell]) =
      exprs.foldLeft((List.empty[Value], store)) {
        case ((values, s), expr) =>
          val (v, s1) = interp(expr, self, env.stacked(locationsInValues(values)), s, classes)
          (values :+ v, s1)
      }

    def binOp(lhs: Expr, rhs: Expr, op: (Int, Int) => Int): (Value, Store[Cell]) =
        val (values, s1) = interpAll(List(lhs, rhs))
        values match {
          case List(Num(m), Num(n)) => (Num(op(m, n)), s1)
          case other                => sys.error(s"can only do arithmetic on numbers, but got $other")
        }

    def interpRef(objExpr: Expr): (Ref, Store[Cell]) = interp(objExpr, self, env, store, classes) match {
      case (ref: Ref, s1) => (ref, s1)
      case (other, _)     => sys.error(s"expected an object, but got $other")
    }

    expr match {
      case Num(n)         => (Num(n), store)
      case Add(lhs, rhs)  => binOp(lhs, rhs, _ + _)
      case Mult(lhs, rhs) => binOp(lhs, rhs, _ * _)

      case Let(name, namedExpr, body) =>
        val (v, s1)   = interp(namedExpr, self, env, store, classes)
        val (loc, s2) = s1.allocate(v, env.roots)
        interp(body, self, env + (name -> loc), s2, classes)

      case Id(name) =>
        env.get(name) match {
          case Some(loc) => (read(store, loc), store)
          case None      => sys.error(s"unbound identifier $name")
        }

      case This => (self, store)

      case If0(testExpr, thenExpr, elseExpr) =>
        interp(testExpr, self, env, store, classes) match {
          case (Num(n), s1) =>
            if n == 0 then interp(thenExpr, self, env, s1, classes)
            else interp(elseExpr, self, env, s1, classes)
          case (other, _) => sys.error(s"can only test numbers, but got: $other")
        }

      case Seqn(e1, e2) =>
        val (_, s1) = interp(e1, self, env, store, classes)
        interp(e2, self, env, s1, classes)

      // the result of an assignment is the assigned value
      case SetId(name, valueExpr) =>
        val loc     = env.get(name).getOrElse(sys.error(s"unbound identifier $name"))
        val (v, s1) = interp(valueExpr, self, env, store, classes)
        (v, s1.update(loc, v))

      /** the location is allocated first, so the named expression can refer to it (e.g., store it in a field via `Id`) */
      case LetRec(name, namedExpr, body) =>
        val (loc, s1) = store.allocate(Num(0), env.roots)
        val extEnv    = env + (name -> loc)
        val (v, s2)   = interp(namedExpr, self, extEnv, s1, classes)
        interp(body, self, extEnv, s2.update(loc, v), classes)

      case New(className, args*) =>
        if !classes.contains(className) then sys.error(s"unknown class $className")
        val fields = fieldsOf(className, classes)
        if fields.size != args.size then sys.error(s"$className expects ${fields.size} arguments")
        val (values, s1) = interpAll(args)
        // the field values are part of the allocated run, allocate includes them in the roots
        val (loc, s2) = s1.allocate(ObjectHeader(className, values.size) :: values, env.roots)
        (Ref(loc), s2)

      case GetField(objExpr, fieldName) =>
        val (ref, s1) = interpRef(objExpr)
        val offset    = fieldOffset(ref, fieldName, s1, classes)
        (read(s1, ref.location, offset), s1)

      // the result of an assignment is the assigned value
      case SetField(objExpr, fieldName, valueExpr) =>
        val (ref, s1) = interpRef(objExpr)
        // the object is not necessarily in a variable, keep it alive while evaluating the value
        val (v, s2) = interp(valueExpr, self, env.stacked(Set(ref.location)), s1, classes)
        val offset  = fieldOffset(ref, fieldName, s2, classes)
        (v, s2.update(ref.location, v, offset))

      case PrintMemory(name, body) =>
        val (v, s1) = interp(body, self, env, store, classes)
        inspect(name, env, s1, classes)
        (v, s1)

      case Call(objExpr, methodName, args*) =>
        val (receiver, s1) = interpRef(objExpr)
        val className      = classOf(receiver, s1)
        val method         = lookupMethod(methodName, className, classes)
          .getOrElse(sys.error(s"$className has no method $methodName"))
        if method.params.size != args.size then sys.error(s"$methodName expects ${method.params.size} arguments")
        // the receiver must stay alive while evaluating and storing the arguments
        val callerEnv       = env.stacked(Set(receiver.location))
        val (argValues, s2) = interpAll(args, callerEnv, s1)
        val (paramLocs, s3) = allocateEach(argValues, callerEnv.roots, s2)
        val methodEnv       = callerEnv.replace(method.params.zip(paramLocs).toMap)
        // the receiver becomes self of the method body
        interp(method.body, receiver, methodEnv, s3, classes)
    }
  }
}
