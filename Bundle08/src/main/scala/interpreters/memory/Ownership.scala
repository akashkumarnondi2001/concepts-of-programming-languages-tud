package interpreters.memory
1
import interpreters.oo.MemoryView

/** The object language of [[interpreters.oo.ObjectOrientation]], with ownership:
  * variables and fields own their objects, the interpreter drops and copies them automatically.
  * Classes may customize this with the methods `destructor` and `copy`; reference counting is such a class ([[Lifecycle.Rc]]).
  * [[Manual]] turns the automatic parts off: objects only go away with `Dealloc`.
  *
  * The ownership rules:
  *  - drop: when a variable goes out of scope, or a field is overwritten, its old value is dropped.
  *  - copy: a value that already has an owner (read from a variable, `This`, or a field) is copied
  *    when it initializes a variable, an argument, or a field, or is the result of a scope (`owned = true`).
  *    Other values (results of `New`, `Call`, …) are temporaries without an owner, they are moved.
  */
object Ownership {

  sealed trait Expr
  case class Num(n: Int)                                                 extends Expr
  case class Add(lhs: Expr, rhs: Expr)                                   extends Expr
  case class Let(name: String, namedExpr: Expr, body: Expr)              extends Expr
  case class Id(name: String)                                            extends Expr
  case object This                                                       extends Expr
  case class If0(test: Expr, thenExpr: Expr, elseExpr: Expr)             extends Expr
  case class New(className: String, args: Expr*)                         extends Expr
  case class GetField(objExpr: Expr, fieldName: String)                  extends Expr
  case class SetField(objExpr: Expr, fieldName: String, valueExpr: Expr) extends Expr
  case class Call(objExpr: Expr, methodName: String, args: Expr*)        extends Expr
  case class Seqn(e1: Expr, e2: Expr)                                    extends Expr

  /** runs the destructor of the object (if any), then removes the object (header and fields) from the store */
  case class Dealloc(objExpr: Expr) extends Expr

  /** debugging: evaluates `body`, then shows the environment and the resulting store (see [[MemoryView]]) */
  case class PrintMemory(name: String, body: Expr) extends Expr

  case class Method(params: List[String], body: Expr)

  case class Class(fields: List[String], methods: Map[String, Method] = Map.empty)
  type Classes = Map[String, Class]

  type Env = Map[String, Location]

  case class Ref(location: Location)         // an object value: points to the header
  case class ObjectHeader(className: String) // first location of an object

  type Value = Num | Ref
  type Cell  = Value | ObjectHeader
  type Store = Map[Location, Cell]

  /** the first location followed by `size` free locations (first fit) */
  def nextLocation(size: Int, store: Store): Location =
    Iterator.from(0).find(start => Range(start, start + size).forall(loc => !store.contains(loc))).get

  /** allocates a run of consecutive locations, returns the first one */
  def allocate(cells: List[Cell], store: Store): (Location, Store) =
      val start     = nextLocation(cells.size, store)
      val locations = Range(start, start + cells.size)
      (start, store ++ locations.zip(cells))

  def allocate(value: Value, store: Store): (Location, Store) = allocate(List(value), store)

  /** reads a value, headers are not values */
  def read(store: Store, loc: Location): Value = store.get(loc) match {
    case Some(value: Value)       => value
    case Some(ObjectHeader(name)) => sys.error(s"tried to read header $name as a value")
    case None                     => sys.error(s"location $loc is not allocated")
  }

  def classOf(ref: Ref, store: Store): String = store.get(ref.location) match {
    case Some(ObjectHeader(name)) => name
    case Some(other)              => sys.error(s"not an object: $other")
    case None                     => sys.error(s"no object at location ${ref.location}")
  }

  trait Common {

    def fieldsOf(className: String, classes: Classes): List[String] = classes(className).fields

    def lookupMethod(methodName: String, className: String, classes: Classes): Option[Method] =
      classes.get(className) match {
        case None      => None
        case Some(cls) => cls.methods.get(methodName)
      }

    /** the values in the fields of an object */
    def fieldValues(ref: Ref, store: Store, classes: Classes): List[Value] =
      fieldsOf(classOf(ref, store), classes).map(field => read(store, fieldLocation(ref, field, store, classes)))

    /** runs the method `destructor` of an object (the object becomes self), by default drops all fields; then frees it */
    def dealloc(ref: Ref, store: Store, classes: Classes): Store =
        val s1 = lookupMethod("destructor", classOf(ref, store), classes) match {
          case Some(destructor) =>
            val (_, s1) = interp(destructor.body, ref, Map.empty, store, classes)
            s1
          // the default: drop all fields
          case None =>
            val fields = fieldValues(ref, store, classes)
            fields.foldLeft(store) { (currentStore, field) => drop(field, currentStore, classes) }
        }
        free(ref, s1, classes)

    /** variables and fields own their objects: when the owner goes away, the object is deallocated */
    def drop(value: Value, store: Store, classes: Classes): Store = value match {
      case Num(_)   => store
      case ref: Ref => dealloc(ref, store, classes)
    }

    /** runs the method `copy` of an object (the original becomes self), by default a new object with copies of all fields */
    def copy(value: Value, store: Store, classes: Classes): (Value, Store) = value match {
      case Num(_)   => (value, store)
      case ref: Ref =>
        val className = classOf(ref, store)
        lookupMethod("copy", className, classes) match {
          case Some(copyConstructor) => interp(copyConstructor.body, ref, Map.empty, store, classes)
          // the default: a new object with copies of all fields
          case None =>
            val fields       = fieldValues(ref, store, classes)
            val (copies, s1) = fields.foldLeft((List.empty[Value], store)) {
              case ((copiesSoFar, currentStore), field) =>
                val (copied, nextStore) = copy(field, currentStore, classes)
                (copiesSoFar :+ copied, nextStore)
            }
            val (loc, s2) = allocate(ObjectHeader(className) :: copies, s1)
            (Ref(loc), s2)
        }
    }

    /** removes the object (header and fields) from the store */
    def free(ref: Ref, store: Store, classes: Classes): Store =
        val size = sizeOf(ref, store, classes)
        store -- Range(ref.location, ref.location + size)

    def interp(expr: Expr, classes: Classes): (Value, Store) = interp(expr, Ref(-1), Map.empty, Map.empty, classes)

    /** the size of an object in the store: the header and one location per field */
    def sizeOf(ref: Ref, store: Store, classes: Classes): Int =
      1 + fieldsOf(classOf(ref, store), classes).size

    def fieldLocation(ref: Ref, fieldName: String, store: Store, classes: Classes): Location =
        val index = fieldsOf(classOf(ref, store), classes).indexOf(fieldName)
        if index < 0 then sys.error(s"no field $fieldName")
        ref.location + 1 + index

    /** the value already has an owner (it is read from a place): variables, `This`, and fields of such places
      * (a field of a temporary object is copied out before the temporary is dropped, see `GetField`)
      */
    def hasOwner(expr: Expr): Boolean = expr match {
      case Id(_) | This         => true
      case GetField(objExpr, _) => hasOwner(objExpr)
      case _                    => false
    }

    /** ends the scope of variables: frees their locations and drops their values */
    def endScope(locations: Iterable[Location], store: Store, classes: Classes): Store =
      locations.foldLeft(store) { (currentStore, loc) =>
        val value     = read(currentStore, loc)
        val withoutIt = currentStore - loc
        drop(value, withoutIt, classes)
      }

    /** annotations for the memory view: variable names and field names */
    def labels(env: Env, store: Store, classes: Classes): Map[Location, String] =
        val fields = store.toList.flatMap {
          case (loc, ObjectHeader(className)) =>
            fieldsOf(className, classes).zipWithIndex.map((field, i) => (loc + 1 + i) -> field)
          case _ => Nil
        }
        fields.toMap ++ env.map(_.swap)

    def snapshot(name: String, env: Env, store: Store, classes: Classes): MemoryView.Snapshot =
        val cells = store.view.mapValues {
          case Num(n)             => s"(num $n)"
          case Ref(loc)           => s"(ref $loc)"
          case ObjectHeader(name) => name
        }.toMap
        MemoryView.Snapshot(
          name,
          env,
          cells,
          store.collect { case (loc, ObjectHeader(_)) => loc }.toSet,
          labels(env, store, classes)
        )

    /** `self` is borrowed: it is owned by whoever called the method (or destructor, copy constructor).
      *
      * `owned`: the result initializes a place (`Let`, method or `New` argument, `SetField`) or is the result of a scope.
      * Then a value read from a place (owned by someone else) is copied; other values are temporaries and are moved.
      * Otherwise the value is only borrowed (receiver, `Dealloc`, test, operand) and never copied.
      */
    def interp(
        expr: Expr,
        self: Ref,
        env: Env,
        store: Store,
        classes: Classes,
        owned: Boolean = false
    ): (Value, Store) = {

      def interpRef(objExpr: Expr, store: Store = store): (Ref, Store) =
        interp(objExpr, self, env, store, classes) match {
          case (ref: Ref, s1) => (ref, s1)
          case (other, _)     => sys.error(s"expected an object, but got $other")
        }

      /** a temporary object (not from a place) is dropped after use */
      def dropTemporary(objExpr: Expr, ref: Ref, store: Store): Store =
        if hasOwner(objExpr) then store else drop(ref, store, classes)

      /** evaluates all expressions from left to right, each initializes a place */
      def interpAllOwned(exprs: Seq[Expr], store: Store = store): (List[Value], Store) =
        exprs.foldLeft((List.empty[Value], store)) {
          case ((valuesSoFar, currentStore), expr) =>
            val (value, nextStore) = interp(expr, self, env, currentStore, classes, owned = true)
            (valuesSoFar :+ value, nextStore)
        }

      if owned && hasOwner(expr) then
          // read from a place owned by someone else: copy
          val (v, s1) = interp(expr, self, env, store, classes)
          copy(v, s1, classes)
      else
          expr match {
            case Num(n) => (Num(n), store)

            case Add(lhs, rhs) =>
              val (lv, s1) = interp(lhs, self, env, store, classes)
              val (rv, s2) = interp(rhs, self, env, s1, classes)
              (lv, rv) match {
                case (Num(m), Num(n)) => (Num(m + n), s2)
                case other            => sys.error(s"can only add numbers, but got $other")
              }

            // a scope: its result is owned, the variable is dropped
            case Let(name, namedExpr, body) =>
              val (v, s1)      = interp(namedExpr, self, env, store, classes, owned = true)
              val (loc, s2)    = allocate(v, s1)
              val (result, s3) = interp(body, self, env + (name -> loc), s2, classes, owned = true)
              (result, endScope(List(loc), s3, classes))

            case Id(name) =>
              env.get(name) match {
                case Some(loc) => (read(store, loc), store)
                case None      => sys.error(s"unbound identifier $name")
              }

            case This => (self, store)

            // the result comes from a branch, which may be a place
            case If0(test, thenExpr, elseExpr) =>
              interp(test, self, env, store, classes) match {
                case (Num(0), s1) => interp(thenExpr, self, env, s1, classes, owned)
                case (Num(_), s1) => interp(elseExpr, self, env, s1, classes, owned)
                case (other, _)   => sys.error(s"can only test numbers, but got $other")
              }

            case New(className, args*) =>
              if !classes.contains(className) then sys.error(s"unknown class $className")
              val fields = fieldsOf(className, classes)
              if fields.size != args.size then sys.error(s"$className expects ${fields.size} arguments")
              val (values, s1) = interpAllOwned(args)
              val (loc, s2)    = allocate(ObjectHeader(className) :: values, s1)
              (Ref(loc), s2)

            case GetField(objExpr, fieldName) =>
              val (ref, s1) = interpRef(objExpr)
              val v         = read(s1, fieldLocation(ref, fieldName, s1, classes))
              if hasOwner(objExpr) then (v, s1)
              else
                  // the field dies with the temporary object: copy it out first
                  val (copied, s2) = copy(v, s1, classes)
                  (copied, drop(ref, s2, classes))

            // the old value of the field is dropped
            case SetField(objExpr, fieldName, valueExpr) =>
              val (ref, s1) = interpRef(objExpr)
              val (v, s2)   = interp(valueExpr, self, env, s1, classes, owned = true)
              val loc       = fieldLocation(ref, fieldName, s2, classes)
              val old       = read(s2, loc)
              val s3        = s2 + (loc -> v)
              // the field owns v, the result is 0
              (Num(0), dropTemporary(objExpr, ref, drop(old, s3, classes)))

            // a scope: the receiver is borrowed (it becomes self), the arguments are owned by the parameters, the result is owned
            case Call(objExpr, methodName, args*) =>
              val (receiver, s1) = interpRef(objExpr)
              val className      = classOf(receiver, s1)
              val method         = lookupMethod(methodName, className, classes)
                .getOrElse(sys.error(s"$className has no method $methodName"))
              if method.params.size != args.size then sys.error(s"$methodName expects ${method.params.size} arguments")
              val (argValues, s2) = interpAllOwned(args, s1)
              val (start, s3)     = allocate(argValues, s2)
              // the parameters are at consecutive locations, starting at start
              val params       = Range(start, start + method.params.size)
              val methodEnv    = method.params.zip(params).toMap
              val (result, s4) = interp(method.body, receiver, methodEnv, s3, classes, owned = true)
              (result, dropTemporary(objExpr, receiver, endScope(params, s4, classes)))

            // the value of e1 is not used: it is dropped (a copy, if e1 is a place); the result comes from e2
            case Seqn(e1, e2) =>
              val (v1, s1) = interp(e1, self, env, store, classes, owned = true)
              interp(e2, self, env, drop(v1, s1, classes), classes, owned)

            case Dealloc(objExpr) =>
              val (ref, s1) = interpRef(objExpr)
              (Num(0), dealloc(ref, s1, classes))

            case PrintMemory(name, body) =>
              val (v, s1) = interp(body, self, env, store, classes, owned)
              MemoryView.sink(snapshot(name, env, s1, classes))
              (v, s1)
          }
    }
  }

  /** This interpreter disables all the automatic memory management and only frees using explicit dealloc */
  object Manual extends Common {
    override def dealloc(ref: Ref, store: Store, classes: Classes): Store           = free(ref, store, classes)
    override def drop(value: Value, store: Store, classes: Classes): Store          = store
    override def copy(value: Value, store: Store, classes: Classes): (Value, Store) = (value, store)
  }

  /** ownership, as implemented by [[Common]], and reference counting as a class.
    *
    * Limitations:
    *  - the default copy and destructor assume the owners form a tree: a cycle of fields is copied and freed forever.
    *  - a variable must not be dangling at the end of its scope (its class cannot be read).
    */
  object Lifecycle extends Common {

    /** Reference counting as a class of the language.
      *
      * An `Rc` points to a shared `RcBox`, which holds the count and the value.
      * Copying an `Rc` (copy constructor) increments the count, deallocating it (destructor) decrements the count;
      * at 0 the box is deallocated, whose destructor deallocates the value.
      */
    object Rc {
      private val box: Expr = GetField(This, "box")

      val classes: Classes = Map(
        // the default destructor drops the value; copying the box shares it, the Rc does the counting
        "RcBox" -> Class(List("count", "value"), Map("copy" -> Method(List.empty, This))),
        "Rc"    -> Class(
          List("box"),
          Map(
            "destructor" -> Method(
              List.empty,
              Seqn(
                SetField(box, "count", Add(GetField(box, "count"), Num(-1))),
                If0(GetField(box, "count"), Dealloc(box), Num(0))
              )
            ),
            // the box is a field, thus copied, but the copy constructor of RcBox shares it
            "copy" -> Method(
              List.empty,
              Seqn(
                SetField(box, "count", Add(GetField(box, "count"), Num(1))),
                New("Rc", box)
              )
            )
          )
        )
      )

      /** a new Rc with count 1, the value moves into it */
      def apply(value: Expr): Expr = New("Rc", New("RcBox", Num(1), value))

      /** the value inside the Rc: a place (borrowed, not copied), thus it can be mutated */
      def get(rc: Expr): Expr = GetField(GetField(rc, "box"), "value")
    }
  }
}
