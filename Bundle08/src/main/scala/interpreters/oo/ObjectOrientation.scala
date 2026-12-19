package interpreters.oo
1
/** Objects with methods, encapsulation, and (optionally) inheritance.
  * Doing manual memory layout.
  *
  * The optional inheritance is implemented by having a common base interpreter with an abstract class type, which is then specialized by concrete implementations with or without inheritance. The interpreter is the same for both, only the helper methods to look up methods and fields change.
  */
object ObjectOrientation {

  sealed trait Expr
  case class Num(n: Int)                                    extends Expr
  case class Add(lhs: Expr, rhs: Expr)                      extends Expr
  case class Mult(lhs: Expr, rhs: Expr)                     extends Expr
  case class Let(name: String, namedExpr: Expr, body: Expr) extends Expr
  case class Id(name: String)                               extends Expr
  case object This                                          extends Expr

  case class New(className: String, args: Expr*)                         extends Expr
  case class GetField(objExpr: Expr, fieldName: String)                  extends Expr
  case class Call(objExpr: Expr, methodName: String, args: Expr*)        extends Expr
  case class SetField(objExpr: Expr, fieldName: String, valueExpr: Expr) extends Expr

  /** debugging: evaluates `body`, then shows the environment and the resulting store (see [[MemoryView]]) */
  case class PrintMemory(name: String, body: Expr) extends Expr

  case class Method(params: List[String], body: Expr)

  type Location = Int
  type Env      = Map[String, Location]

  case class Ref(location: Location)         // an object value: points to the header
  case class ObjectHeader(className: String) // first location of an object

  type Value = Num | Ref
  type Cell  = Value | ObjectHeader
  type Store = Map[Location, Cell]

  def nextLocation(store: Store): Location = store.keys.maxOption.getOrElse(-1) + 1

  /** allocates a run of consecutive locations, returns the first one */
  def allocate(cells: List[Cell], store: Store): (Location, Store) =
      val start = nextLocation(store)
      (start, store ++ cells.zipWithIndex.map((cell, i) => (start + i) -> cell))

  /** a single location */
  def allocate(value: Value, store: Store): (Location, Store) = allocate(List(value), store)

  /** reads a value, headers are not values */
  def read(store: Store, loc: Location): Value = store(loc) match {
    case ObjectHeader(name) => sys.error(s"tried to read header $name as a value")
    case value: Value       => value
  }

  def classOf(ref: Ref, store: Store): String = store(ref.location) match {
    case ObjectHeader(name) => name
    case other              => sys.error(s"not an object: $other")
  }

  trait Common {

    type Class
    type Classes = Map[String, Class]

    /** all fields of an object of the class, in memory order */
    def fieldsOf(className: String, classes: Classes): List[String]

    /** the method executed when `methodName` is called on an object of the class */
    def lookupMethod(methodName: String, className: String, classes: Classes): Option[Method]

    /** the location of a field of the object `ref` */
    def fieldLocation(ref: Ref, fieldName: String, store: Store, classes: Classes): Location =
        val className = classOf(ref, store)
        val fields    = fieldsOf(className, classes)
        // later fields shadow earlier ones (subclass fields shadow superclass fields), thus search from the end
        val index = fields.lastIndexOf(fieldName)
        if index < 0 then sys.error(s"no field $fieldName")
        // field i is at offset i + 1 from the header
        ref.location + 1 + index

    /** evaluates all expressions from left to right */
    def interpAll(exprs: Seq[Expr], self: Ref, env: Env, store: Store, classes: Classes): (List[Value], Store) =
      exprs.foldLeft((List.empty[Value], store)) {
        case ((values, s), expr) =>
          val (v, s1) = interp(expr, self, env, s, classes)
          (values :+ v, s1)
      }

    /** annotations for the memory view: variable names and field names */
    def labels(env: Env, store: Store, classes: Classes): Map[Location, String] =
        val fields = store.toList.flatMap {
          case (loc, ObjectHeader(className)) =>
            fieldsOf(className, classes).zipWithIndex.map((field, i) => (loc + 1 + i) -> field)
          case _ => Nil
        }
        fields.toMap ++ env.map(_.swap)

    def interp(expr: Expr, self: Ref, env: Env, store: Store, classes: Classes): (Value, Store) = {

      def binOp(lhs: Expr, rhs: Expr, op: (Int, Int) => Int): (Value, Store) =
          val (lv, s1) = interp(lhs, self, env, store, classes)
          val (rv, s2) = interp(rhs, self, env, s1, classes)
          (lv, rv) match {
            case (Num(m), Num(n)) => (Num(op(m, n)), s2)
            case other            => sys.error(s"can only do arithmetic on numbers, but got $other")
          }

      def interpRef(objExpr: Expr): (Ref, Store) = interp(objExpr, self, env, store, classes) match {
        case (ref: Ref, s1) => (ref, s1)
        case (other, _)     => sys.error(s"expected an object, but got $other")
      }

      expr match {
        case Num(n)                     => (Num(n), store)
        case Add(lhs, rhs)              => binOp(lhs, rhs, _ + _)
        case Mult(lhs, rhs)             => binOp(lhs, rhs, _ * _)
        case Let(name, namedExpr, body) =>
          val (v, s1)   = interp(namedExpr, self, env, store, classes)
          val (loc, s2) = allocate(v, s1)
          interp(body, self, env + (name -> loc), s2, classes)

        case Id(name) =>
          env.get(name) match {
            case Some(loc) => (read(store, loc), store)
            case None      => sys.error(s"unbound identifier $name")
          }

        // the receiver of the current method
        case This => (self, store)

        case New(className, args*) =>
          if !classes.contains(className) then sys.error(s"unknown class $className")
          val fields = fieldsOf(className, classes)
          if fields.size != args.size then sys.error(s"$className expects ${fields.size} arguments")
          val (values, s1) = interpAll(args, self, env, store, classes)
          val (loc, s2)    = allocate(ObjectHeader(className) :: values, s1)
          (Ref(loc), s2)

        case GetField(objExpr, fieldName) =>
          val (ref, s1) = interpRef(objExpr)
          val loc       = fieldLocation(ref, fieldName, s1, classes)
          (read(s1, loc), s1)

        case SetField(objExpr, fieldName, valueExpr) =>
          val (ref, s1) = interpRef(objExpr)
          val loc       = fieldLocation(ref, fieldName, s1, classes)
          val (v, s2)   = interp(valueExpr, self, env, s1, classes)
          (v, s2 + (loc -> v))

        case Call(objExpr, methodName, args*) =>
          val (receiver, s1) = interpRef(objExpr)
          val className      = classOf(receiver, s1)
          val method         = lookupMethod(methodName, className, classes)
            .getOrElse(sys.error(s"$className has no method $methodName"))
          val (argValues, s2) = interpAll(args, self, env, s1, classes)
          val (start, s3)     = allocate(argValues, s2)
          val methodEnv       = method.params.zipWithIndex.map((name, i) => name -> (start + i)).toMap
          // the receiver becomes self of the method body
          interp(method.body, receiver, methodEnv, s3, classes)

        case PrintMemory(name, body) =>
          val (v, s1) = interp(body, self, env, store, classes)
          MemoryView.sink(MemoryView.of(name, env, s1, labels(env, s1, classes)))
          (v, s1)
      }
    }
  }

  object Basic extends Common {

    case class Class(fields: List[String], methods: Map[String, Method])

    def fieldsOf(className: String, classes: Classes): List[String] =
      classes(className).fields

    def lookupMethod(methodName: String, className: String, classes: Classes): Option[Method] =
      classes.get(className).flatMap(_.methods.get(methodName))
  }

  object Inheritance extends Common {

    case class Class(fields: List[String], methods: Map[String, Method], superClass: String = "Object")

    /** fields of the superclass first, then the own fields;
      * thus a field of the superclass has the same offset in all subclasses
      */
    def fieldsOf(className: String, classes: Classes): List[String] =
      classes.get(className) match {
        case None      => Nil
        case Some(cls) => fieldsOf(cls.superClass, classes) ++ cls.fields
      }

    /** the first method found on the path from `className` to the root */
    def lookupMethod(methodName: String, className: String, classes: Classes): Option[Method] =
      classes.get(className).flatMap { cls =>
        cls.methods.get(methodName).orElse(lookupMethod(methodName, cls.superClass, classes))
      }
  }
}
