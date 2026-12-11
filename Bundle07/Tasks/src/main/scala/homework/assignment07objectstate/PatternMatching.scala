package homework.assignment07objectstate

/** The object-oriented interpreter from the lecture (without inheritance), extended with pattern matching.
  *
  * Memory layout as in the lecture: `new` allocates a run of consecutive locations in the store,
  * the object header followed by one location per field. An object value is a reference to the header location.
  *
  * New compared to the lecture: `Match`, which selects a case based on the class of an object
  * and binds its fields to variables (like a `switch` on the class).
  */
object PatternMatching {

  sealed trait Expr
  case class Let(name: String, namedExpr: Expr, body: Expr) extends Expr
  case class Id(name: String)                               extends Expr
  case object This                                          extends Expr

  case class New(className: String, args: Expr*)                  extends Expr
  case class GetField(objExpr: Expr, fieldName: String)           extends Expr
  case class Call(objExpr: Expr, methodName: String, args: Expr*) extends Expr

  /** evaluates `scrutinee` to an object, then the body of the first case for the class of that object */
  case class Match(scrutinee: Expr, cases: Case*) extends Expr

  /** matches objects of class `className`, binds their fields (in the order of the class definition) to `fieldNames` */
  case class Case(className: String, fieldNames: List[String], body: Expr)

  case class Method(params: List[String], body: Expr)
  case class Class(fields: List[String], methods: Map[String, Method])

  type Location = Int
  type Env      = Map[String, Location]

  case class Ref(location: Location)         // an object value: points to the header
  case class ObjectHeader(className: String) // first location of an object

  /** there are no numbers: all values are objects */
  type Value   = Ref
  type Cell    = Value | ObjectHeader
  type Store   = Map[Location, Cell]
  type Classes = Map[String, Class]

  def nextLocation(store: Store): Location = store.keys.maxOption.getOrElse(-1) + 1

  /** allocates a run of consecutive locations, returns the first one */
  def allocate(cells: List[Cell], store: Store): (Location, Store) =
      val start = nextLocation(store)
      (start, store ++ cells.zipWithIndex.map((cell, i) => (start + i) -> cell))

  /** a single location */
  def allocate(value: Value, store: Store): (Location, Store) = allocate(List(value), store)

  /** reads a value, headers are not values */
  def read(store: Store, loc: Location): Value = store(loc) match
      case ObjectHeader(name) => sys.error(s"tried to read header $name as a value")
      case value: Value       => value

  def classOf(ref: Ref, store: Store): String = store(ref.location) match
      case ObjectHeader(name) => name
      case other              => sys.error(s"not an object: $other")

  def fieldsOf(className: String, classes: Classes): List[String] =
    classes(className).fields

  /** the location of a field of the object `ref` */
  def fieldLocation(ref: Ref, fieldName: String, store: Store, classes: Classes): Location =
      val className = classOf(ref, store)
      val fields    = fieldsOf(className, classes)
      // later fields shadow earlier ones (subclass fields shadow superclass fields), thus search from the end
      val index = fields.lastIndexOf(fieldName)
      if index < 0 then sys.error(s"no field $fieldName")
      // field i is at offset i + 1 from the header
      ref.location + 1 + index

  def lookupMethod(methodName: String, className: String, classes: Classes): Option[Method] =
    classes.get(className).flatMap(_.methods.get(methodName))

  /** evaluates all expressions from left to right */
  def interpAll(exprs: Seq[Expr], self: Ref, env: Env, store: Store, classes: Classes): (List[Value], Store) =
    exprs.foldLeft((List.empty[Value], store)) {
      case ((values, s), expr) =>
        val (v, s1) = interp(expr, self, env, s, classes)
        (values :+ v, s1)
    }

  def interp(expr: Expr, self: Ref, env: Env, store: Store, classes: Classes): (Value, Store) = {

    def interpRef(objExpr: Expr): (Ref, Store) = interp(objExpr, self, env, store, classes)

    expr match {
      case Let(name, namedExpr, body) =>
        val (v, s1)   = interp(namedExpr, self, env, store, classes)
        val (loc, s2) = allocate(v, s1)
        interp(body, self, env + (name -> loc), s2, classes)

      case Id(name) =>
        env.get(name) match
            case Some(loc) => (read(store, loc), store)
            case None      => sys.error(s"unbound identifier $name")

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

      // BEGIN MODIFICATION
      // HINT: allocate the bound field values like `Let` does
      case Match(scrutinee, cases*) =>
        val (ref, s1)     = interpRef(scrutinee)
        val className     = classOf(ref, s1)
        val matchedCase   = cases.find(_.className == className)
          .getOrElse(sys.error(s"no matching case for class $className"))
        val classFields   = fieldsOf(className, classes)
        if matchedCase.fieldNames.size != classFields.size then
          sys.error(s"$className has ${classFields.size} fields, but case expects ${matchedCase.fieldNames.size}")
        val fieldValues   = classFields.indices.map(i => read(s1, ref.location + 1 + i)).toList
        val (start, s2)   = allocate(fieldValues, s1)
        val boundBindings = matchedCase.fieldNames.zipWithIndex.map((name, i) => name -> (start + i))
        interp(matchedCase.body, self, env ++ boundBindings, s2, classes)
      // END MODIFICATION

    }
  }
}
