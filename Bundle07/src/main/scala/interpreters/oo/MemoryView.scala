package interpreters.oo

import interpreters.oo.ObjectOrientation.*

/** Renders a snapshot of environment and store, as triggered by [[ObjectOrientation.PrintMemory]]
  * (and by `interpreters.memory.ManualMemory.PrintMemory`).
  *
  * By default snapshots are printed as text tables. The slides set `sink` to write JSON files instead
  * (see [[SlideMemoryViews]] and `interpreters.memory.SlideMemoryViews`), rendered as the env/store tables of the slides.
  */
object MemoryView {

  /** a snapshot, independent of the interpreter: `cells` are the store cells shown as text,
    * `headers` the locations holding object headers, `labels` annotate store locations (variable names, field names),
    * `virtual` maps virtual to physical locations (only for stores with virtual memory, when they differ)
    */
  case class Snapshot(
      name: String,
      env: Map[String, Int],
      cells: Map[Int, String],
      headers: Set[Int],
      labels: Map[Int, String],
      virtual: Map[Int, Int] = Map.empty
  )

  /** where snapshots go; replace to collect them */
  var sink: Snapshot => Unit = snapshot => println(text(snapshot))

  /** sets `sink` to print each snapshot and write it as `<name>.json` into `dir` */
  def writeTo(dir: java.nio.file.Path): Unit =
      java.nio.file.Files.createDirectories(dir): Unit
      sink = snapshot =>
          val file = dir.resolve(s"${snapshot.name}.json")
          java.nio.file.Files.writeString(file, json(snapshot)): Unit
          println(text(snapshot))
          println(s"wrote $file")

  def show(cell: Cell): String = cell match {
    case Num(n)             => s"(num $n)"
    case Ref(loc)           => s"(ref $loc)"
    case ObjectHeader(name) => name
  }

  /** a snapshot of the store of [[ObjectOrientation]] */
  def of(name: String, env: Env, store: Store, labels: Map[Location, String]): Snapshot =
    Snapshot(
      name,
      env,
      store.view.mapValues(show).toMap,
      store.collect { case (loc, ObjectHeader(_)) => loc }.toSet,
      labels
    )

  def envRows(s: Snapshot): List[List[String]] =
    s.env.toList.sortBy(_._2).map((name, loc) => List(name, loc.toString))

  /** all locations from 0 to the largest used one, free locations (holes) are shown empty */
  def locations(s: Snapshot): List[Int] = Range.inclusive(0, s.cells.keys.maxOption.getOrElse(-1)).toList

  def storeRows(s: Snapshot): List[List[String]] =
    locations(s).map(loc => List(loc.toString, s.cells.getOrElse(loc, ""), s.labels.getOrElse(loc, "")))

  // ----- text -----

  def table(rows: List[List[String]]): String =
      val widths = rows.transpose.map(_.map(_.length).max)
      rows.map(_.zip(widths).map((c, w) => c.padTo(w, ' ')).mkString("| ", " | ", " |")).mkString("\n")

  def virtualRows(s: Snapshot): List[List[String]] =
    s.virtual.toList.sortBy(_._1).map((v, p) => List(v.toString, p.toString))

  def text(s: Snapshot): String =
      val virtual = if s.virtual.isEmpty then "" else s"\nvirtual -> physical:\n${table(virtualRows(s))}"
      s"--- ${s.name} ---\nenv:\n${table(envRows(s))}$virtual\nstore:\n${table(storeRows(s))}"

  // ----- json (rendered by the MemView component of the slides) -----

  private def str(s: String)               = "\"" + s.replace("\\", "\\\\").replace("\"", "\\\"") + "\""
  private def rows(rs: List[List[String]]) =
    rs.map(_.map(str).mkString("[", ", ", "]")).mkString("[\n    ", ",\n    ", "\n  ]")

  /** `headers`: indices of the store rows holding headers, highlighted on the slides */
  def json(s: Snapshot): String =
      val headers = locations(s).zipWithIndex.collect { case (loc, i) if s.headers.contains(loc) => i }
      s"""{
         |  "env": ${rows(envRows(s))},
         |  "store": ${rows(storeRows(s))},
         |  "headers": ${headers.mkString("[", ", ", "]")},
         |  "virtual": ${if s.virtual.isEmpty then "[]" else rows(virtualRows(s))}
         |}
         |""".stripMargin
}
