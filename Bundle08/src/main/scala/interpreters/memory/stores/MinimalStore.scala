package interpreters.memory.stores

/* Here is one implementation of the Store interface that does not
 * perform gc. It just runs out of memory once the store is full.
 */
case class MinimalStore[Cell](
    maxSize: Int,
    memory: Seq[Cell] = Seq(),
) extends Store[Cell] {

  override def remainingCapacity: Int = maxSize - memory.size

  def allocate(v: Cell): (Location, MinimalStore[Cell]) = allocate(List(v), Set.empty)

  def allocate(vs: List[Cell], rootLocations: Set[Location]): (Location, MinimalStore[Cell]) = {
    if memory.size + vs.size > maxSize then sys.error("out of memory")
    (memory.size, copy(memory = memory ++ vs))
  }

  def add(v: Cell): MinimalStore[Cell] = copy(memory = memory :+ v)

  def update(index: Location, v: Cell, offset: Int = 0): MinimalStore[Cell] =
    copy(memory = memory.updated(index + offset, v))

  def lookup(index: Location, offset: Int = 0): Cell = memory(index + offset)
  def physical: Map[Location, Cell]                  = memory.zipWithIndex.map(_.swap).toMap
  def contains(index: Location): Boolean             = memory.contains(index)
  override def gc(seed: Set[Location]): Store[Cell]  = this
}
