package interpreters.memory.stores

/** The idea behind a virtual memory store is that some GC move values in the store around, to create contiguous regions of free memory.
  * Having such free regions is advantageous in a more realistic scenario for memory consumption and allocation performance.
  * We will still look at how such moving GCs work, even if there is no practical benefit in our implementation.
  *
  * In any case, a moving GC moves stored values from one location to another. However, this makes all existing references invalid.
  * The way we deal with this, is to provide a “virtual memory mapping” which provides the illusion of infinite locations.
  * Every allocation receives a new virtual location. This virtual location is then mapped to an actual location in the memory.
  * Only the first location of an allocated run (e.g., the header of an object) is in the virtual memory;
  * the other cells of the run (e.g., the fields) are accessed with an offset: `lookup(ref, offset)` reads `translate(ref) + offset`.
  *
  * The physical memory is a map from physical locations to values, with at most `maxSize` entries (as the other stores use maps).
  * Freeing a location removes it from both maps.
  *
  * Note that this implementation does not yet do any garbage collection at all (and no moving either), and is meant for subclasses to override the necessary methods.
  *
  * Also, be careful to always override the `withMemory` method, as otherwise returned copies will not have the correct type :(
  */
class VirtualMemoryStore[Cell](
    val maxSize: Int,
    val memory: Map[Location, Cell],
    val virtualMemory: Map[Location, Location],
    /** the next fresh virtual location; virtual locations are never reused, not even after they are freed */
    val nextVirtual: Location,
    locationsInCell: Cell => Set[Location],
    alwaysCollectGarbage: Boolean,
) extends Store[Cell] {

  override val remainingCapacity: Int = maxSize - memory.size

  def withMemory(
      memory: Map[Location, Cell],
      virtual: Map[Location, Location] = virtualMemory,
      nextVirtual: Location = nextVirtual
  )
      : VirtualMemoryStore[Cell] =
    new VirtualMemoryStore(maxSize, memory, virtual, nextVirtual, locationsInCell, alwaysCollectGarbage)

  override def translate(index: Location): Location =
    virtualMemory.getOrElse(index, sys.error(s"invalid location $index"))

  def lookup(index: Location, offset: Int = 0): Cell =
    memory.getOrElse(translate(index) + offset, sys.error(s"invalid lookup at $index + $offset"))

  def update(index: Location, v: Cell, offset: Int = 0): VirtualMemoryStore[Cell] =
      val physical = translate(index) + offset
      if !memory.contains(physical) then sys.error(s"invalid update at $index + $offset")
      withMemory(memory.updated(physical, v))

  def physical: Map[Location, Cell] = memory

  def contains(index: Location): Boolean = virtualMemory.contains(index)

  override def allocate(v: Cell, rootLocations: Set[Location]): (Location, VirtualMemoryStore[Cell]) =
    allocate(List(v), rootLocations)

  /** Allocates a run of physically consecutive locations (first fit), with one virtual location for the whole run.
    * Collects garbage first if there is no free run that is large enough (or always, if `alwaysCollectGarbage`).
    * Without a moving GC, free memory may be fragmented: enough free cells, but no run that is large enough.
    */
  def allocate(vs: List[Cell], rootLocations: Set[Location]): (Location, VirtualMemoryStore[Cell]) = {
    val store = gcIfFull(vs, rootLocations)
    store.freeRun(vs.size) match {
      case None        => sys.error(s"out of memory: no ${vs.size} consecutive free locations")
      case Some(start) =>
        // a fresh virtual location; equal to the physical one if possible (thus, without moving, virtual = physical)
        val first    = math.max(store.nextVirtual, start)
        val newStore = store.withMemory(
          memory = store.memory ++ vs.zipWithIndex.map((v, i) => (start + i) -> v),
          virtual = store.virtualMemory + (first -> start),
          nextVirtual = first + vs.size
        )
        (first, newStore)
    }
  }

  private def gcIfFull(vs: List[Cell], rootLocations: Set[Location]): VirtualMemoryStore[Cell] =
    if alwaysCollectGarbage || freeRun(vs.size).isEmpty then {
      val seed = rootLocations union vs.flatMap(locationsInCell).toSet
      gc(seed)
    } else {
      this
    }

  /** the first physical location followed by `size` free locations (first fit) */
  def freeRun(size: Int): Option[Location] =
    Range.inclusive(0, maxSize - size).find(start => Range(start, start + size).forall(loc => !memory.contains(loc)))

  /** physical locations directly reachable from the given physical location:
    * the references in the cell (translated), and the cells belonging to a header
    */
  def locationsReachableFrom(physical: Location): Set[Location] = {
    val cell = memory(physical)
    val run  = cell match {
      case header: Header => (physical + 1 to physical + header.size).toSet
      case _              => Set.empty
    }
    locationsInCell(cell).map(translate) union run
  }

  def nextFreeLocation: Option[Location] =
    Range(0, maxSize).find(loc => !memory.contains(loc))

  // does not collect garbage
  override def gc(seed: Set[Location]): VirtualMemoryStore[Cell] = this
}
