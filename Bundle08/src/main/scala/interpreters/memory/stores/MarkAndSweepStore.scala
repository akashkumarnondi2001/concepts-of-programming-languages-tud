package interpreters.memory.stores

object MarkAndSweepStore {

  def apply[V](maxSize: Int, locationsInCellFun: V => Set[Location], alwaysGc: Boolean = true): MarkAndSweepStore[V] =
    new MarkAndSweepStore(maxSize, Map.empty, Map.empty, 0, locationsInCellFun, alwaysGc)

  /** a store that already contains the given cells, virtual locations are the physical ones */
  def apply[V](maxSize: Int, memory: Map[Location, V], locationsInCell: V => Set[Location]): MarkAndSweepStore[V] =
    new MarkAndSweepStore(
      maxSize,
      memory,
      memory.keys.map(l => l -> l).toMap,
      memory.keys.maxOption.fold(0)(_ + 1),
      locationsInCell,
      true
    )
}

class MarkAndSweepStore[Cell](
    maxSizeParam: Int,
    memoryParam: Map[Location, Cell],
    virtualMemoryParam: Map[Location, Location],
    nextVirtualParam: Location,
    locationsInCell: Cell => Set[Location],
    alwaysCollectGarbage: Boolean,
) extends VirtualMemoryStore[Cell](
      maxSizeParam,
      memoryParam,
      virtualMemoryParam,
      nextVirtualParam,
      locationsInCell,
      alwaysCollectGarbage
    ) {

  override def withMemory(memory: Map[Location, Cell], virtual: Map[Location, Location], nextVirtual: Location)
      : MarkAndSweepStore[Cell] =
    new MarkAndSweepStore(maxSize, memory, virtual, nextVirtual, locationsInCell, alwaysCollectGarbage)

  override def gc(seed: Set[Location]): VirtualMemoryStore[Cell] =
      val marked = mark(seed)
      sweep(marked).compact()

  // Mark: returns all reachable physical locations, starting from the (virtual) roots
  def mark(roots: Set[Location]): Set[Location] = {
    def markInner(marked: Set[Location], next: Set[Location]): Set[Location] = {
      val newLocations = next.flatMap(locationsReachableFrom) `diff` marked
      if newLocations.isEmpty then marked
      else markInner(marked `union` newLocations, newLocations)
    }
    val seed = roots.map(translate)
    markInner(seed, seed)
  }

  // Sweep: remove all physical locations that are not marked, and the virtual locations that refer to them
  def sweep(marked: Set[Location]): MarkAndSweepStore[Cell] = {
    val sweptPhysical = memory.filter((p, _) => marked.contains(p))
    val sweptVirtual  = virtualMemory.filter((_, p) => marked.contains(p))
    withMemory(sweptPhysical, sweptVirtual, nextVirtual)
  }

  // implemented in an excercise
  def compact(): VirtualMemoryStore[Cell] = this
}
