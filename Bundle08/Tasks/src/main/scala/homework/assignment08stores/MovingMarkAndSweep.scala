package homework.assignment08stores

import interpreters.memory.stores.{MarkAndSweepStore, VirtualMemoryStore}

type Location = Int

/* The mark & sweep GC of the lecture (MarkAndSweepStore), which calls compact() after the sweep.
 * The store is generic in its cells: the interpreter provides the function that finds the locations in a cell. */
object MovingMarkAndSweep {
  def apply[V](maxSize: Int, locationsInCell: V => Set[Location]): MovingMarkAndSweep[V] =
    new MovingMarkAndSweep(maxSize, Map.empty, Map.empty, 0, locationsInCell, false)
}

class MovingMarkAndSweep[Cell](
    maxSizeParam: Int,
    memoryParam: Map[Location, Cell],
    virtualMemoryParam: Map[Location, Location],
    nextVirtualParam: Location,
    locationsInCell: Cell => Set[Location],
    alwaysCollectGarbage: Boolean,
) extends MarkAndSweepStore[Cell](
      maxSizeParam,
      memoryParam,
      virtualMemoryParam,
      nextVirtualParam,
      locationsInCell,
      alwaysCollectGarbage
    ) {

  override def withMemory(memory: Map[Location, Cell], virtual: Map[Location, Location], nextVirtual: Location)
      : MovingMarkAndSweep[Cell] =
    new MovingMarkAndSweep(maxSize, memory, virtual, nextVirtual, locationsInCell, alwaysCollectGarbage)

  override def gc(seed: Set[Location]): VirtualMemoryStore[Cell] =
      val marked = mark(seed)
      sweep(marked).compact()

  // TASK1: update the function to actually do compaction!

  // BEGIN MODIFICATION
  override def compact(): VirtualMemoryStore[Cell] = {
    val sortedLive       = memory.toList.sortBy(_._1)
    val relocation       = sortedLive.zipWithIndex.map { case ((oldPhys, _), newPhys) => oldPhys -> newPhys }.toMap
    val newMemory        = sortedLive.zipWithIndex.map { case ((_, cell), newPhys) => newPhys -> cell }.toMap
    val newVirtualMemory = virtualMemory.view.mapValues(relocation).toMap
    withMemory(newMemory, newVirtualMemory, nextVirtual)
  }
  // END MODIFICATION

}