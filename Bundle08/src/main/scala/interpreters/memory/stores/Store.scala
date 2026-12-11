package interpreters.memory.stores

/* To be able to experiment with different store and gc designs, we
 * create an interface for stores. The stack parameter in allocate is
 * needed during gc to determine the root nodes from which the
 * algorithms can start.
 */

/* The size of the allocated memory regions on the heap varies (objects
 * of different classes), hence one needs an algorithm to find a free
 * and large-enough spot on the heap. There are various algorithms and
 * heuristics (best-fit, worst-fit, first-fit, ...) for that purpose;
 * the VirtualMemoryStore uses first-fit.
 *
 * There are also various alternative gc designs. Mark-and-sweep is a
 * non-moving algorithm, where reachable heap objects are never moved.
 * In contrast to that, copying gc algorithms move the reachable
 * objects to a different portion of the heap. One of the oldest
 * algorithms is the semi-space garbage collector, in particular with
 * the implementation purpose.

     http://www.cs.umd.edu/class/fall2002/cmsc631/cheney/cheney.html

 * Topic for class discussion: What are the pros and cons of moving
 * vs. non-moving gc?
 *
 * It can be shown empirically that most unreachable objects become
 * unreachable while they are still young. Generational gc algorithms
 * take this empirical fact into account and divide the objects into
 * generations, whereby the (small) youngest generation of objects is
 * garbage-collected more frequently.
 *
 * A typical problem of the simple gc algorithms we discussed is the
 * stop-the-world phenomenon: All execution has to be stopped during a
 * gc cycle. This issue is addressed by incremental or concurrent
 * garbage collectors. Incremental garbage collectors typically reduce
 * the total throughput but increase responsiveness and real-time
 * behavior.
 *
 * A completely different approach to memory management is _reference
 * counting_. In reference counting, each object on the heap (in our
 * case, each box) maintains a counter which says how many pointers
 * currently point to that object. The counter is adjusted whenever a
 * pointer variable is assigned to this object (incremented), or from
 * this object to another object (decremented). When the counter is 0,
 * the object can be reclaimed.
 *
 * The obvious disadvantage of reference counting is that it cannot
 * detect cycles on the heap. Hence reference counting algorithm must
 * be augmented with some means to detect cycles.
 *
 * Topic for class discussion: What are the pros and cons of reference
 * counting vs. tracing garbage collectors such as mark-and-sweep or
 * semi-space?
 */

type Location = Int

/** A header is the first cell of a run of consecutive locations (e.g., an object).
  * The `size` cells following the header belong to it: they are reachable whenever the header is reachable.
  * This is how a GC finds the fields of an object, without values pointing to each field individually.
  */
trait Header {
  def size: Int
}

trait Store[Cell] {

  /** allocates a run of consecutive locations, returns the first one; may trigger garbage collection (at most once),
    * thus it requires the set of roots
    */
  def allocate(vs: List[Cell], rootLocations: Set[Location]): (Location, Store[Cell])
  def allocate(v: Cell, rootLocations: Set[Location]): (Location, Store[Cell]) = allocate(List(v), rootLocations)

  /** the cell at `offset` from an allocated location (e.g., a field of an object) */
  def lookup(index: Location, offset: Int = 0): Cell
  def update(index: Location, v: Cell, offset: Int = 0): Store[Cell]

  // for weak references and testing
  def contains(index: Location): Boolean

  /** the cells in physical memory, by physical location (for debugging and the slides) */
  def physical: Map[Location, Cell]

  /** the physical location of a (virtual) location */
  def translate(index: Location): Location = index

  // used for testing
  def remainingCapacity: Int
  def gc(seed: Set[Location]): Store[Cell]
}
