package eu.neverblink.yaml

/** Finds keys in an array with a hash table. If too many keys collide, it uses the sorted keys and
  * a binary search, so that lookups are also fast for keys that were chosen to collide.
  */
private[yaml] final class Keys private (table: Array[Int], sorted: Array[Int]) {

  /** Returns the index of `key` in `keys`, the array that this was made for, or -1. */
  def find(keys: Array[String], key: String): Int =
    if (table ne null) {
      val mask = table.length - 1
      var slot = Keys.slot(key, mask)
      while (table(slot) != 0) {
        val i = table(slot) - 1
        if (keys(i) == key) return i
        slot = (slot + 1) & mask
      }
      -1
    } else {
      var low = 0
      var high = sorted.length - 1
      while (low <= high) {
        val middle = (low + high) >>> 1
        val order = keys(sorted(middle)).compareTo(key)
        if (order == 0) return sorted(middle)
        if (order < 0) low = middle + 1 else high = middle - 1
      }
      -1
    }
}

private[yaml] object Keys {

  /** Up to this many keys, comparing with each one is faster. */
  final val Few = 8

  def apply(keys: Array[String]): Keys = {
    val table = new Array[Int](tableSize(keys.length))
    if (fill(keys, 0, keys.length, table, table.length) == TooSlow)
      new Keys(null, sort(keys, 0, keys.length))
    else new Keys(table, null)
  }

  /** Returned by [[fill]] if there are no duplicates. */
  final val Unique = -1

  /** Returned by [[fill]] if the hash codes of the keys are not of use. */
  final val TooSlow = -2

  /** Returns the size of the table for `n` keys, a power of two. */
  def tableSize(n: Int): Int = Integer.highestOneBit(math.max(n, 2) * 2 - 1) << 1

  /** Puts the keys from `from` to `until` into `table`, as their distance from `from` plus one.
    * Returns the index of a key that is there twice, or [[Unique]] or [[TooSlow]].
    */
  def fill(keys: Array[String], from: Int, until: Int, table: Array[Int], size: Int): Int = {
    val mask = size - 1
    // With good hash codes there are fewer steps than keys
    var steps = (until - from) * 4L + 64
    var i = from
    while (i < until) {
      val key = keys(i)
      var s = slot(key, mask)
      while (table(s) != 0) {
        if (keys(from + table(s) - 1) == key) return i
        steps -= 1
        if (steps < 0) return TooSlow
        s = (s + 1) & mask
      }
      table(s) = i - from + 1
      i += 1
    }
    Unique
  }

  /** Returns the distances of the keys from `from`, in the order of the keys. */
  def sort(keys: Array[String], from: Int, until: Int): Array[Int] = {
    val order = Array.tabulate[Integer](until - from)(i => i)
    java.util.Arrays.sort(
      order,
      (a: Integer, b: Integer) => {
        val byKey = keys(from + a).compareTo(keys(from + b))
        if (byKey != 0) byKey else a.compareTo(b)
      },
    )
    order.map(_.intValue)
  }

  private def slot(key: String, mask: Int): Int = {
    val hash = key.hashCode * 0x9e3779b9
    (hash ^ (hash >>> 16)) & mask
  }
}
