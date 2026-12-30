package eu.neverblink.yaml

/** Finds keys in an array with a hash table. If too many keys collide, it uses a binary search on
  * the sorted keys instead. This limits the cost of lookups on malicious input.
  */
private[yaml] final class Keys private (table: Array[Int], sorted: Array[Int]) {

  /** Returns the index of `key` in `keys`, or -1 if it is absent. `keys` must be the array that was
    * given to `Keys.apply`.
    */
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

  /** The maximum number of keys for which comparing with each key is faster than a hash table. */
  final val Few = 8

  def apply(keys: Array[String]): Keys = {
    val table = new Array[Int](tableSize(keys.length))
    if (fill(keys, 0, keys.length, table, table.length) == TooSlow)
      new Keys(null, sort(keys, 0, keys.length))
    else new Keys(table, null)
  }

  /** Returned by [[fill]] if all keys are different. */
  final val Unique = -1

  /** Returned by [[fill]] if too many keys collide. */
  final val TooSlow = -2

  /** Returns the size of the table for `n` keys. It is a power of two. */
  def tableSize(n: Int): Int = Integer.highestOneBit(math.max(n, 2) * 2 - 1) << 1

  /** Fills `table` with the keys from `from` to `until`. An entry is the offset of the key from
    * `from`, plus one, and 0 is a free slot. Returns the index of a repeated key, [[Unique]] or
    * [[TooSlow]].
    */
  def fill(keys: Array[String], from: Int, until: Int, table: Array[Int], size: Int): Int = {
    val mask = size - 1
    // The work may only grow with the total length of the keys, also if they were chosen to collide
    var budget = 64L
    var i = from
    while (i < until) {
      val key = keys(i)
      budget += key.length + 4
      var s = slot(key, mask)
      while (table(s) != 0) {
        val other = keys(from + table(s) - 1)
        if (other.length != key.length) budget -= 1
        else {
          if (other == key) return i
          budget -= key.length + 1
        }
        if (budget < 0) return TooSlow
        s = (s + 1) & mask
      }
      table(s) = i - from + 1
      i += 1
    }
    Unique
  }

  /** Returns the offsets of the keys from `from`, sorted by key. */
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
