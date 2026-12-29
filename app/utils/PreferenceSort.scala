package utils

object PreferenceSort {

  type Pair[A] = (A, Set[A])

  /** Puts people next to each other who name each other. Those without preferences come last. */
  def sort[A](all: Iterable[Pair[A]]): Vector[A] = {
    val withPrefs    = all.filter(_._2.nonEmpty)
    val withoutPrefs = all.filter(_._2.isEmpty).map(_._1)

    @annotation.tailrec
    def go(acc: Vector[A], rem: List[(A, Set[A])]): Vector[A] =
      rem match {
        case (value, prefs) :: tail =>
          val (mutual, others) = tail.partition {
            case (other, otherPrefs) => prefs.contains(other) && otherPrefs.contains(value)
          }
          go(acc :+ value, mutual ++ others)
        case Nil => acc ++ withoutPrefs.toVector
      }

    go(Vector(), withPrefs.toList)
  }
}
