package service

import java.util.UUID

sealed trait GroupingStrategy {

  import GroupingStrategy._

  def group(people: Vector[UUID]): List[Vector[UUID]] = {
    val size  = people.size
    val count = this match {
      case Count(n) =>
        require(0 < n && n <= size, s"can't divide $size people into $n groups")
        n
      case Range(min, max) =>
        require(min > 0, "a group needs at least one member")
        val n = size / min
        require(n > 0 && size <= n.toLong * max, s"can't divide $size people into groups of $min to $max")
        n
    }

    val base           = size / count
    val extra          = size % count
    def offset(i: Int) = i * base + math.min(i, extra)

    List.tabulate(count)(i => people.slice(offset(i), offset(i + 1)))
  }
}

object GroupingStrategy {

  case class Count(value: Int) extends GroupingStrategy

  case class Range(min: Int, max: Int) extends GroupingStrategy

}
