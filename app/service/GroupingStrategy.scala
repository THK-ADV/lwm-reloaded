package service

import java.util.UUID

import scala.util.Failure
import scala.util.Success
import scala.util.Try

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

  def of(count: Option[Int], min: Option[Int], max: Option[Int]): Try[GroupingStrategy] =
    (count, min, max) match {
      case (Some(n), None, None) if n > 0    => Success(Count(n))
      case (None, Some(a), Some(b)) if a < b => Success(Range(a, b))
      case _                                 =>
        Failure(new Throwable("grouping strategy should be either a positive count or min and max with min < max"))
    }
}
