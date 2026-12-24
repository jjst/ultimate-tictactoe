package tictactoe

import tictactoe.Models.{Coords, Move, Player}

/** Rebuild the board from the room's at most 81 moves. A drawn board is closed but does not count towards
  * either player's winning line.
  */
private[tictactoe] object Board {
  sealed trait Result
  case class Won(player: Player) extends Result
  case object Draw extends Result

  private val indices = 1 to 3
  private val lines =
    indices.map(x => indices.map(y => Coords(x, y))) ++
      indices.map(y => indices.map(x => Coords(x, y))) ++
      Seq(indices.map(i => Coords(i, i)), indices.map(i => Coords(i, 4 - i)))

  private def result(cells: Map[Coords, Result]): Option[Result] =
    lines.iterator
      .flatMap { line =>
        cells.get(line.head).collect {
          case w: Won if line.tail.forall(c => cells.get(c).contains(w)) => w
        }
      }
      .nextOption()
      .orElse(Option.when(cells.size == 9)(Draw))
}

final private[tictactoe] class Board(moves: List[Move]) {
  import Board._
  private val closed = moves.groupBy(_.outerBoardCoords).flatMap { case (coords, marks) =>
    result(marks.map(m => m.innerBoardCoords -> Won(m.player)).toMap).map(coords -> _)
  }
  val outcome: Option[Result] = result(closed)

  def allows(move: Move): Boolean = {
    val target = moves.headOption.map(_.innerBoardCoords).filterNot(closed.contains)
    outcome.isEmpty && target.forall(_ == move.outerBoardCoords) &&
    !closed.contains(move.outerBoardCoords) &&
    !moves.exists(m =>
      m.outerBoardCoords == move.outerBoardCoords && m.innerBoardCoords == move.innerBoardCoords
    )
  }
}
