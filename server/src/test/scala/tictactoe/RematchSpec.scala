package tictactoe

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import tictactoe.InputMessage._
import tictactoe.OutputMessage._
import tictactoe.Models._
import tictactoe.Models.Player._

class RematchSpec extends AnyWordSpec with Matchers {
  private val both = Set[Player](X, O)
  private val coords = (for (i <- 1 to 3; j <- 1 to 3) yield Coords(i, j)).toList
  private val drawn = for {
    outer <- coords
    (inner, mark) <- coords.zip("XXOOOXXOX")
  } yield Move(if (mark == 'X') X else O, outer, inner)

  private def state(game: Game) = GameServerState(Map("room" -> game))
  private val finished = Game(both, O, drawn, round = 2, xWins = 1)

  "Rematches" should {
    "allow a draw without crediting either player or accepting more moves" in {
      val game = finished.copy(moves = drawn.tail, activePlayer = X)
      val (over, messages) = state(game).update(PlayMove("room", drawn.head))
      messages shouldBe List(MovePlayed(drawn.head), RoundFinished(2, 1, 0))
      over.update(RequestRematch("room", X, 2))._2 shouldBe List(RematchRequested(2, X))
    }

    "clear the request on leave and replay the score only to the returning player" in {
      val voted = state(finished).update(RequestRematch("room", X, 2))._1
      val left = voted.update(LeaveGame("room", O))._1
      left.games("room").requestedBy shouldBe None
      left.update(RequestRematch("room", X, 2)) shouldBe ((left, Seq.empty))
      val rejoined = left.joinGame("room", O).toOption.get
      val (_, events) = rejoined.update(JoinGame("room", O))
      events.filter(_.forPlayer(X)) shouldBe List(PlayerJoined(O), GameStarted)
      events(1) shouldBe RoundStarted(2, O, Some(O))
      events.takeRight(2) shouldBe List(RoundFinished(2, 1, 0, Some(O)), GameStarted)
      rejoined.update(RequestRematch("room", O, 2))._2 shouldBe List(RematchRequested(2, O))
    }

    "ignore early, repeated and stale requests" in {
      val fresh = state(Game.create().copy(playersInGame = both))
      fresh.update(RequestRematch("room", X, 1)) shouldBe ((fresh, Seq.empty))
      val waiting = state(finished).update(RequestRematch("room", O, 2))._1
      waiting.update(RequestRematch("room", O, 2)) shouldBe ((waiting, Seq.empty))
      waiting.update(RequestRematch("room", X, 1)) shouldBe ((waiting, Seq.empty))
    }

    "enforce the destination board and allow free play when the target is closed" in {
      val last = Move(X, Coords(1, 1), Coords(2, 2))
      val other = Move(O, Coords(3, 3), Coords(1, 1))
      new Board(List(last)).allows(other) shouldBe false
      val board = new Board(last :: drawn.filter(_.outerBoardCoords == Coords(2, 2)))
      board.allows(other) shouldBe true
      board.allows(other.copy(outerBoardCoords = Coords(2, 2))) shouldBe false
    }
  }
}
