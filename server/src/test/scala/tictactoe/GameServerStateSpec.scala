package tictactoe

import tictactoe.InputMessage.{JoinGame, PlayMove}
import tictactoe.Models.{Coords, Game, Move, Player}
import tictactoe.OutputMessage.{MovePlayed, PlayerJoined}
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class GameServerStateSpec extends AnyWordSpec with Matchers {

  "GameServerState update" should {
    "send all current game moves from first to last to joining player" in {
      val existingMoves =
        List(Move(Player.O, Coords(1, 2), Coords(2, 1)), Move(Player.X, Coords(1, 1), Coords(2, 1)))
      val gs = GameServerState(
        Map("1" -> Game(playersInGame = Set.empty, activePlayer = Player.X, moves = existingMoves))
      )
      val (newGameState, msgs) = gs.update(JoinGame("1", Player.O))
      newGameState shouldBe gs
      msgs shouldBe List(
        PlayerJoined(Player.O),
        MovePlayed(Move(Player.X, Coords(1, 1), Coords(2, 1)), Some(Player.O)),
        MovePlayed(Move(Player.O, Coords(1, 2), Coords(2, 1)), Some(Player.O))
      )
    }

    "reject a move in a cell that is already taken" in {
      val firstMove = Move(Player.X, Coords(1, 1), Coords(2, 1))
      val gs = GameServerState(
        Map(
          "1" -> Game(
            playersInGame = Set(Player.X, Player.O),
            activePlayer = Player.O,
            moves = List(firstMove)
          )
        )
      )
      gs.update(PlayMove("1", firstMove.copy(player = Player.O))) shouldBe ((gs, Seq.empty))
    }
  }

}
