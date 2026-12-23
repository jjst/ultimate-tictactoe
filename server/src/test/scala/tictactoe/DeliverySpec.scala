package tictactoe

import tictactoe.Delivery._
import tictactoe.Models._
import tictactoe.OutputMessage._
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class DeliverySpec extends AnyWordSpec with Matchers {
  "A shared game topic" should {
    "isolate interleaved games, target move history and broadcast heartbeats" in {
      val move = Move(Player.X, Coords(0, 0), Coords(1, 2))
      val history = MovePlayed(move, Some(Player.O))
      val events = List(
        GameEvent("a", PlayerJoined(Player.O)),
        GameEvent("b", PlayerLeft(Player.X)),
        GameEvent("a", history),
        GameEvent("a", GameStarted),
        GameEvent("b", MovePlayed(move)),
        Heartbeat
      )

      events.flatMap(_.messageFor("a", Player.X)) shouldBe
        List(PlayerJoined(Player.O), GameStarted, KeepAlive)
      events.flatMap(_.messageFor("a", Player.O)) shouldBe
        List(PlayerJoined(Player.O), history, GameStarted, KeepAlive)
      events.flatMap(_.messageFor("b", Player.O)) shouldBe
        List(PlayerLeft(Player.X), MovePlayed(move), KeepAlive)
    }
  }
}
