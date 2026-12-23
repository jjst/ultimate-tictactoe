package tictactoe

import tictactoe.Models.{Coords, Move, Player}
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class TextCodecsSpec extends AnyWordSpec with Matchers {

  import TextCodecs._
  "text codec" should {
    "reject malformed moves without throwing" in {
      Text.decode[Move]("Z 1 1 2 2") shouldBe Left(TextDecodeError)
      Text.decode[Move]("X 1 ? 2 2") shouldBe Left(TextDecodeError)
    }
    "encode and decode to same thing" in {
      val move = Move(Player.X, Coords(2, 1), Coords(0, 2))
      val encoded = Text.encode(move)
      val decoded = Text.decode(encoded)
      decoded shouldBe Right(move)
    }
  }
}
