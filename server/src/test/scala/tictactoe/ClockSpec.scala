package tictactoe

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import tictactoe.InputMessage._
import tictactoe.Models._
import tictactoe.Models.Player._
import tictactoe.OutputMessage._

import scala.concurrent.duration._

class ClockSpec extends AnyWordSpec with Matchers {
  private val first = Move(X, Coords(1, 1), Coords(2, 2))
  private val second = Move(O, Coords(2, 2), Coords(1, 1))
  private val fresh = GameServerState(
    Map("room" -> Game.create(Some(ChessClock(TimeLimit(1.minute)))).copy(playersInGame = Set(X, O)))
  )

  private def after(inputs: (InputMessage, FiniteDuration)*): GameServerState =
    inputs.foldLeft(fresh) { case (state, (input, now)) => state.update(input, now)._1 }

  private def encoded(messages: Seq[OutputMessage]): List[String] =
    messages.map(Text.encode(_)(TextCodecs.outputMessageEncoder)).toList

  "The clock" should {
    "start after the first move, then charge the player whose turn it is" in {
      val (one, messages) = fresh.update(PlayMove("room", first), 1.hour)
      encoded(messages) shouldBe List("M X 1 1 2 2", "T 60000 60000 O")
      val (_, next) = one.update(PlayMove("room", second), 1.hour + 7.seconds)
      encoded(next) shouldBe List("M O 2 2 1 1", "T 60000 53000 X")
    }

    "give time back after each move but the first" in {
      val clock = ChessClock(TimeLimit(3.minutes, 2.seconds))
      val game = Game.create(Some(clock)).copy(playersInGame = Set(X, O))
      val (one, messages) = GameServerState(Map("room" -> game)).update(PlayMove("room", first), 1.second)
      encoded(messages) shouldBe List("M X 1 1 2 2", "T 180000 180000 O")
      val (_, next) = one.update(PlayMove("room", second), 6.seconds)
      encoded(next) shouldBe List("M O 2 2 1 1", "T 180000 177000 X")
    }

    "accept reasonable settings only" in {
      TimeLimit.parse("3-2") shouldBe Some(TimeLimit(3.minutes, 2.seconds))
      TimeLimit.parse("bullet") shouldBe Some(TimeLimit(1.minute))
      List("", "0-5", "61-0", "1-61", "1", "1--1", "999-0", "1-0-0").flatMap(TimeLimit.parse(_)) shouldBe Nil
    }

    "end the round once when a player runs out of time, and refuse later moves" in {
      val playing = after(PlayMove("room", first) -> 0.seconds)
      playing.outOfTime(59.seconds) shouldBe Nil
      playing.outOfTime(60.seconds) shouldBe List("room")
      // The move arrives before the regular check
      val (over, messages) = playing.update(PlayMove("room", second), 61.seconds)
      encoded(messages) shouldBe List("T 60000 0 -", "F 1 1 0")
      over.outOfTime(2.minutes) shouldBe Nil
      over.update(CheckClock("room"), 2.minutes) shouldBe ((over, Seq.empty))
    }

    "start again in full for a rematch" in {
      val over = after(
        PlayMove("room", first) -> 0.seconds,
        CheckClock("room") -> 61.seconds,
        RequestRematch("room", X, 1) -> 62.seconds
      )
      val (_, messages) = over.update(RequestRematch("room", O, 1), 63.seconds)
      encoded(messages) shouldBe List("R 2 O", "T 60000 60000 -")
    }

    "keep running for a player who leaves on their turn" in {
      val (left, messages) =
        after(PlayMove("room", first) -> 0.seconds).update(LeaveGame("room", O), 10.seconds)
      encoded(messages) shouldBe List("L O", "T 60000 50000 O")
      encoded(left.update(CheckClock("room"), 60.seconds)._2) shouldBe List("T 60000 0 -", "F 1 1 0")
    }

    "stop while the opponent is away, and tell the returning player the time" in {
      val left = after(PlayMove("room", first) -> 0.seconds, LeaveGame("room", X) -> 10.seconds)
      left.outOfTime(1.hour) shouldBe Nil
      val (_, messages) = left.joinGame("room", X).toOption.get.update(JoinGame("room", X), 1.hour)
      encoded(messages) shouldBe List("J X", "M X 1 1 2 2", "T 60000 50000 O", "S")
    }

    "tell a player who returns after the timeout who lost" in {
      val over = after(
        PlayMove("room", first) -> 0.seconds,
        LeaveGame("room", O) -> 10.seconds,
        CheckClock("room") -> 60.seconds
      )
      val (_, messages) = over.joinGame("room", O).toOption.get.update(JoinGame("room", O), 2.minutes)
      encoded(messages) shouldBe List("J O", "M X 1 1 2 2", "T 60000 0 -", "F 1 1 0", "S")
    }

    "be checked by the server while nobody plays" in {
      val test = for {
        games <- GameServer.create[IO]()
        _ <- games.createGame("a", Some(TimeLimit(50.millis)))
        connections = games.connect("a", X).both(games.connect("a", O))
        messages <- connections.use { case (x, o) =>
          val (cx, co) = (x.toOption.get, o.toOption.get)
          for {
            _ <- cx.play(first)
            _ <- games.checkClocks *> IO.sleep(100.millis) *> games.checkClocks *> games.checkClocks
            _ <- games.heartbeat
            received <- co.messages.takeWhile(_ != KeepAlive).compile.toList
          } yield received
        }
      } yield encoded(messages).takeRight(2) shouldBe List("T 50 0 -", "F 1 1 0")
      test.timeout(10.seconds).unsafeRunSync()
    }
  }
}
