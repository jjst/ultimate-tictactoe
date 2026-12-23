package tictactoe

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import tictactoe.GameServer.Connection
import tictactoe.GameServerState._
import tictactoe.Models._
import tictactoe.OutputMessage._

import scala.concurrent.duration._

class GameServerSpec extends AnyWordSpec with Matchers {
  private val move = Move(Player.X, Coords(1, 1), Coords(2, 2))

  private def run[A](test: IO[A]): A = test.timeout(10.seconds).unsafeRunSync()

  private def join(games: GameServer[IO], id: GameId, player: Player) =
    games.connect(id, player).map(_.fold(e => fail(e.toString), identity))

  private def read(connection: Connection[IO], count: Int) =
    connection.messages.take(count.toLong).compile.toList

  "A game server" should {
    "keep games apart and replay moves only to the player who joins" in run {
      for {
        games <- GameServer.create[IO]()
        _ <- games.createGame("a") *> games.createGame("b")
        _ <- join(games, "a", Player.X).both(join(games, "b", Player.X)).use { case (ax, bx) =>
          for {
            _ <- join(games, "a", Player.O).use(_ => ax.play(move))
            _ <- join(games, "a", Player.O).use { ao =>
              read(ao, 3).map(
                _ shouldBe List(PlayerJoined(Player.O), MovePlayed(move, Some(Player.O)), GameStarted)
              )
            }
            fromA <- read(ax, 8)
            _ <- games.heartbeat
            fromB <- read(bx, 2)
          } yield {
            fromA shouldBe List(
              PlayerJoined(Player.X),
              PlayerJoined(Player.O),
              GameStarted,
              MovePlayed(move),
              PlayerLeft(Player.O),
              PlayerJoined(Player.O),
              GameStarted,
              PlayerLeft(Player.O)
            )
            fromB shouldBe List(PlayerJoined(Player.X), KeepAlive)
          }
        }
      } yield ()
    }

    "disconnect a client that stops reading, without holding up anyone else" in run {
      for {
        games <- GameServer.create[IO]()
        _ <- games.createGame("stalled") *> games.createGame("other")
        _ <- join(games, "stalled", Player.X).use { stalled =>
          for {
            _ <- join(games, "stalled", Player.O).use_.replicateA_(GameServer.MailboxSize)
            _ <- join(games, "other", Player.X).use(read(_, 1)).map(_ shouldBe List(PlayerJoined(Player.X)))
            // Its messages end, which closes the socket, and its place is free.
            _ <- stalled.messages.compile.drain
            _ <- join(games, "stalled", Player.X).use { again =>
              // The old connection can no longer play or free the place.
              join(games, "stalled", Player.O).use { _ =>
                stalled.play(move) *> read(again, 3)
                  .map(_ shouldBe List(PlayerJoined(Player.X), PlayerJoined(Player.O), GameStarted))
              }
            }
          } yield ()
        }
      } yield ()
    }

    "not free a place that a new connection has taken" in run {
      for {
        games <- GameServer.create[IO]()
        _ <- games.createGame("a")
        old <- join(games, "a", Player.X).allocated
        _ <- join(games, "a", Player.O).use_.replicateA_(GameServer.MailboxSize)
        _ <- join(games, "a", Player.X).use { _ =>
          old._2 *> games.canJoin("a", Player.X).map(_ shouldBe Left(SlotTaken))
        }
      } yield ()
    }

    "remove games only once nobody has been connected for a while" in run {
      for {
        games <- GameServer.create[IO](idleTimeout = 200.millis)
        _ <- games.createGame("a")
        _ <- games.removeIdleGames
        _ <- games.canJoin("a", Player.X).map(_ shouldBe Right(()))
        _ <- join(games, "a", Player.X).use { _ =>
          IO.sleep(300.millis) *> games.removeIdleGames *>
            games.canJoin("a", Player.O).map(_ shouldBe Right(()))
        }
        _ <- games.removeIdleGames
        _ <- games.canJoin("a", Player.X).map(_ shouldBe Right(()))
        _ <- IO.sleep(300.millis) *> games.removeIdleGames
        _ <- games.canJoin("a", Player.X).map(_ shouldBe Left(GameDoesNotExist))
      } yield ()
    }

    "limit the number of games" in run {
      for {
        games <- GameServer.create[IO](maxGames = 1)
        _ <- games.createGame("a").map(_ shouldBe Right(()))
        _ <- games.createGame("a").map(_ shouldBe Left(AlreadyExists))
        _ <- games.createGame("b").map(_ shouldBe Left(TooManyGames))
      } yield ()
    }
  }
}
