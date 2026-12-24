package tictactoe

import cats.effect.{Async, Clock, Resource}
import cats.effect.std.AtomicCell
import cats.syntax.all._
import com.typesafe.scalalogging.LazyLogging
import fs2.Stream
import fs2.concurrent.Channel
import tictactoe.GameServerState.{CreateError, JoinError}
import tictactoe.InputMessage.{CheckClock, JoinGame, LeaveGame, PlayMove, RequestRematch}
import tictactoe.Models._

import scala.concurrent.duration._

/** The games and the connections of their players.
  *
  * Changes happen one at a time so players observe moves in order. That is only safe because no change ever
  * waits for a client: each connection has its own mailbox, and a client that lets it fill up is
  * disconnected. The UI then reconnects and receives the whole game again.
  */
class GameServer[F[_]: Async] private (
    state: AtomicCell[F, GameServer.State[F]],
    idleTimeout: FiniteDuration,
    maxGames: Int
) extends LazyLogging {
  import GameServer._

  def createGame(gameId: GameId, timePerPlayer: Option[FiniteDuration] = None): F[Either[CreateError, Unit]] =
    now.flatMap { time =>
      state.modify { s =>
        s.games.createGame(gameId, time, maxGames, timePerPlayer) match {
          case Right(games) => (s.copy(games = games), Right(()))
          case Left(error)  => (s, Left(error))
        }
      }
    }

  def canJoin(gameId: GameId, player: Player): F[Either[JoinError, Unit]] =
    state.get.map(_.games.joinGame(gameId, player).map(_ => ()))

  /** Holds the player's place until released. */
  def connect(gameId: GameId, player: Player): Resource[F, Either[JoinError, Connection[F]]] =
    Resource
      .make(
        Channel.bounded[F, OutputMessage](MailboxSize).flatMap { mailbox =>
          state.evalModify { s =>
            s.games.joinGame(gameId, player) match {
              case Left(error) => (s, error.asLeft[Mailbox[F]]).pure[F]
              case Right(games) =>
                val players = s.playersOf(gameId).updated(player, mailbox)
                val joined = State(games, s.connections.updated(gameId, players))
                update(joined, JoinGame(gameId, player)).map((_, mailbox.asRight[JoinError]))
            }
          }
        }
      )(_.traverse_ { mailbox =>
        mailbox.close *> state.evalUpdate(disconnect(_, gameId, player, mailbox))
      })
      .map(_.map { mailbox =>
        new Connection[F] {
          val messages: Stream[F, OutputMessage] = mailbox.stream
          def play(move: Move): F[Unit] = send(PlayMove(gameId, move))
          def requestRematch(round: Int): F[Unit] = send(RequestRematch(gameId, player, round))
          private def send(input: InputMessage): F[Unit] =
            state.evalUpdate { s =>
              if (s.isConnected(gameId, player, mailbox)) update(s, input)
              else s.pure[F]
            }
        }
      })

  def heartbeat: F[Unit] =
    state.evalUpdate { s =>
      s.connections.keys.toList.foldM(s)(deliver(_, _, OutputMessage.KeepAlive))
    }

  /** Ends the rounds of players who ran out of time. */
  def checkClocks: F[Unit] =
    now.flatMap { time =>
      state.get.map(_.games.outOfTime(time)).flatMap {
        _.traverse_(gameId => state.evalUpdate(update(_, CheckClock(gameId))))
      }
    }

  def removeIdleGames: F[Unit] =
    now.flatMap { time =>
      state.update(s => s.copy(games = s.games.removeEmptySince(time - idleTimeout)))
    }

  private def now: F[FiniteDuration] = Clock[F].monotonic

  private def update(s: State[F], input: InputMessage): F[State[F]] =
    now.flatMap { time =>
      val (games, messages) = s.games.update(input, time)
      messages.toList.foldM(s.copy(games = games))(deliver(_, input.gameId, _))
    }

  private def deliver(s: State[F], gameId: GameId, message: OutputMessage): F[State[F]] =
    s.playersOf(gameId).toList.filter { case (player, _) => message.forPlayer(player) }.foldM(s) {
      case (current, (player, mailbox)) =>
        mailbox.trySend(message).flatMap {
          case Right(true) => current.pure[F]
          case _ =>
            Async[F].delay(logger.warn(s"[game: $gameId] Player $player is too slow")) *>
              mailbox.close *> disconnect(current, gameId, player, mailbox)
        }
    }

  // Does nothing if the player's place has been freed, and maybe taken again, since.
  private def disconnect(
      s: State[F],
      gameId: GameId,
      player: Player,
      mailbox: Mailbox[F]
  ): F[State[F]] =
    if (!s.isConnected(gameId, player, mailbox)) s.pure[F]
    else
      now.flatMap { time =>
        val others = s.playersOf(gameId) - player
        val connections =
          if (others.isEmpty) s.connections - gameId else s.connections.updated(gameId, others)
        update(State(s.games, connections), LeaveGame(gameId, player)).map { left =>
          left.copy(games = left.games.touch(gameId, time))
        }
      }
}

object GameServer {
  private type Mailbox[F[_]] = Channel[F, OutputMessage]

  // A full game replays in fewer than 100 messages.
  private[tictactoe] val MailboxSize = 256

  trait Connection[F[_]] {
    def messages: Stream[F, OutputMessage]
    def play(move: Move): F[Unit]
    def requestRematch(round: Int): F[Unit]
  }

  private case class State[F[_]](
      games: GameServerState,
      connections: Map[GameId, Map[Player, Mailbox[F]]]
  ) {
    def playersOf(gameId: GameId): Map[Player, Mailbox[F]] =
      connections.getOrElse(gameId, Map.empty)
    def isConnected(gameId: GameId, player: Player, mailbox: Mailbox[F]): Boolean =
      playersOf(gameId).get(player).contains(mailbox)
  }

  /** @param idleTimeout how long to keep a game that nobody is connected to */
  def create[F[_]: Async](
      idleTimeout: FiniteDuration = 1.hour,
      maxGames: Int = 10000
  ): F[GameServer[F]] =
    AtomicCell[F]
      .of(State[F](GameServerState(Map.empty), Map.empty))
      .map(new GameServer(_, idleTimeout, maxGames))
}
