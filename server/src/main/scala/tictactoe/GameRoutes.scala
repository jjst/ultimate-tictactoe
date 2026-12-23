package tictactoe

import cats.effect.{Async, Ref}
import cats.effect.std.Queue
import cats.implicits._
import com.typesafe.scalalogging.LazyLogging
import tictactoe.GameServerState.{AlreadyExists, GameDoesNotExist, SlotTaken}
import tictactoe.InputMessage.{JoinGame, LeaveGame, PlayMove}
import tictactoe.Models._
import tictactoe.TextCodecs._
import fs2.concurrent.Topic
import fs2.{Pipe, Stream}
import org.http4s.dsl.Http4sDsl
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.websocket.WebSocketFrame
import org.http4s.websocket.WebSocketFrame.{Close, Text}
import org.http4s.{HttpRoutes, Response}

class GameRoutes[F[_]: Async](
    gameServerState: Ref[F, GameServerState],
    queue: Queue[F, InputMessage],
    topic: Topic[F, Delivery],
    ws: WebSocketBuilder2[F]
) extends Http4sDsl[F]
    with LazyLogging {

  val routes: HttpRoutes[F] =
    HttpRoutes.of[F] {
      // Lets the UI check that remote play is available
      case GET -> Root / "health" =>
        Ok()

      case PUT -> Root / "games" / gameId if isValidGameId(gameId) =>
        gameServerState.modify { state =>
          state.createGame(gameId) match {
            case Right(g)            => (g, Created())
            case Left(AlreadyExists) => (state, Conflict())
          }
        }.flatten
      // Bind a WebSocket connection for a user
      case GET -> Root / "games" / gameId / "ws" / p =>
        parsePlayer(p) match {
          case Some(player) =>
            gameServerState.get.flatMap { state =>
              state.joinGame(gameId, player) match {
                case Right(_)               => createGameWebsocket(gameId, player)
                case Left(GameDoesNotExist) => NotFound()
                case Left(SlotTaken)        => Conflict()
              }
            }
          case None =>
            NotFound()
        }
    }

  private def parsePlayer(str: String): Option[Player] =
    str.toLowerCase match {
      case "x" => Some(Player.X)
      case "o" => Some(Player.O)
      case _   => None
    }

  // Holds the slot only while the socket is open. A request that never becomes a
  // WebSocket must not take it. False if another connection got there first.
  private def holdSlot(gameId: GameId, player: Player): Stream[F, Boolean] =
    Stream.bracket(
      gameServerState.modify { state =>
        state.joinGame(gameId, player).fold(_ => (state, false), g => (g, true))
      }
    )(joined => queue.offer(LeaveGame(gameId, player)).whenA(joined))

  private def createGameWebsocket(gameId: GameId, player: Player): F[Response[F]] = {
    def play(incoming: Stream[F, WebSocketFrame]): Stream[F, WebSocketFrame] =
      Stream.resource(topic.subscribeAwait(1000)).flatMap { events =>
        // Subscribe before joining so the initial history cannot be lost.
        val input = incoming
          .takeWhile(!_.isInstanceOf[Close])
          .collect { case Text(text, _) =>
            tictactoe.Text.decode[Move](text.drop(1).trim)
          }
          .evalMap {
            case Right(move) if move.player == player => queue.offer(PlayMove(gameId, move))
            case _                                    => Async[F].delay(logger.warn("Invalid move"))
          }
          .drain

        val output = events
          .map(_.messageFor(gameId, player))
          .unNone
          .map(msg => Text(tictactoe.Text.encode(msg)))

        Stream.eval(queue.offer(JoinGame(gameId, player))).drain ++
          output.mergeHaltBoth(input)
      }

    val exchange: Pipe[F, WebSocketFrame, WebSocketFrame] = incoming =>
      holdSlot(gameId, player).flatMap {
        case true  => play(incoming)
        case false => Stream.empty
      }

    // Moves are about ten bytes long.
    ws.withMaxMessageSize(1024).build(exchange)
  }
}
