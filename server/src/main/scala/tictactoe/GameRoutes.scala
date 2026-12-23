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
import org.http4s.headers.`Content-Type`
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.websocket.WebSocketFrame
import org.http4s.websocket.WebSocketFrame.{Close, Text}
import org.http4s.{HttpRoutes, MediaType, Response}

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

      // Read the current state and format some stats in HTML
      case GET -> Root / "metrics" =>
        val outputStream = Stream
          .eval(gameServerState.get)
          .map { state =>
            val gameCount = state.games.keys.size
            val games = state.games.map { case (gameId, game) => s"$gameId -> $game" }
            s"""
               |<html>
               |<title>Chat Server State</title>
               |<body>
               |<div>Games: ${gameCount}</div>
               |<ul>
               |${games.map("<li>" + _ + "</li>").mkString("\n")}
               |</ul>
               |</body>
               |</html>
              """.stripMargin
          }

        Ok(outputStream, `Content-Type`(MediaType.text.html))

      case PUT -> Root / "games" / gameId =>
        gameServerState.modify { state =>
          state.createGame(gameId) match {
            case Right(g)            => (g, Created())
            case Left(AlreadyExists) => (state, Conflict())
          }
        }.flatten
      case GET -> Root / "games" / gameId / "debug" =>
        val outputStream = Stream
          .eval(gameServerState.get)
          .map(state => s"""
               |<html>
               |<title>Game $gameId:</title>
               |<body>
               |<div>${state.games(gameId).toString}</div>
               |</body>
               |</html>
              """.stripMargin)

        Ok(outputStream, `Content-Type`(MediaType.text.html))
      // Bind a WebSocket connection for a user
      case GET -> Root / "games" / gameId / "ws" / p =>
        parsePlayer(p) match {
          case Some(player) =>
            gameServerState.modify { state =>
              state.joinGame(gameId, player) match {
                case Right(g)               => (g, createGameWebsocket(gameId, player))
                case Left(GameDoesNotExist) => (state, NotFound())
                case Left(SlotTaken)        => (state, Conflict())
              }
            }.flatten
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

  private def createGameWebsocket(gameId: GameId, player: Player): F[Response[F]] = {
    val exchange: Pipe[F, WebSocketFrame, WebSocketFrame] = incoming =>
      Stream.resource(topic.subscribeAwait(1000)).flatMap { events =>
        // Subscribe before joining so the initial history cannot be lost.
        val input = incoming
          .takeWhile(!_.isInstanceOf[Close])
          .collect { case Text(text, _) =>
            tictactoe.Text.decode[Move](text.drop(1).trim)
          }
          .evalMap {
            case Right(move) => queue.offer(PlayMove(gameId, move))
            case Left(_)     => Async[F].delay(logger.warn("Invalid move"))
          }
          .drain

        val output = events
          .map(_.messageFor(gameId, player))
          .unNone
          .map(msg => Text(tictactoe.Text.encode(msg)))

        Stream.eval(queue.offer(JoinGame(gameId, player))).drain ++
          output.mergeHaltBoth(input)
      }

    ws.withOnClose(queue.offer(LeaveGame(gameId, player))).build(exchange)
  }
}
