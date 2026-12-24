package tictactoe

import cats.effect.Async
import cats.syntax.all._
import fs2.{Pipe, Stream}
import org.http4s.dsl.Http4sDsl
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.websocket.WebSocketFrame
import org.http4s.websocket.WebSocketFrame.{Close, Text}
import org.http4s.{HttpRoutes, Request, Response}
import tictactoe.GameServerState.{AlreadyExists, GameDoesNotExist, SlotTaken, TooManyGames}
import tictactoe.Models._
import tictactoe.TextCodecs._

import scala.concurrent.duration._

class GameRoutes[F[_]: Async](
    games: GameServer[F],
    limits: VisitorLimits[F],
    ws: WebSocketBuilder2[F],
    pingEvery: FiniteDuration = 20.seconds
) extends Http4sDsl[F] {
  private object PaceParam extends OptionalQueryParamDecoderMatcher[String]("clock")

  // A game has at most 81 moves, shared by two players.
  private val MaxMessages = 500L

  val routes: HttpRoutes[F] =
    HttpRoutes.of[F] {
      // Lets the UI check that remote play is available
      case GET -> Root / "health" =>
        Ok()

      case request @ PUT -> Root / "games" / gameId :? PaceParam(pace) if isValidGameId(gameId) =>
        val timePerPlayer = pace.flatMap(ChessClock.paces.get)
        if (pace.nonEmpty && timePerPlayer.isEmpty) BadRequest()
        else createGame(request, gameId, timePerPlayer)
      // Bind a WebSocket connection for a user
      case request @ GET -> Root / "games" / gameId / "ws" / p =>
        parsePlayer(p) match {
          case Some(player) =>
            games.canJoin(gameId, player).flatMap {
              case Right(_) =>
                val visitor = limits.visitor(request)
                limits
                  .canConnect(visitor)
                  .ifM(createGameWebsocket(gameId, player, visitor), TooManyRequests())
              case Left(GameDoesNotExist) => NotFound()
              case Left(SlotTaken)        => Conflict()
            }
          case None =>
            NotFound()
        }
    }

  private def createGame(
      request: Request[F],
      gameId: GameId,
      timePerPlayer: Option[FiniteDuration]
  ): F[Response[F]] =
    limits
      .allowNewGame(limits.visitor(request))
      .ifM(
        games.createGame(gameId, timePerPlayer).flatMap {
          case Right(_)            => Created()
          case Left(AlreadyExists) => Conflict()
          case Left(TooManyGames)  => ServiceUnavailable()
        },
        TooManyRequests()
      )

  private def parsePlayer(str: String): Option[Player] =
    str.toLowerCase match {
      case "x" => Some(Player.X)
      case "o" => Some(Player.O)
      case _   => None
    }

  private def createGameWebsocket(gameId: GameId, player: Player, visitor: String): F[Response[F]] = {
    // Join only once the socket is open: a request that never becomes a WebSocket
    // must not take the player's place.
    def play(incoming: Stream[F, WebSocketFrame]): Stream[F, WebSocketFrame] =
      Stream.resource(games.connect(gameId, player)).flatMap {
        // Another connection got there first
        case Left(_) => Stream.empty
        case Right(connection) =>
          val input = incoming
            .takeWhile(!_.isInstanceOf[Close])
            .collect { case Text(text, _) => text }
            .evalMap {
              case text if text.startsWith("M ") =>
                tictactoe.Text.decode[Move](text.drop(2)) match {
                  case Right(move) if move.player == player => connection.play(move).as(true)
                  case _                                    => false.pure[F]
                }
              case text if text.startsWith("V ") =>
                text.drop(2).toIntOption.filter(_ > 0) match {
                  case Some(round) => connection.requestRematch(round).as(true)
                  case None        => false.pure[F]
                }
              case _ => false.pure[F]
            }
            // Bound input per connection, even across multiple rounds.
            .takeWhile(identity)
            .take(MaxMessages)
            .drain

          connection.messages
            .map(msg => Text(tictactoe.Text.encode(msg)))
            .mergeHaltBoth(input)
      }

    // Counted for as long as the socket is open, even if the game has dropped it.
    val exchange: Pipe[F, WebSocketFrame, WebSocketFrame] = incoming =>
      Stream.resource(limits.connection(visitor)).flatMap {
        case true  => play(incoming)
        case false => Stream.empty
      }

    // Moves are about ten bytes long.
    // Ember hangs up when it receives nothing for a minute, and players may think for longer.
    // Browsers answer pings by themselves, which also shows that they are still there.
    ws.withMaxMessageSize(1024).withHeartbeat(pingEvery).build(exchange)
  }
}
