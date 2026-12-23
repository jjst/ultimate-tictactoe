package tictactoe

import cats.effect.{ExitCode, IO, IOApp, Ref}
import cats.effect.std.Queue
import cats.syntax.all._
import com.comcast.ip4s.{Host, Port}
import fs2.Stream
import fs2.concurrent.Topic
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.middleware.CORS

import scala.concurrent.duration._

object ChatServer extends IOApp {
  def run(args: List[String]): IO[ExitCode] = {
    val port = args.headOption
      .orElse(sys.env.get("PORT"))
      .flatMap(Port.fromString)
      .getOrElse(Port.fromInt(8080).get)

    for {
      queue <- Queue.bounded[IO, InputMessage](1000)
      topic <- Topic[IO, Delivery]
      games <- Ref.of[IO, GameServerState](GameServerState(Map.empty))
      server = EmberServerBuilder
        .default[IO]
        .withHost(Host.fromString("0.0.0.0").get)
        .withPort(port)
        .withHttpWebSocketApp { ws =>
          CORS.policy(new GameRoutes[IO](games, queue, topic, ws).routes.orNotFound)
        }
        .build
      heartbeat = Stream
        .awakeEvery[IO](30.seconds)
        .evalMap(_ => topic.publish1(Delivery.Heartbeat))
      _ <- server.use(_ => process(queue, topic, games).concurrently(heartbeat).compile.drain)
    } yield ExitCode.Success
  }

  // Process inputs sequentially so players observe moves in order.
  private[tictactoe] def process(
      queue: Queue[IO, InputMessage],
      topic: Topic[IO, Delivery],
      games: Ref[IO, GameServerState]
  ): Stream[IO, Unit] =
    Stream
      .fromQueueUnterminated(queue)
      .evalMap { input =>
        games
          .modify(_.update(input))
          .flatMap(_.toList.traverse_ { message =>
            topic.publish1(Delivery.GameEvent(input.gameId, message)).void
          })
      }
}
