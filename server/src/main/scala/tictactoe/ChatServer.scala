package tictactoe

import cats.effect.{ExitCode, IO, IOApp}
import com.comcast.ip4s.{Host, Port}
import fs2.Stream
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
      games <- GameServer.create[IO]()
      server = EmberServerBuilder
        .default[IO]
        .withHost(Host.fromString("0.0.0.0").get)
        .withPort(port)
        .withHttpWebSocketApp(ws => CORS.policy(new GameRoutes[IO](games, ws).routes.orNotFound))
        .build
      heartbeat = Stream.awakeEvery[IO](30.seconds).evalMap(_ => games.heartbeat)
      expiry = Stream.awakeEvery[IO](1.minute).evalMap(_ => games.removeIdleGames)
      _ <- server.use(_ => heartbeat.concurrently(expiry).compile.drain)
    } yield ExitCode.Success
  }
}
