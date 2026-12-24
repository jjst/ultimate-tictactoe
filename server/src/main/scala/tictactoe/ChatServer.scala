package tictactoe

import cats.effect.{ExitCode, IO, IOApp}
import com.comcast.ip4s.{Host, Port}
import com.typesafe.scalalogging.LazyLogging
import fs2.Stream
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.server.middleware.CORS

import scala.concurrent.duration._

object ChatServer extends IOApp with LazyLogging {
  // By default these are printed directly, where logback.xml cannot limit them.
  override protected def reportFailure(error: Throwable): IO[Unit] =
    IO(logger.error("Unhandled error", error))

  def run(args: List[String]): IO[ExitCode] = {
    val port = args.headOption
      .orElse(sys.env.get("PORT"))
      .flatMap(Port.fromString)
      .getOrElse(Port.fromInt(8080).get)

    // Fail at startup rather than run with limits that do not work.
    val trustedProxies = sys.env.get("TRUSTED_PROXIES").fold(0) { value =>
      value.toIntOption
        .filter(_ >= 0)
        .getOrElse(sys.error("TRUSTED_PROXIES must be a number, 0 or more"))
    }

    for {
      limits <- VisitorLimits.create[IO](trustedProxies)
      games <- GameServer.create[IO]()
      server = EmberServerBuilder
        .default[IO]
        .withHost(Host.fromString("0.0.0.0").get)
        .withPort(port)
        .withHttpWebSocketApp(ws => CORS.policy(new GameRoutes[IO](games, limits, ws).routes.orNotFound))
        .build
      heartbeat = Stream.awakeEvery[IO](30.seconds).evalMap(_ => games.heartbeat)
      expiry = Stream.awakeEvery[IO](1.minute).evalMap(_ => games.removeIdleGames *> limits.cleanUp)
      clocks = Stream.awakeEvery[IO](200.millis).evalMap(_ => games.checkClocks)
      _ <- server.use(_ => heartbeat.concurrently(expiry).concurrently(clocks).compile.drain)
    } yield ExitCode.Success
  }
}
