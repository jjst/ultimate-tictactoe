package tictactoe

import java.net.URI
import java.net.http.{HttpClient, WebSocket}
import java.util.concurrent.{ExecutionException, LinkedBlockingQueue, TimeUnit}

import cats.effect.IO
import cats.syntax.all._
import com.comcast.ip4s._
import org.http4s.ember.server.EmberServerBuilder
import cats.effect.unsafe.implicits.global
import org.http4s.server.websocket.WebSocketBuilder2
import tictactoe.Models.Player
import org.http4s.dsl.io._
import org.http4s.implicits._
import org.http4s.{Header, Headers, Method, Request, Uri}
import org.scalatest.concurrent.Eventually
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import scala.concurrent.duration._

class GameRoutesSpec extends AnyWordSpec with Matchers with Eventually {
  implicit override val patienceConfig: PatienceConfig = PatienceConfig(5.seconds, 50.millis)

  "GameRoutes" should {
    // One game with nobody in it and one with both places taken
    val games = for {
      games <- GameServer.create[IO]()
      _ <- games.createGame("valid-existing-game-id")
      _ <- games.createGame("valid-full-game-id")
      _ <- games.connect("valid-full-game-id", Player.X).allocated
      _ <- games.connect("valid-full-game-id", Player.O).allocated
    } yield games

    def routes(ws: WebSocketBuilder2[IO]) = for {
      games <- games
      limits <- VisitorLimits.create[IO](trustedProxies = 0, maxNewGames = 2)
    } yield new GameRoutes[IO](games, limits, ws)

    val gameRoutes = WebSocketBuilder2[IO].flatMap(routes)

    "return 200 when the server is up (GET /health)" in {
      val request = Request[IO](method = Method.GET, uri = uri"/health")
      val response = gameRoutes
        .flatMap { gr =>
          gr.routes.orNotFound.run(request)
        }
        .unsafeRunSync()
      response.status shouldBe Ok
    }

    "not reveal games to strangers" in
      List(uri"/metrics", uri"/games/valid-existing-game-id/debug").foreach { uri =>
        val response = gameRoutes
          .flatMap { gr =>
            gr.routes.orNotFound.run(Request[IO](method = Method.GET, uri = uri))
          }
          .unsafeRunSync()
        response.status shouldBe NotFound
      }

    "return 201 on successful game creation (PUT /games/:game-id)" in {
      val request = Request[IO](method = Method.PUT, uri = uri"/games/new-game-id")
      val response = gameRoutes
        .flatMap { gr =>
          gr.routes.orNotFound.run(request)
        }
        .unsafeRunSync()
      response.status shouldBe Created
    }

    "create games with a known time limit only (PUT /games/:game-id?clock=)" in
      List(uri"/games/new?clock=bullet" -> Created, uri"/games/new?clock=1" -> BadRequest).foreach {
        case (uri, status) =>
          val response = gameRoutes
            .flatMap(_.routes.orNotFound.run(Request[IO](method = Method.PUT, uri = uri)))
            .unsafeRunSync()
          response.status shouldBe status
      }

    "return 409 on if game already exists (PUT /games/:game-id)" in {
      val request = Request[IO](method = Method.PUT, uri = uri"/games/valid-existing-game-id")
      val response = gameRoutes
        .flatMap { gr =>
          gr.routes.orNotFound.run(request)
        }
        .unsafeRunSync()
      response.status shouldBe Conflict
    }

    "return 404 on game creation if the ID is malformed (PUT /games/:game-id)" in
      List("a" * 65, "line%0Abreak", "a%20b").foreach { id =>
        val request = Request[IO](method = Method.PUT, uri = Uri.unsafeFromString(s"/games/$id"))
        val response = gameRoutes
          .flatMap { gr =>
            gr.routes.orNotFound.run(request)
          }
          .unsafeRunSync()
        response.status shouldBe NotFound
      }

    "not give a player's place to a request that is not a WebSocket" in {
      val request =
        Request[IO](method = Method.GET, uri = uri"/games/valid-existing-game-id/ws/x")
      val statuses = gameRoutes
        .flatMap { gr =>
          gr.routes.orNotFound.run(request).map(_.status).replicateA(2)
        }
        .unsafeRunSync()
      statuses shouldBe List(NotImplemented, NotImplemented)
    }

    "hang up on a client that sends moves on behalf of the opponent" in
      serve { base =>
        val x = new Client(s"$base/games/valid-existing-game-id/ws/x")
        x.next() shouldBe "J X"
        val o = new Client(s"$base/games/valid-existing-game-id/ws/o")
        o.next() shouldBe "J O"
        o.next() shouldBe "S"
        o.send("M X 1 1 1 1")
        x.next() shouldBe "J O"
        x.next() shouldBe "S"
        x.next() shouldBe "L O"
        val o2 = new Client(s"$base/games/valid-existing-game-id/ws/o")
        // Its forged move was not played.
        o2.next() shouldBe "J O"
        o2.next() shouldBe "S"
        x.send("M X 2 2 2 2")
        o2.next() shouldBe "M X 2 2 2 2"
        x.close()
        o2.next() shouldBe "L X"
        // The place is free again once its player has left.
        val again = new Client(s"$base/games/valid-existing-game-id/ws/x")
        again.next() shouldBe "J X"
        again.next() shouldBe "M X 2 2 2 2"
        again.close()
        o2.close()
      }

    "return 404 on join if invalid player (GET /games/:game-id/ws/:player" in {
      val request = Request[IO](
        method = Method.GET,
        uri = uri"/games/valid-existing-game-id/ws/e",
        headers = Headers(
          Header.Raw(org.typelevel.ci.CIString("Connection"), "Upgrade"),
          Header.Raw(org.typelevel.ci.CIString("Upgrade"), "websocket"),
          Header.Raw(org.typelevel.ci.CIString("Sec-WebSocket-Key"), base64("test"))
        )
      )
      val response = gameRoutes
        .flatMap { gr =>
          gr.routes.orNotFound.run(request)
        }
        .unsafeRunSync()
      response.status shouldBe NotFound
    }

    "return 404 on join if game does not exists (GET /games/:game-id/ws/:player" in {
      val request = Request[IO](
        method = Method.GET,
        uri = uri"/games/invalid-game-id/ws/o",
        headers = Headers(
          Header.Raw(org.typelevel.ci.CIString("Connection"), "Upgrade"),
          Header.Raw(org.typelevel.ci.CIString("Upgrade"), "websocket"),
          Header.Raw(org.typelevel.ci.CIString("Sec-WebSocket-Key"), base64("test"))
        )
      )
      val response = gameRoutes
        .flatMap { gr =>
          gr.routes.orNotFound.run(request)
        }
        .unsafeRunSync()
      response.status shouldBe NotFound
    }

    "return 409 on join if game full (GET /games/:game-id/ws/:player" in {
      val request = Request[IO](
        method = Method.GET,
        uri = uri"/games/valid-full-game-id/ws/o",
        headers = Headers(
          Header.Raw(org.typelevel.ci.CIString("Connection"), "Upgrade"),
          Header.Raw(org.typelevel.ci.CIString("Upgrade"), "websocket"),
          Header.Raw(org.typelevel.ci.CIString("Sec-WebSocket-Key"), base64("test"))
        )
      )
      val response = gameRoutes
        .flatMap { gr =>
          gr.routes.orNotFound.run(request)
        }
        .unsafeRunSync()
      response.status shouldBe Conflict
    }

    "upgrade a valid join request to a WebSocket" in
      serve { base =>
        val client = new Client(s"$base/games/valid-existing-game-id/ws/o")
        client.next() shouldBe "J O"
        client.close()
      }

    "return 429 to a visitor who creates too many games" in {
      val statuses = gameRoutes
        .flatMap { gr =>
          List("a", "b", "c").traverse { id =>
            gr.routes.orNotFound
              .run(Request[IO](method = Method.PUT, uri = Uri.unsafeFromString(s"/games/$id")))
              .map(_.status)
          }
        }
        .unsafeRunSync()
      statuses shouldBe List(Created, Created, TooManyRequests)
    }

    "refuse a visitor's extra connections until one closes" in
      serve(
        maxConnections = 1,
        test = { base =>
          val x = new Client(s"$base/games/valid-existing-game-id/ws/x")
          x.next() shouldBe "J X"
          an[ExecutionException] should be thrownBy
            new Client(s"$base/games/valid-existing-game-id/ws/o")
          x.close()
          eventually {
            val o = new Client(s"$base/games/valid-existing-game-id/ws/o")
            o.next() shouldBe "J O"
            o.close()
          }
        }
      )

    "require both votes, alternate the starter and keep score in the same room" in
      serve { base =>
        val url = s"$base/games/valid-existing-game-id/ws"
        val x = new Client(s"$url/x")
        x.next() shouldBe "J X"
        val o = new Client(s"$url/o")
        def both(message: String): Unit = {
          x.next() shouldBe message
          o.next() shouldBe message
        }
        def win(first: Client, second: Client, a: String, b: String): Unit =
          // Take the first three boards in a line. The opponent sends us back
          // to the current board until it closes, then on to the next one.
          for (j <- 1 to 3; k <- 1 to 3) {
            val column = if (j == 3) 3 else 2
            val move = s"M $a 1 $j $column $k"
            first.send(move)
            both(move)
            if (j != 3 || k != 3) {
              val next = if (k == 3) j + 1 else j
              val reply = s"M $b $column $k 1 $next"
              second.send(reply)
              both(reply)
            }
          }
        try {
          both("J O")
          both("S")
          x.send("V 1")
          win(x, o, "X", "O")
          both("F 1 1 0")
          x.send("V 1")
          both("V 1 X")
          x.send("V 1")
          o.send("V 1")
          both("R 2 O")
          win(o, x, "O", "X")
          both("F 2 1 1")
          x.send("V 1")
          x.send("V 2")
          both("V 2 X")
          o.send("V 2")
          both("R 3 X")
        } finally {
          x.close()
          o.close()
        }
      }

    "keep players connected while they think" in
      serve(
        idleTimeout = 1.second,
        test = { base =>
          val x = new Client(s"$base/games/valid-existing-game-id/ws/x")
          x.next() shouldBe "J X"
          Thread.sleep(2500)
          val o = new Client(s"$base/games/valid-existing-game-id/ws/o")
          o.next() shouldBe "J O"
          x.next() shouldBe "J O"
          x.close()
          o.close()
        }
      )

    // The HTTP server performs the handshake, not the route in isolation.
    def serve(
        test: String => Any,
        maxConnections: Int = 20,
        idleTimeout: FiniteDuration = 1.minute
    ): Unit =
      (games, VisitorLimits.create[IO](trustedProxies = 0, maxConnections = maxConnections))
        .flatMapN { (games, limits) =>
          EmberServerBuilder
            .default[IO]
            .withHost(ipv4"127.0.0.1")
            .withPort(port"0")
            .withIdleTimeout(idleTimeout)
            .withHttpWebSocketApp(ws =>
              new GameRoutes[IO](games, limits, ws, pingEvery = idleTimeout / 3).routes.orNotFound
            )
            .build
            .use(server => IO.blocking(test(s"ws://127.0.0.1:${server.address.getPort}")))
        }
        .void
        .unsafeRunSync()
  }

  private class Client(url: String) {
    private val received = new LinkedBlockingQueue[String]()
    private val socket = HttpClient
      .newHttpClient()
      .newWebSocketBuilder()
      .buildAsync(
        URI.create(url),
        new WebSocket.Listener {
          override def onText(ws: WebSocket, data: CharSequence, last: Boolean) = {
            received.add(data.toString)
            ws.request(1)
            null
          }
        }
      )
      .get(10, TimeUnit.SECONDS)

    def next(): String = received.poll(10, TimeUnit.SECONDS)
    def send(msg: String): Unit = {
      socket.sendText(msg, true).get(10, TimeUnit.SECONDS)
      ()
    }
    def close(): Unit = {
      socket.sendClose(WebSocket.NORMAL_CLOSURE, "").get(10, TimeUnit.SECONDS)
      ()
    }
  }

  def base64(str: String): String =
    new String(java.util.Base64.getEncoder.encode(str.getBytes))
}
