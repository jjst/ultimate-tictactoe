package tictactoe

import java.net.URI
import java.net.http.{HttpClient, WebSocket}
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

import cats.effect.{IO, Ref}
import com.comcast.ip4s._
import org.http4s.ember.server.EmberServerBuilder
import cats.effect.std.Queue
import cats.effect.unsafe.implicits.global
import org.http4s.server.websocket.WebSocketBuilder2
import tictactoe.Models.{Game, Player}
import fs2.concurrent.Topic
import org.http4s.dsl.io._
import org.http4s.implicits._
import org.http4s.{Header, Headers, Method, Request, Uri}
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class GameRoutesSpec extends AnyWordSpec with Matchers {
  "GameRoutes" should {
    def routes(ws: WebSocketBuilder2[IO]) = for {
      queue <- Queue.unbounded[IO, InputMessage]
      topic <- Topic[IO, Delivery]
      ref <- Ref.of[IO, GameServerState](
        GameServerState(
          Map(
            "valid-existing-game-id" -> Game.create(),
            "valid-full-game-id" -> Game(
              playersInGame = Set(Player.O, Player.X),
              activePlayer = Player.X,
              moves = List.empty
            )
          )
        )
      )
    } yield new GameRoutes[IO](ref, queue, topic, ws)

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

    "ignore moves sent on behalf of the opponent" in
      serve { base =>
        val x = new Client(s"$base/games/valid-existing-game-id/ws/x")
        x.next() shouldBe "J X"
        val o = new Client(s"$base/games/valid-existing-game-id/ws/o")
        o.next() shouldBe "J O"
        o.next() shouldBe "S"
        o.send("M X 1 1 1 1")
        x.send("M X 2 2 2 2")
        o.next() shouldBe "M X 2 2 2 2"
        x.close()
        o.next() shouldBe "L X"
        // The place is free again once its player has left.
        val again = new Client(s"$base/games/valid-existing-game-id/ws/x")
        again.next() shouldBe "J X"
        again.next() shouldBe "M X 2 2 2 2"
        again.close()
        o.close()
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

    // The HTTP server performs the handshake, not the route in isolation.
    def serve(test: String => Any): Unit =
      (for {
        queue <- Queue.unbounded[IO, InputMessage]
        topic <- Topic[IO, Delivery]
        ref <- Ref.of[IO, GameServerState](
          GameServerState(Map("valid-existing-game-id" -> Game.create()))
        )
        _ <- EmberServerBuilder
          .default[IO]
          .withHost(ipv4"127.0.0.1")
          .withPort(port"0")
          .withHttpWebSocketApp(ws => new GameRoutes[IO](ref, queue, topic, ws).routes.orNotFound)
          .build
          .use { server =>
            ChatServer
              .process(queue, topic, ref)
              .compile
              .drain
              .background
              .surround(IO.blocking(test(s"ws://127.0.0.1:${server.address.getPort}")))
          }
      } yield ()).unsafeRunSync()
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
