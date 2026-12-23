package tictactoe

import java.net.URI
import java.net.http.{HttpClient, WebSocket}
import java.util.concurrent.TimeUnit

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
import org.http4s.{Header, Headers, Method, Request}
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
      // The HTTP server performs the handshake, not the route in isolation.
      EmberServerBuilder
        .default[IO]
        .withHost(ipv4"127.0.0.1")
        .withPort(port"0")
        .withHttpWebSocketApp(ws =>
          org.http4s.HttpApp[IO] { request =>
            routes(ws).flatMap(_.routes.orNotFound.run(request))
          }
        )
        .build
        .use { server =>
          IO.blocking {
            val url = s"ws://127.0.0.1:${server.address.getPort}/games/valid-existing-game-id/ws/o"
            val socket = HttpClient
              .newHttpClient()
              .newWebSocketBuilder()
              .buildAsync(URI.create(url), new WebSocket.Listener {})
              .get(10, TimeUnit.SECONDS)
            try socket.isInputClosed shouldBe false
            finally socket.abort()
          }
        }
        .unsafeRunSync()
  }

  def base64(str: String): String =
    new String(java.util.Base64.getEncoder.encode(str.getBytes))
}
