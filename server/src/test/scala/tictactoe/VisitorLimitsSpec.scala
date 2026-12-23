package tictactoe

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.comcast.ip4s._
import org.http4s.{Header, Request}
import org.http4s.Request.{Connection, Keys}
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.typelevel.ci._

import scala.concurrent.duration._

class VisitorLimitsSpec extends AnyWordSpec with Matchers {
  private def visitor(proxies: Int, from: IpAddress, forwarded: String*) = {
    val request = Request[IO]()
      .withAttribute(
        Keys.ConnectionInfo,
        Connection(SocketAddress(ip"127.0.0.1", port"80"), SocketAddress(from, port"1234"), false)
      )
    val headers = forwarded.map(Header.Raw(ci"X-Forwarded-For", _)).toList
    VisitorLimits
      .create[IO](proxies)
      .map(_.visitor(request.withHeaders(org.http4s.Headers(headers))))
      .unsafeRunSync()
  }

  "Visitor limits" should {
    "ignore X-Forwarded-For unless there is a trusted proxy" in {
      visitor(0, ip"192.0.2.1", "198.51.100.1") shouldBe "192.0.2.1"
    }

    "trust only the addresses added by the proxies" in {
      visitor(1, ip"10.0.0.1", "1.1.1.1, 198.51.100.1") shouldBe "198.51.100.1"
      visitor(1, ip"10.0.0.1", "1.1.1.1", "198.51.100.1") shouldBe "198.51.100.1"
      visitor(2, ip"10.0.0.1", "1.1.1.1, 198.51.100.1, 203.0.113.1") shouldBe "198.51.100.1"
      visitor(1, ip"10.0.0.1") shouldBe "10.0.0.1"
      visitor(1, ip"10.0.0.1", "nonsense") shouldBe "10.0.0.1"
    }

    "treat an IPv6 network as one visitor" in {
      visitor(0, ip"2001:db8:1:2:3::4") shouldBe visitor(0, ip"2001:db8:1:2:ffff::1")
      visitor(0, ip"2001:db8:1:2:3::4") should not be visitor(0, ip"2001:db8:1:3::4")
      visitor(0, ip"::ffff:192.0.2.1") shouldBe "192.0.2.1"
    }

    "limit new games per visitor and period, then forget the visitor" in {
      val test = for {
        limits <- VisitorLimits.create[IO](0, maxNewGames = 2, period = 1.second)
        first <- limits.allowNewGame("a").replicateA(3)
        other <- limits.allowNewGame("b")
        _ <- IO.sleep(1100.millis)
        later <- limits.allowNewGame("a")
        _ <- limits.cleanUp
        remaining <- limits.size
      } yield {
        first shouldBe List(true, true, false)
        other shouldBe true
        later shouldBe true
        remaining shouldBe 1
      }
      test.unsafeRunSync()
    }

    "limit new connections per visitor and period" in {
      val test = for {
        limits <- VisitorLimits.create[IO](0, maxNewConnections = 2, period = 1.second)
        allowed <- limits.connection("a").use(IO.pure).replicateA(3)
        other <- limits.canConnect("b")
        _ <- IO.sleep(1100.millis)
        later <- limits.connection("a").use(IO.pure)
      } yield (allowed, other, later) shouldBe ((List(true, true, false), true, true))
      test.unsafeRunSync()
    }

    "limit open connections per visitor" in {
      val test = for {
        limits <- VisitorLimits.create[IO](0, maxConnections = 1)
        _ <- limits.connection("a").use { first =>
          limits.connection("a").use(second => IO((first, second) shouldBe ((true, false)))) *>
            limits.canConnect("a").map(_ shouldBe false) *>
            limits.canConnect("b").map(_ shouldBe true)
        }
        _ <- limits.canConnect("a").map(_ shouldBe true)
      } yield ()
      test.unsafeRunSync()
    }
  }
}
