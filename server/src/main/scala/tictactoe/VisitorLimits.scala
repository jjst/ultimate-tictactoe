package tictactoe

import cats.effect.{Async, Clock, Ref, Resource}
import cats.syntax.all._
import com.comcast.ip4s.{IpAddress, Ipv6Address}
import org.http4s.Request
import org.typelevel.ci._

import scala.concurrent.duration._

/** Stops one visitor from using up the server. Visitors are told apart by IP address.
  *
  * @param trustedProxies
  *   how many proxies in front of the server add an address to X-Forwarded-For. With 0, the header is
  *   ignored, because visitors can write anything in it.
  */
class VisitorLimits[F[_]: Async] private (
    visitors: Ref[F, Map[String, VisitorLimits.Usage]],
    trustedProxies: Int,
    maxConnections: Int,
    maxNewGames: Int,
    maxNewConnections: Int,
    period: FiniteDuration
) {
  import VisitorLimits._

  def visitor(request: Request[F]): String = {
    val direct = request.remoteAddr
    val address =
      if (trustedProxies == 0) direct
      else {
        val forwarded = request.headers.headers
          .filter(_.name == ci"X-Forwarded-For")
          .flatMap(_.value.split(",").toList)
        // Only the last addresses come from the proxies. Anything before them is unverified.
        forwarded.reverse.lift(trustedProxies - 1).flatMap(a => IpAddress.fromString(a.trim)).orElse(direct)
      }
    address.fold("unknown")(network)
  }

  /** Whether the visitor may create a game now. If so, it counts towards their limit. */
  def allowNewGame(visitor: String): F[Boolean] =
    Clock[F].monotonic.flatMap { now =>
      visitors.modify { all =>
        val usage = all.getOrElse(visitor, Usage()).since(now - period)
        if (usage.newGames.size >= maxNewGames) (all.updated(visitor, usage), false)
        else (all.updated(visitor, usage.copy(newGames = now :: usage.newGames)), true)
      }
    }

  def canConnect(visitor: String): F[Boolean] =
    Clock[F].monotonic.flatMap { now =>
      visitors.get.map(_.get(visitor).forall(u => mayConnect(u.since(now - period))))
    }

  private def mayConnect(usage: Usage): Boolean =
    usage.connections < maxConnections && usage.newConnections.size < maxNewConnections

  /** Counts a connection until released. False if the visitor has too many. */
  def connection(visitor: String): Resource[F, Boolean] =
    Resource.make(
      Clock[F].monotonic.flatMap { now =>
        visitors.modify { all =>
          val usage = all.getOrElse(visitor, Usage()).since(now - period)
          if (!mayConnect(usage)) (all, false)
          else {
            val connected = usage.copy(
              connections = usage.connections + 1,
              newConnections = now :: usage.newConnections
            )
            (all.updated(visitor, connected), true)
          }
        }
      }
    )(allowed =>
      visitors
        .update(_.updatedWith(visitor)(_.map(u => u.copy(connections = u.connections - 1))))
        .whenA(allowed)
    )

  /** Forgets visitors who no longer count towards any limit. */
  def cleanUp: F[Unit] =
    Clock[F].monotonic.flatMap { now =>
      visitors.update(_.map { case (v, usage) => v -> usage.since(now - period) }.filter(_._2 != Usage()))
    }

  private[tictactoe] def size: F[Int] = visitors.get.map(_.size)
}

object VisitorLimits {
  private case class Usage(
      connections: Int = 0,
      newGames: List[FiniteDuration] = Nil,
      newConnections: List[FiniteDuration] = Nil
  ) {
    def since(time: FiniteDuration): Usage =
      copy(newGames = newGames.filter(_ > time), newConnections = newConnections.filter(_ > time))
  }

  // One IPv6 subscriber usually controls a whole /64 network.
  private def network(address: IpAddress): String =
    address.collapseMappedV4.fold(
      _.toString,
      v6 => Ipv6Address.fromBytes(v6.toBytes.take(8).padTo(16, 0.toByte)).getOrElse(v6).toString
    )

  def create[F[_]: Async](
      trustedProxies: Int,
      maxConnections: Int = 20,
      maxNewGames: Int = 10,
      maxNewConnections: Int = 60,
      period: FiniteDuration = 1.minute
  ): F[VisitorLimits[F]] =
    Ref
      .of[F, Map[String, Usage]](Map.empty)
      .map(new VisitorLimits(_, trustedProxies, maxConnections, maxNewGames, maxNewConnections, period))
}
