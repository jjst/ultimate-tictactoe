package tictactoe

import tictactoe.Models.Player

import scala.concurrent.duration._

/** The time each player has left for all their moves in a round.
  *
  * @param running
  *   whose time is running out, and since when
  */
case class ChessClock(
    perPlayer: FiniteDuration,
    x: FiniteDuration,
    o: FiniteDuration,
    running: Option[(Player, FiniteDuration)] = None
) {

  /** The player who ran out of time. */
  def loser: Option[Player] =
    if (x <= Duration.Zero) Some(Player.X)
    else if (o <= Duration.Zero) Some(Player.O)
    else None

  /** Takes off the time spent until now. */
  def read(now: FiniteDuration): ChessClock = {
    def spend(left: FiniteDuration, since: FiniteDuration) =
      (left - (now - since).max(Duration.Zero)).max(Duration.Zero)
    running match {
      case Some((Player.X, since)) => copy(x = spend(x, since), running = Some((Player.X, now)))
      case Some((Player.O, since)) => copy(o = spend(o, since), running = Some((Player.O, now)))
      case None                    => this
    }
  }

  def reset: ChessClock = ChessClock(perPlayer)
}

object ChessClock {
  def apply(perPlayer: FiniteDuration): ChessClock = ChessClock(perPlayer, perPlayer, perPlayer)

  /** What the UI calls each time limit. */
  val paces: Map[String, FiniteDuration] = Map("bullet" -> 1.minute, "blitz" -> 5.minutes)
}
