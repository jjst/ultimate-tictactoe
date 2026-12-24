package tictactoe

import tictactoe.Models.Player

import scala.concurrent.duration._

/** @param increment what a player gets back after each move */
case class TimeLimit(perPlayer: FiniteDuration, increment: FiniteDuration = Duration.Zero)

object TimeLimit {
  private val Setting = "([0-9]{1,2})-([0-9]{1,2})".r

  /** Reads minutes per player and seconds per move, such as "3-2". */
  def parse(setting: String): Option[TimeLimit] = setting match {
    // Pages loaded before the settings existed
    case "bullet" => Some(TimeLimit(1.minute))
    case "blitz"  => Some(TimeLimit(5.minutes))
    case Setting(minutes, seconds) =>
      Some(TimeLimit(minutes.toInt.minutes, seconds.toInt.seconds))
        .filter(limit =>
          limit.perPlayer >= 1.minute && limit.perPlayer <= 1.hour && limit.increment <= 1.minute
        )
    case _ => None
  }
}

/** The time each player has left for all their moves in a round.
  *
  * @param running
  *   whose time is running out, and since when
  */
case class ChessClock(
    limit: TimeLimit,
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

  /** Gives the increment to the player who just moved. The first move is free, so it earns nothing. */
  def addIncrement: ChessClock = running match {
    case Some((Player.X, _)) => copy(x = x + limit.increment)
    case Some((Player.O, _)) => copy(o = o + limit.increment)
    case None                => this
  }

  def reset: ChessClock = ChessClock(limit)
}

object ChessClock {
  def apply(limit: TimeLimit): ChessClock = ChessClock(limit, limit.perPlayer, limit.perPlayer)
}
