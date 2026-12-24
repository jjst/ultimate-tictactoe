package tictactoe

import tictactoe.Models.{GameId, Move, Player}

sealed trait InputMessage {
  val gameId: GameId
}

object InputMessage {
  case class JoinGame(gameId: GameId, player: Player) extends InputMessage
  case class LeaveGame(gameId: GameId, player: Player) extends InputMessage
  case class RequestRematch(gameId: GameId, player: Player, round: Int) extends InputMessage
  // Ends the round if a player has run out of time
  case class CheckClock(gameId: GameId) extends InputMessage
  case class PlayMove(gameId: GameId, move: Move) extends InputMessage
}

sealed trait OutputMessage {
  // To support stream filtering
  def forPlayer(p: Player): Boolean
}

object OutputMessage {
  case object GameStarted extends OutputMessage {
    override def forPlayer(p: Player): Boolean = true // FIXME
  }
  case class PlayerJoined(player: Player) extends OutputMessage {
    override def forPlayer(p: Player): Boolean = true // FIXME
  }
  case class PlayerLeft(player: Player) extends OutputMessage {
    override def forPlayer(p: Player): Boolean = true // FIXME
  }
  case class MovePlayed(move: Move, `for`: Option[Player] = None) extends OutputMessage {
    override def forPlayer(p: Player): Boolean = `for` match {
      case None         => true
      case Some(target) => p == target
    }
  }
  case class RoundStarted(round: Int, starter: Player, target: Option[Player] = None) extends OutputMessage {
    override def forPlayer(p: Player): Boolean = target.forall(_ == p)
  }
  case class RoundFinished(round: Int, xWins: Int, oWins: Int, target: Option[Player] = None)
      extends OutputMessage {
    override def forPlayer(p: Player): Boolean = target.forall(_ == p)
  }
  case class ClockRead(clock: ChessClock) extends OutputMessage {
    override def forPlayer(p: Player): Boolean = true
  }
  case class RematchRequested(round: Int, player: Player) extends OutputMessage {
    override def forPlayer(p: Player): Boolean = true
  }
  case object KeepAlive extends OutputMessage {
    override def forPlayer(p: Player): Boolean = true // FIXME
  }
}
