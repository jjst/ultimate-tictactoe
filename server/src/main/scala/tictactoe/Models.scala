package tictactoe

import com.typesafe.scalalogging.LazyLogging
import tictactoe.GameServerState._
import tictactoe.InputMessage._
import tictactoe.Models._
import tictactoe.OutputMessage._

import scala.concurrent.duration._

object Models {
  case class Coords(x: Int, y: Int)
  case class Move(player: Player, outerBoardCoords: Coords, innerBoardCoords: Coords)

  // FIXME: use tagged types or something typesafer
  type GameId = String

  // IDs come from the URL: bound their size and keep control characters out of the logs.
  def isValidGameId(id: String): Boolean = id.matches("[A-Za-z0-9-]{1,64}")

  sealed trait Player

  object Player {
    case object X extends Player
    case object O extends Player
  }

  object Game {
    def create(): Game =
      Game(playersInGame = Set.empty, activePlayer = Player.X, moves = List.empty)
  }

  case class Game(
      playersInGame: Set[Player],
      activePlayer: Player,
      moves: List[Move],
      // When a player last left, or when the game was created
      lastLeft: FiniteDuration = Duration.Zero,
      round: Int = 1,
      xWins: Int = 0,
      oWins: Int = 0,
      requestedBy: Option[Player] = None
  ) {
    def add(p: Player): Game =
      this.copy(playersInGame + p)
    def enoughPlayers: Boolean = playersInGame.size >= 2
    def starter: Player = if (round % 2 == 1) Player.X else Player.O
    private[tictactoe] lazy val board = new Board(moves)

    def finish(target: Option[Player]): Option[RoundFinished] =
      board.outcome.map(_ => RoundFinished(round, xWins, oWins, target))

    def play(move: Move): Game = {
      val next = if (activePlayer == Player.X) Player.O else Player.X
      val played = copy(activePlayer = next, moves = move :: moves)
      played.board.outcome match {
        case Some(Board.Won(Player.X)) => played.copy(xWins = xWins + 1)
        case Some(Board.Won(Player.O)) => played.copy(oWins = oWins + 1)
        case _                         => played
      }
    }
  }

}

object GameServerState {
  sealed trait CreateError
  case object AlreadyExists extends CreateError
  case object TooManyGames extends CreateError

  sealed trait JoinError
  case object GameDoesNotExist extends JoinError
  case object SlotTaken extends JoinError

  sealed trait LeaveError
  type GameUpdate[E] = Either[E, GameServerState]
}

case class GameServerState(games: Map[GameId, Game]) extends LazyLogging {
  def update(inputMessage: InputMessage): (GameServerState, Seq[OutputMessage]) = inputMessage match {
    // FIXME: this is weird - we receive a JoinGame event but don't do anything with it
    case JoinGame(gameId, player) =>
      games.get(gameId) match {
        case None =>
          logger.debug(s"[game: $gameId] Game doesn't exist, cannot join")
          (this, Seq.empty)
        case Some(game) =>
          if (game.enoughPlayers)
            logger.debug(s"[game: $gameId] Enough players to start game, sending game started event")
          else
            logger.debug(s"[game: $gameId] A player joined, but I'm still missing a player to start")
          // Only the returning player needs the starter, moves and final score.
          val outputMessages =
            List(PlayerJoined(player)) ++
              Option.when(game.round > 1)(RoundStarted(game.round, game.starter, Some(player))) ++
              game.moves.reverse.map(sendAlreadyPlayedMove(player)) ++
              game.finish(Some(player)) ++ Option.when(game.enoughPlayers)(GameStarted)
          (this, outputMessages)
      }
    case LeaveGame(gameId, player) =>
      games.get(gameId) match {
        case None =>
          (this, Seq.empty)
        case Some(game) =>
          (
            this.copy(
              games
                .updated(gameId, game.copy(playersInGame = game.playersInGame - player, requestedBy = None))
            ),
            Seq(PlayerLeft(player))
          )
      }
    case PlayMove(gameId, move) =>
      games.get(gameId) match {
        case Some(game)
            if game.enoughPlayers && game.activePlayer == move.player && game.board.allows(move) =>
          val played = game.play(move)
          (copy(games.updated(gameId, played)), List(MovePlayed(move)) ++ played.finish(None))
        case _ => (this, Seq.empty)
      }
    case RequestRematch(gameId, player, round) =>
      games.get(gameId) match {
        case Some(game) if game.round == round && game.enoughPlayers && game.board.outcome.nonEmpty =>
          game.requestedBy match {
            case None =>
              val waiting = game.copy(requestedBy = Some(player))
              (copy(games.updated(gameId, waiting)), Seq(RematchRequested(round, player)))
            case Some(other) if other != player =>
              val next = game.copy(round = round + 1, moves = Nil, requestedBy = None)
              (
                copy(games.updated(gameId, next.copy(activePlayer = next.starter))),
                Seq(RoundStarted(next.round, next.starter))
              )
            case _ => (this, Seq.empty)
          }
        case _ => (this, Seq.empty)
      }
  }

  def sendAlreadyPlayedMove(targetPlayer: Player)(move: Move) = MovePlayed(move, Some(targetPlayer))

  def joinGame(gameId: GameId, player: Player): GameUpdate[JoinError] =
    games.get(gameId) match {
      case None =>
        logger.debug(s"[game: $gameId] Does not exist, player $player cannot join")
        Left(GameDoesNotExist)
      case Some(game) if game.playersInGame.contains(player) =>
        Left(SlotTaken)
      case Some(game) =>
        Right(joinExistingGame(gameId, game, player))
    }

  def touch(gameId: GameId, now: FiniteDuration): GameServerState =
    this.copy(games.updatedWith(gameId)(_.map(_.copy(lastLeft = now))))

  def removeEmptySince(time: FiniteDuration): GameServerState =
    this.copy(games.filter { case (_, game) =>
      game.playersInGame.nonEmpty || game.lastLeft > time
    })

  def createGame(
      gameId: GameId,
      now: FiniteDuration,
      maxGames: Int
  ): GameUpdate[CreateError] =
    this.games.get(gameId) match {
      case Some(_)                        => Left(AlreadyExists)
      case None if games.size >= maxGames => Left(TooManyGames)
      case None =>
        val newState = GameServerState(this.games.updated(gameId, Game.create().copy(lastLeft = now)))
        Right(newState)
    }

  private def joinExistingGame(gameId: GameId, game: Game, player: Player) = {
    val newGame = game.add(player)
    logger.debug(s"[game: $gameId] Player $player joined")
    logger.debug(s"[game: $gameId] New game state: $newGame")
    GameServerState(this.games.updated(gameId, newGame))
  }
}
