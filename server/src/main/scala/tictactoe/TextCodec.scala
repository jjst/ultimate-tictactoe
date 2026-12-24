package tictactoe

import com.typesafe.scalalogging.LazyLogging
import tictactoe.Models.{Coords, Move, Player}
import tictactoe.OutputMessage._

import scala.concurrent.duration.FiniteDuration

trait TextEncoder[T] {
  def encode(t: T): String
}

trait TextDecodeError
object TextDecodeError extends TextDecodeError

trait TextDecoder[T] {
  def decode(txt: String): Either[TextDecodeError, T]
}

object Text {
  def decode[T](txt: String)(implicit textDecoder: TextDecoder[T]): Either[TextDecodeError, T] =
    textDecoder.decode(txt)
  def encode[T](t: T)(implicit textEncoder: TextEncoder[T]): String = textEncoder.encode(t)
}

object TextCodecs extends LazyLogging {
  implicit val playerEncoder: TextEncoder[Player] = new TextEncoder[Player] {
    override def encode(p: Player): String = p match {
      case Player.X => "X"
      case Player.O => "O"
    }
  }

  implicit val moveEncoder: TextEncoder[Move] = new TextEncoder[Move] {
    override def encode(move: Move): String =
      s"${Text.encode(move.player)} ${move.outerBoardCoords.x} ${move.outerBoardCoords.y} ${move.innerBoardCoords.x} ${move.innerBoardCoords.y}"
  }

  implicit val moveDecoder: TextDecoder[Move] = new TextDecoder[Move] {
    override def decode(txt: String): Either[TextDecodeError, Move] =
      txt.split(" ") match {
        case Array(p, x1, y1, x2, y2) =>
          val move = for {
            player <- Map("X" -> Player.X, "O" -> Player.O).get(p)
            outerX <- decodeCoord(x1)
            outerY <- decodeCoord(y1)
            innerX <- decodeCoord(x2)
            innerY <- decodeCoord(y2)
          } yield Move(player, Coords(outerX, outerY), Coords(innerX, innerY))
          move.toRight(TextDecodeError)
        case _ =>
          Left(TextDecodeError)
      }

    private def decodeCoord(txt: String): Option[Int] =
      txt.toIntOption.filter(c => c >= 1 && c <= 3)
  }

  implicit val outputMessageEncoder: TextEncoder[OutputMessage] = new TextEncoder[OutputMessage] {
    override def encode(m: OutputMessage): String = m match {
      case RoundStarted(n, starter, _) => s"R $n ${Text.encode(starter)}"
      case RoundFinished(n, x, o, _)   => s"F $n $x $o"
      case RematchRequested(n, p)      => s"V $n ${Text.encode(p)}"
      case ClockRead(clock)            =>
        // Rounded up, since 0 means that the player has lost
        def millis(left: FiniteDuration) = (left.toMicros + 999) / 1000
        s"T ${millis(clock.x)} ${millis(clock.o)} ${clock.running.fold("-") { case (player, _) =>
            Text.encode(player)
          }}"
      case KeepAlive           => "K"
      case PlayerJoined(p)     => s"J ${Text.encode(p)}"
      case PlayerLeft(p)       => s"L ${Text.encode(p)}"
      case GameStarted         => "S"
      case MovePlayed(move, _) => "M " + moveEncoder.encode(move)
    }
  }
}
