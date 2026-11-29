package soundchanger

import scala.sys.process.given
import layoutz.Cmd
import layoutz.Sub
import io.circe.Decoder
import io.circe.parser.decode
import scala.util.chaining.given
import scala.util.boundary
import scala.util.boundary.break
import scala.util.Random

val extractVolumeRegex = "(\\d+)%".r

case class SoundState(
    volume: Int,
    mute: Boolean,
    devices: Seq[Device],
    cursor: Int,
) {
  def selectedDevice: Device = devices(cursor)
  def updateSelected(update: Device => Device): SoundState = copy(
    devices = devices.zipWithIndex.map { (d, i) =>
      if (i == cursor) {
        update(d)
      } else {
        d
      }
    },
  )
}

case class Device(
    name: String,
    description: String,
    mute: Boolean,
    running: Boolean,
    volume: Int,
) {
  def toggleMute: Device = copy(mute = !mute)
  def changeVolume(diff: Int): Device =
    copy(volume = Math.max(0, volume + diff))
}

def getAverageVolume(): Option[Int] = {
  val output = "pactl get-sink-volume @DEFAULT_SINK@".!!
  val volumes =
    extractVolumeRegex.findAllMatchIn(output).map(_.group(1).toInt).toSeq

  if (volumes.isEmpty) {
    None
  } else {
    Some(volumes.sum / volumes.length)
  }
}

def getIsMute(): Boolean = {
  "pactl get-sink-mute @DEFAULT_SINK@".!!.contains("yes")
}

def getSoundState(cursor: Int): SoundState = {
  val devices = getDeviceNames()
  SoundState(
    volume = getAverageVolume().getOrElse(0),
    mute = getIsMute(),
    devices = getDeviceNames(),
    cursor = cursor,
  )
}

def changeVolume(name: String, diff: Int): Unit = {
  val signedDiff = if (diff >= 0) {
    s"+${diff}"
  } else {
    s"-${-diff}"
  }

  s"pactl set-sink-volume ${name} ${signedDiff}%".!
}

def changeMute(name: String): Unit = {
  s"pactl set-sink-mute ${name} toggle".!
}

def getDeviceNames(): Seq[Device] = {
  case class Volume(
      `value_percent`: String,
  ) derives Decoder {
    def value: Int = `value_percent` match {
      case s"${v}%" =>
        v.toInt
    }
  }
  case class Volumes(
      `front-left`: Volume,
      `front-right`: Volume,
  ) derives Decoder {
    def averageVolume = {
      (`front-left`.value + `front-right`.value) / 2
    }
  }
  case class JsonDevice(
      name: String,
      description: String,
      mute: Boolean,
      state: String,
      volume: Volumes,
  ) derives Decoder {
    def averageVolume = volume.averageVolume
    def isSelected = state == "RUNNING"

    def toDevice: Device = Device(
      name = name,
      description = description,
      mute = mute,
      running = isSelected,
      volume = averageVolume,
    )
  }

  val res = "pactl -f json list sinks".!!
  val parsed = decode[Seq[JsonDevice]](res)
  parsed.right.get.map(_.toDevice).sortBy(_.description)
}

def renderWhen(render: Boolean)(text: String) = {
  if (render) {
    text
  } else {
    " " * text.size
  }
}

def changeDefaultSink(name: String) = {
  s"pactl set-default-sink ${name}".!
}

def stirDefaultSink(names: Seq[String]): Unit = boundary {
  val n = names.length
  if (n == 0) {
    break()
  }

  val random = new Random()
  (0 to 20).foreach { _ =>
    val i = random.nextInt(n)
    changeDefaultSink(names(i))
  }
}

object SoundChangerApp extends layoutz.LayoutzApp[SoundState, String] {
  import layoutz.*

  override def init: (SoundState, Cmd[String]) = getSoundState(0)

  override def update(
      msg: String,
      state: SoundState,
  ): (SoundState, Cmd[String]) = {
    msg
      .match {
        case "right" =>
          changeVolume(state.selectedDevice.name, +1)
          state.updateSelected(_.changeVolume(+1))
        case "left" =>
          changeVolume(state.selectedDevice.name, -1)
          state.updateSelected(_.changeVolume(-1))
        case "up" =>
          state.copy(cursor = state.cursor - 1)
        case "down" =>
          state.copy(cursor = state.cursor + 1)
        case "mute" =>
          changeMute(state.selectedDevice.name)
          state.updateSelected(_.toggleMute)
        case "change" =>
          changeDefaultSink(state.selectedDevice.name)
          getSoundState(state.cursor)
        case "tick" => getSoundState(state.cursor)
        case "stir" =>
          stirDefaultSink(state.devices.map(_.name))
          getSoundState(state.cursor)
        case _ => state
      }
      .pipe { s =>
        s.copy(
          cursor = Math.clamp(s.cursor, 0, s.devices.size - 1),
        )
      }
  }

  override def subscriptions(state: SoundState): Sub[String] =
    Sub.batch(
      Sub.time.everyMs(1000, "tick"),
      Sub.onKeyPress {
        case Key.Char('k') => Some("up")
        case Key.Char('j') => Some("down")
        case Key.Char('h') => Some("left")
        case Key.Char('l') => Some("right")
        case Key.Char('m') => Some("mute")
        case Key.Char('c') => Some("change")
        case Key.Char('s') => Some("stir")
        case _             => None
      },
    )
  override def view(state: SoundState): Element = {

    def renderDevice(device: Device, cursor: Boolean) = {
      columns(
        renderWhen(cursor)(" => "),
        "[" + renderWhen(device.running)("X") + "]: ",
        inlineBar(
          if (device.mute) " Mute " else "Unmute",
          device.volume.toDouble / 100,
        ),
        device.description,
      )
    }

    layout(
      state.devices.zipWithIndex
        .map((device, index) => renderDevice(device, state.cursor == index))*,
    )
  }
}

def run(args: Array[String]): Unit = {
  SoundChangerApp.run(
    quitKey = layoutz.Key.Char('q'),
  )
}
