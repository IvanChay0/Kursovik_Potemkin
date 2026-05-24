import java.time.{LocalDateTime, Duration}
import java.time.format.DateTimeFormatter
import scala.util.Try

case class DeadlineStatus(
                           message: String,
                           urgencyClass: String,
                           hoursLeft: Long,
                           secondsLeft: Long
                         )

object TimeUtils {
  private val formatterWithSeconds = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")
  private val formatterWithoutSeconds = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm")

  
  def parseDateTime(input: String): Option[LocalDateTime] = {
    List(
      Try(LocalDateTime.parse(input, formatterWithSeconds)),
      Try(LocalDateTime.parse(input, formatterWithoutSeconds)),
      Try(LocalDateTime.parse(input.replace("T", " ") + ":00", formatterWithSeconds)),
      Try(LocalDateTime.parse(input.replace("T", " "), formatterWithoutSeconds))
    ).collectFirst { case scala.util.Success(dt) => dt }
  }

  
  def getDeadlineStatus(deadline: LocalDateTime, now: LocalDateTime): DeadlineStatus = {
    val duration = Duration.between(now, deadline)
    val secondsLeft = duration.getSeconds
    val minutesLeft = secondsLeft / 60
    val hoursLeft = secondsLeft / 3600

    val (message, urgencyClass) = if (secondsLeft < 0) {
      val absMinutes = Math.abs(minutesLeft)
      if (absMinutes < 60) (s"ПРОСРОЧЕНО! ${absMinutes} мин. назад", "overdue")
      else if (Math.abs(hoursLeft) < 24) (s"ПРОСРОЧЕНО! ${Math.abs(hoursLeft)} ч. назад", "overdue")
      else (s"ПРОСРОЧЕНО! ${Math.abs(hoursLeft) / 24} дн. назад", "overdue")
    } else if (minutesLeft < 60) {
      if (minutesLeft <= 5) ("Срочно! Меньше 5 минут", "critical")
      else if (minutesLeft <= 15) ("Срочно! Меньше 15 минут", "critical")
      else (s"Срочно! Осталось ${minutesLeft} мин.", "critical")
    } else if (hoursLeft < 3) {
      (s"Скоро дедлайн! ${hoursLeft} ч.", "warning")
    } else if (hoursLeft < 24) {
      (s"Сегодня! ${hoursLeft} ч.", "today")
    } else {
      val days = hoursLeft / 24
      (s"Есть время! ${days} дн.", "normal")
    }

    DeadlineStatus(message, urgencyClass, hoursLeft, secondsLeft)
  }

  
  def formatDateTime(dateTime: LocalDateTime): String =
    dateTime.format(formatterWithoutSeconds)
}