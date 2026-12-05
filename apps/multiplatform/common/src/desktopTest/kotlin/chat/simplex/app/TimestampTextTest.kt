package chat.simplex.app

import chat.simplex.common.model.getTimestampDateText
import chat.simplex.common.model.getTimestampText
import chat.simplex.common.model.patternFormatter
import kotlinx.datetime.Clock
import kotlinx.datetime.Instant
import kotlinx.datetime.toJavaInstant
import java.time.ZoneId
import java.time.format.DateTimeFormatter
import java.util.Locale
import java.util.TimeZone
import kotlin.test.*
import kotlin.time.Duration.Companion.days

class TimestampTextTest {
  private val locale = Locale.getDefault()
  private val displayLocale = Locale.getDefault(Locale.Category.DISPLAY)
  private val formatLocale = Locale.getDefault(Locale.Category.FORMAT)
  private val timeZone = TimeZone.getDefault()

  @AfterTest
  fun tearDown() {
    Locale.setDefault(locale)
    Locale.setDefault(Locale.Category.DISPLAY, displayLocale)
    Locale.setDefault(Locale.Category.FORMAT, formatLocale)
    TimeZone.setDefault(timeZone)
  }

  @Test
  fun textIsAsFormattedByAPatternInEachLocaleAndTimeZone() {
    val now = Clock.System.now()
    val instants = listOf(now, now - 1.days, now - 40.days, now - 400.days, Instant.parse("2001-02-03T23:30:00Z"))
    for (zone in listOf("UTC", "America/Los_Angeles", "Asia/Kolkata", "Pacific/Kiritimati")) {
      TimeZone.setDefault(TimeZone.getTimeZone(zone))
      for (l in listOf(Locale.US, Locale.GERMANY, Locale("ru", "RU"), Locale.FRANCE, Locale.JAPAN, Locale("ar", "EG"), Locale.UK)) {
        Locale.setDefault(l)
        for (t in instants) {
          val time = t.toJavaInstant().atZone(ZoneId.systemDefault()).toLocalDateTime()
          val thisYear = now.toJavaInstant().atZone(ZoneId.systemDefault()).year == time.year
          val dateText = time.format(DateTimeFormatter.ofPattern("EEE")) + ", " + time.format(DateTimeFormatter.ofPattern(if (thisYear) "d MMM" else "d MMM yyyy"))
          assertEquals(dateText, getTimestampDateText(t), "$zone $l $t")
        }
        val past = Instant.parse("2001-02-03T23:30:00Z")
        val pastTime = past.toJavaInstant().atZone(ZoneId.systemDefault()).toLocalDateTime()
        val pastPattern = when (l.country) {
          "US" -> "M/dd/yy"
          "DE", "RU" -> "dd.MM.yy"
          else -> "dd/MM/yy"
        }
        assertEquals(pastTime.format(DateTimeFormatter.ofPattern(pastPattern)), getTimestampText(past), "$zone $l")
      }
    }
  }

  @Test
  fun formatterIsCreatedOncePerPatternAndFormatLocale() {
    Locale.setDefault(Locale.US)
    val us = patternFormatter("EEE")
    assertSame(us, patternFormatter("EEE"))
    assertEquals(Locale.US, us.locale)
    Locale.setDefault(Locale.Category.FORMAT, Locale.GERMANY)
    val de = patternFormatter("EEE")
    assertNotSame(us, de)
    assertSame(de, patternFormatter("EEE"))
    assertEquals(DateTimeFormatter.ofPattern("EEE").locale, de.locale)
    Locale.setDefault(Locale.US)
    assertSame(us, patternFormatter("EEE"))
  }
}
