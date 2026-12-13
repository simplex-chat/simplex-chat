package chat.simplex.app

import chat.simplex.common.model.*
import chat.simplex.common.views.chat.item.*
import chat.simplex.common.views.helpers.ParsedFormattedText
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import kotlin.test.*

private val phone = FoldLimits(maxLines = 24, shownLines = 16, lineChars = 32)

private val longLink = "https://example.com/" + "a".repeat(60)

class ReadMoreTest {
  @Test
  fun foldsOver24LinesTo16() {
    assertNull(fold(lines(1..24)))
    assertEquals(lines(1..16), drawn(fold(lines(1..25))))
  }

  @Test
  fun cutsLongLineAfterLastWord() {
    val words = (1..130).joinToString(" ") { "word$it" }
    assertEquals((1..74).joinToString(" ") { "word$it" } + "…", drawn(fold(words)))
  }

  @Test
  fun foldsListByEntries() {
    val f = assertNotNull(fold("# Steps\n" + (1..30).joinToString("\n") { "- step $it" }))
    assertEquals(2, f.markdownBlocks?.size)
    assertEquals(15, (f.markdownBlocks?.last() as MarkdownBlock.ItemList).items.size)
    assertTrue(drawn(f).endsWith("step 15"))
  }

  @Test
  fun foldsCodeBlockByLines() {
    assertEquals("\n" + codeLines(100..114), drawn(fold("```\n" + codeLines(100..129) + "\n```")))
  }

  @Test
  fun foldsTableByRows() {
    val f = assertNotNull(fold("| n | value |\n|---|---|\n" + (1..30).joinToString("\n") { "| $it | v$it |" }))
    val table = f.markdownBlocks?.single() as MarkdownBlock.Table
    assertEquals(2 to 14, table.header.size to table.rows.size)
  }

  @Test
  fun countsSimplexLinkAsDescription() {
    assertNull(fold(recordedMarkdown().keys.single { it.startsWith("https://simplex.chat/invitation") }))
  }

  @Test
  fun cutsBeforeLinkInsideLine() {
    assertEquals(lines(1..15) + "\nsee…", drawn(fold(lines(1..15) + "\nsee " + longLink + "\n" + lines(1..10))))
  }

  @Test
  fun cutsAfterLineBeforeLinkAtCut() {
    assertEquals(lines(1..15), drawn(fold(lines(1..15) + "\n" + longLink + " end\n" + lines(1..10))))
  }

  @Test
  fun keepsFirstLinkWhole() {
    val link = "https://example.com/" + "a".repeat(800)
    assertEquals("$link…", drawn(fold("$link end")))
  }

  @Test
  fun desktopLinesHave80Characters() = recorded("updates/group-read-more") { events ->
    val limits = events.mapNotNull { (it.result as? CR.NewChatItems)?.chatItems?.single()?.chatItem }.map { foldLimits(it.meta) }
    assertEquals(listOf(24 to 16, 24 to 16, 8 to 4, 8 to 4, 24 to 16), limits.map { it.maxLines to it.shownLines })
    assertEquals(setOf(80), limits.map { it.lineChars }.toSet())
    assertNull(fold((1..130).joinToString(" ") { "word$it" }, limits.first()))
  }

  private fun fold(text: String, limits: FoldLimits = phone): ShownText? {
    val parsed = recordedMarkdown()[text] ?: fail("not recorded: ${text.take(40)}")
    return foldedText(ShownText(parsed.formattedText ?: FormattedText.plain(text), parsed.markdownBlocks), limits) {
      segmentDisplayText(it, null, SimplexLinkMode.DESCRIPTION)
    }
  }

  private fun drawn(text: ShownText?): String =
    assertNotNull(text).formattedText.joinToString("") { segmentDisplayText(it, null, SimplexLinkMode.DESCRIPTION) }

  private fun lines(range: IntRange): String = range.joinToString("\n") { "line $it" }

  private fun codeLines(range: IntRange): String = range.joinToString("\n") { "$it" + "x".repeat(97) }

  private fun recordedMarkdown(): Map<String, ParsedFormattedText> =
    Json.parseToJsonElement(fixtureText("read-more")).jsonObject.getValue("markdown").jsonObject
      .mapValues { (_, parsed) -> json.decodeFromString(ParsedFormattedText.serializer(), parsed.toString()) }
}
