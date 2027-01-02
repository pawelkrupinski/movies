package pl.kinowo.ui.common

import androidx.compose.ui.text.AnnotatedString
import androidx.compose.ui.text.SpanStyle
import androidx.compose.ui.text.buildAnnotatedString
import androidx.compose.ui.text.font.FontStyle
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.withStyle

/**
 * The synopsis arrives over `/api/details` carrying a tiny markdown subset —
 * `**bold**`, `*italic*` (and `***both***`) — plus `\n`/`\n\n` paragraph breaks,
 * emitted server-side by `SynopsisProse.blockText`. Compose has no markdown
 * renderer, so parse the inline emphasis into an [AnnotatedString] with
 * bold/italic spans; newlines pass through untouched (the `Text` renders them).
 *
 * The markers are always balanced pairs as emitted by the scraper, so a simple
 * toggle scan is enough: `**` flips bold, `*` flips italic, `***` flips both.
 */
object SynopsisMarkdown {
    fun annotated(s: String): AnnotatedString = buildAnnotatedString {
        for (segment in segments(s)) appendSegment(segment)
    }

    private enum class Emphasis { Bold, Italic }

    /** A run of text under one emphasis state. */
    private class Segment(val text: String, val emphasis: Set<Emphasis>)

    private fun segments(s: String): List<Segment> {
        val out = mutableListOf<Segment>()
        var emphasis = emptySet<Emphasis>()
        val buf = StringBuilder()

        fun flush() {
            if (buf.isEmpty()) return
            out += Segment(buf.toString(), emphasis)
            buf.setLength(0)
        }

        var i = 0
        while (i < s.length) {
            when {
                s.startsWith("**", i) -> { flush(); emphasis = emphasis.toggled(Emphasis.Bold); i += 2 }
                s[i] == '*'           -> { flush(); emphasis = emphasis.toggled(Emphasis.Italic); i += 1 }
                else                  -> { buf.append(s[i]); i += 1 }
            }
        }
        flush()
        return out
    }

    private fun Set<Emphasis>.toggled(mark: Emphasis): Set<Emphasis> = if (mark in this) this - mark else this + mark

    private fun AnnotatedString.Builder.appendSegment(segment: Segment) {
        if (segment.emphasis.isNotEmpty()) {
            withStyle(
                SpanStyle(
                    fontWeight = if (Emphasis.Bold in segment.emphasis) FontWeight.Bold else null,
                    fontStyle = if (Emphasis.Italic in segment.emphasis) FontStyle.Italic else null,
                )
            ) { append(segment.text) }
        } else {
            append(segment.text)
        }
    }
}
