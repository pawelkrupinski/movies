import Foundation

/// The `synopsis` carries a tiny markdown subset — `**bold**`, `*italic*` (and
/// `***both***`) — plus `\n`/`\n\n` paragraph breaks, emitted server-side by
/// `SynopsisProse.blockText`. Render it as an `AttributedString` that PRESERVES
/// the whitespace/newlines and only applies the inline bold/italic —
/// `.inlineOnlyPreservingWhitespace` does both (the default markdown syntax
/// would collapse the paragraph breaks). Falls back to the raw string if
/// parsing ever throws.
///
/// The markdown parse is gated to Apple platforms: `KinowoCore`'s `swift test`
/// runs on Linux in CI, whose swift-corelibs-foundation lacks
/// `AttributedString.MarkdownParsingOptions`. The app only ever runs on
/// iOS/macOS, so the Linux build just falls back to the plain string.
enum SynopsisMarkdown {
    static func attributed(_ s: String) -> AttributedString {
        #if canImport(Darwin)
        return AppLog.attempt("synopsis markdown") {
            try AttributedString(
                markdown: s,
                options: AttributedString.MarkdownParsingOptions(
                    interpretedSyntax: .inlineOnlyPreservingWhitespace
                )
            )
        } ?? AttributedString(s)
        #else
        return AttributedString(s)
        #endif
    }
}
