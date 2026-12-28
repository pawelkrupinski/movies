"""A DATA FILE'S LINES (scripts/lib): `records(text)` splits a JSONL or TSV file our tools write on "\\n" alone. Pure, no IO:
the caller reads the text through its injected `Files`."""


def records(text: str) -> list[str]:
    """The lines of a data file's text, split on "\n" alone, the separator every writer of ours uses; a final newline ends
    the last line, it opens none. Never `str.splitlines()` for data: it also breaks on U+2028, U+2029, U+0085, \\r,
    \\x0b, \\x0c and \\x1c-\\x1e, which a scraped title keeps inside a JSON string or a TSV cell -- DE's "Geschichte des
    3-D-Films: 1953-2020<U+2029>Vom Festival ..." made a decisions JSONL and a drift scenario unreadable (Identity takes
    #1310, #1313)."""
    if not text:
        return []
    return (text[:-1] if text.endswith("\n") else text).split("\n")
