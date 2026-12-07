"""THE NO-`synchronized` MEASURE (scripts/nosync-report, nosync_report.py): per JVM source file, how many times the code
takes a monitor -- `synchronized` (a Scala block or `.synchronized`, a Kotlin `synchronized(` or `@Synchronized`, a Java
modifier or block) and `wait` / `notify` / `notifyAll` called on one. Comments and string / character literals are blanked
first, so a word in prose or a message counts nothing. Four more kinds, each admitted only by
`Design: <why>`: `lock-use` (locks constructed: for when no atomic structure makes sense), `volatile-use`
(`@volatile` as hand-rolled coordination), `sleep-use` and `thread-new` (`new Thread(`, `Thread.ofPlatform()`, `Thread.ofVirtual()`, `Thread.startVirtualThread`) and `thread-local` (`ThreadLocal`, `InheritableThreadLocal`, `scala.util.DynamicVariable`: the owner, 2026-12-06, pass the value down). The owner's rule (2026-12-01): never `synchronized`; use
java.util.concurrent structures, a queue drained by one writer, or at the very least a ReentrantLock.

`sleep-use` is THE ONE SLEEP RULE for every JVM source (main, test, it, page, fixtures, testkit, Android, the build):
`Thread.sleep` called or passed (`sleep: Long => Unit = Thread.sleep` hides one), `TimeUnit.X.sleep(…)` and a bare
`MILLISECONDS.sleep(…)`. It is held by exception rows (test/resources/sleep-exceptions.tsv, nosync_report.py), not a
frozen count: production waits on the one adapter, tools.Sleep, which the roots hand down."""
from __future__ import annotations

import re
from typing import Dict, List, Tuple

Row = Tuple[str, str, int]
SUFFIXES = (".scala", ".kt", ".kts", ".java")
KIND = "sync-use"
LOCK_KIND = "lock-use"
VOLATILE_KIND = "volatile-use"
SLEEP_KIND = "sleep-use"
THREAD_KIND = "thread-new"
THREAD_LOCAL_KIND = "thread-local"
DESIGN_KINDS = (LOCK_KIND, VOLATILE_KIND, SLEEP_KIND, THREAD_KIND, THREAD_LOCAL_KIND)  # what a `Design: <why>` trailer may add; sync-use nothing
KINDS = (KIND,) + DESIGN_KINDS
VOLATILE = re.compile(r"(?<![\w$])@?[Vv]olatile\b")                                    # @volatile, @Volatile, Java's modifier: hand-rolled coordination
SLEEP = re.compile(r"(?<![\w$])Thread\s*\.\s*sleep\b"                                    # Thread.sleep, called or passed
                   r"|(?<![\w$])(?:TimeUnit\s*\.\s*)?(?:NANOSECONDS|MICROSECONDS|MILLISECONDS|SECONDS|MINUTES)\s*\.\s*sleep\s*\(")
THREAD = re.compile(r"(?<![\w$.])(?:new\s+)?Thread\s*\("                                 # a hand-managed thread (an executor owns them): new Thread(...),
                    r"|(?<![\w$])Thread\s*\.\s*(?:ofPlatform|ofVirtual|startVirtualThread)\b")  # or the builders that make one just the same
LOCK = re.compile(r"(?<![\w$])(?:ReentrantReadWriteLock|ReentrantLock|StampedLock)\s*\(")  # a lock CONSTRUCTED: one row per lock, not per .lock() call
THREAD_LOCAL = re.compile(r"(?<![\w$])(?:Inheritable)?ThreadLocal\b"                         # a hidden per-thread argument: pass the value down instead
                          r"|(?<![\w$])DynamicVariable\b"                                    # (ThreadLocalRandom is a different word and counts nothing)
                          r"|(?<![\w$])Thread\s*\.\s*currentThread\s*\(\s*\)\s*\.\s*(?:getId|threadId)\b"  # state keyed by the thread's id ...
                          r"|\b(?:put|putIfAbsent|get|getOrElse|contains|add|remove|compute|computeIfAbsent|merge|update)\s*\(\s*Thread\s*\.\s*currentThread\s*(?:\(\s*\))?\s*[,)]")  # ... or by the thread itself: ThreadLocal in disguise
PATTERNS = {LOCK_KIND: LOCK, VOLATILE_KIND: VOLATILE, SLEEP_KIND: SLEEP, THREAD_KIND: THREAD, THREAD_LOCAL_KIND: THREAD_LOCAL}
USE = re.compile(
    r"(?<![\w$])@?[Ss]ynchronized\b"                                          # synchronized { }, x.synchronized, synchronized(, @Synchronized
    r"|\.(?:wait|notify|notifyAll)\s*\((?!\s*Until\b)"                      # a monitor's wait / notify, called on something (UiDevice.wait(Until.x) is no monitor)
    r"|(?<![\w.$])(?:wait|notify|notifyAll)\s*\(\s*(?:\d+L?)?\s*\)")          # ... or on this, bare: wait(), wait(100), notifyAll()


def holds(path: str) -> bool:
    return path.endswith(SUFFIXES)


def blanked(text: str) -> str:
    """The text with every comment and every string or character literal replaced by spaces (newlines kept)."""
    out: List[str] = []
    i = 0
    while i < len(text):
        end = _skipped_end(text, i)
        out.append("".join(c if c == "\n" else " " for c in text[i:end]) if end > i else text[i])
        i = max(end, i + 1)
    return "".join(out)


def _skipped_end(text: str, i: int) -> int:
    """Past the comment or literal opening at `i`; `i` itself when none opens there."""
    if text.startswith("//", i):
        end = text.find("\n", i)
        return len(text) if end < 0 else end
    if text.startswith("/*", i):
        return _block_end(text, i)
    if text.startswith('"""', i):
        return _triple_end(text, i)
    if text[i] == '"':
        return _quoted_end(text, i, '"')
    return _char_literal_end(text, i) if text[i] == "'" else i


def _triple_end(text: str, start: int) -> int:
    """Past the triple-quoted string opening at `start` (its closing run may be 4+ quotes)."""
    end = text.find('"""', start + 3)
    if end < 0:
        return len(text)
    end += 3
    while end < len(text) and text[end] == '"':
        end += 1
    return end


def _block_end(text: str, start: int) -> int:
    """Past the block comment opening at `start`; Scala and Kotlin nest them."""
    depth, i = 0, start
    while i < len(text):
        pair = text[i:i + 2]
        if pair == "/*":
            depth, i = depth + 1, i + 2
        elif pair == "*/":
            depth, i = depth - 1, i + 2
            if depth == 0:
                return i
        else:
            i += 1
    return len(text)


def _quoted_end(text: str, start: int, quote: str) -> int:
    """Past the closing `quote` of the single-line string opening at `start` (escapes skipped; a newline ends it)."""
    i = start + 1
    while i < len(text) and text[i] not in (quote, "\n"):
        i += 2 if text[i] == "\\" else 1
    return min(i + 1, len(text))


def _char_literal_end(text: str, start: int) -> int:
    """Past the character literal opening at `start` (`'x'`, `'\\n'`, `'\\u0041'`), `start` when it is no literal."""
    match = re.compile(r"'(?:\\u[0-9a-fA-F]{4}|\\.|[^'\\\n])'").match(text, start)
    return match.end() if match else start


def uses(text: str) -> int:
    return len(USE.findall(blanked(text)))


def count_of(kind: str, path: str, text: str) -> int:
    """How many `kind` uses the file holds (comments and literals blanked)."""
    return len((USE if kind == KIND else PATTERNS[kind]).findall(blanked(text)))


def rows(sources: Dict[str, str]) -> List[Row]:
    """`(kind, path, count)` for every kind and every file with at least one."""
    return [(kind, path, n) for kind in KINDS for path, text in sorted(sources.items())
            if (n := count_of(kind, path, text)) > 0]
