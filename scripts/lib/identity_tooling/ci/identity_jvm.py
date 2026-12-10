"""THE JVM EVERY IDENTITY TOOL RUNS IN, for the Python tools (scripts/lib; stdlib only): scripts/identity-tools's
IDENTITY_LOCALE and IDENTITY_SBT. English number formats ("0.97", never "0,97": the reports and the weights the JVM
writes are read back as text), and a `java` the tool starts itself headless (on macOS a JVM touching AWT without it
registers as a foreground app and steals focus).

  SBT + (heap, "-batch", command)    sbt in that locale (headless from .jvmopts)
  JAVA_OPTIONS                       the locale and headless options for a `java` started directly
  java_words(cpu_option)             IDENTITY_JAVA: `java` and its options, one word each
  crash_report_options(report)       sbt's options writing a HotSpot crash's report (and replay data) to a named file
  crash_summary(report_text)         where that report says the JVM died: its frame and the method being compiled"""
from __future__ import annotations

LOCALE = ("-Duser.language=en", "-Duser.country=US")
SBT = ("sbt", *(f"-J{option}" for option in LOCALE))
JAVA_OPTIONS = ("-Djava.awt.headless=true", *LOCALE)
JAVA = ("java", "-Xmx6g", *LOCALE, "-Djava.awt.headless=true", "--sun-misc-unsafe-memory-access=allow")


def java_words(cpu_option: str = "") -> list[str]:
    """THE JVM EVERY IDENTITY TOOL RUNS IN (scripts/identity-tools's IDENTITY_JAVA): `java` with a heap, the locale and
    headless options, and the JVM option sizing it for its share of the cores (scripts/jvm-gate cpu-options: none, or one)."""
    return [*JAVA, *([cpu_option] if cpu_option else [])]


def crash_report_options(report: str) -> tuple[str, ...]:
    """sbt's JVM options writing a HotSpot crash's report to `report` and its compiler-replay data to `report.replay`,
    not to the working directory, which a check's checkout takes with it (Identity takes #17 and #768)."""
    return (f"-J-XX:ErrorFile={report}", f"-J-XX:ReplayDataFile={report}.replay")


def crash_summary(report_text: str) -> str:
    """Where a HotSpot crash report says the JVM died: `in <frame>`, then `; compiling: <task>` when the compiler was
    at work; "" when the text is no crash report."""
    lines = report_text.split("\n")

    def after(heading: str) -> str:
        found = [n for n, line in enumerate(lines) if line.startswith(heading)]
        return lines[found[0] + 1] if found and found[0] + 1 < len(lines) else ""

    if not any(line.startswith("# A fatal error has been detected") for line in lines):
        return ""
    frame = after("# Problematic frame:").lstrip("#").lstrip(" ")
    task = after("Current CompileTask:")
    return f"in {frame or 'an unnamed frame'}" + (f"; compiling: {task}" if task else "")
