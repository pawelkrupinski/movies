"""THE JVM EVERY IDENTITY TOOL RUNS IN, for the Python tools (scripts/lib; stdlib only): scripts/identity-tools's
IDENTITY_LOCALE and IDENTITY_SBT. English number formats ("0.97", never "0,97": the reports and the weights the JVM
writes are read back as text), and a `java` the tool starts itself headless (on macOS a JVM touching AWT without it
registers as a foreground app and steals focus).

  SBT + (heap, "-batch", command)    sbt in that locale (headless from .jvmopts)
  JAVA_OPTIONS                       the locale and headless options for a `java` started directly
  java_words(cpu_option)             IDENTITY_JAVA: `java` and its options, one word each"""
from __future__ import annotations

LOCALE = ("-Duser.language=en", "-Duser.country=US")
SBT = ("sbt", *(f"-J{option}" for option in LOCALE))
JAVA_OPTIONS = ("-Djava.awt.headless=true", *LOCALE)
JAVA = ("java", "-Xmx6g", *LOCALE, "-Djava.awt.headless=true", "--sun-misc-unsafe-memory-access=allow")


def java_words(cpu_option: str = "") -> list[str]:
    """THE JVM EVERY IDENTITY TOOL RUNS IN (scripts/identity-tools's IDENTITY_JAVA): `java` with a heap, the locale and
    headless options, and the JVM option sizing it for its share of the cores (scripts/jvm-gate cpu-options: none, or one)."""
    return [*JAVA, *([cpu_option] if cpu_option else [])]
