#!/usr/bin/env python3
"""THE NO-synchronized MEASURE's tests (nosync_measure.py): every monitor use counts, a comment or a literal counts nothing."""
from __future__ import annotations

import os
import sys
import unittest

sys.path[:0] = [os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "ratchets_lib")]
import ratchets_path  # noqa: E402
ratchets_path.enable()
from ratchets import nosync_measure as measure  # noqa: E402


class NosyncMeasureTest(unittest.TestCase):
    def test_a_scala_block_and_a_receiver_call_each_count(self) -> None:
        self.assertEqual(2, measure.uses("def a = synchronized { x }\ndef b = lock.synchronized { y }\n"))

    def test_kotlin_and_java_forms_count(self) -> None:
        self.assertEqual(3, measure.uses("@Synchronized fun a() {}\nsynchronized(lock) { b() }\npublic synchronized void c() {}"))

    def test_wait_and_notify_on_a_monitor_count(self) -> None:
        self.assertEqual(4, measure.uses("lock.wait()\nlock.notifyAll()\nnotify()\nwait(100L)"))

    def test_a_ui_device_wait_until_is_no_monitor(self) -> None:
        self.assertEqual(0, measure.uses("device.wait(Until.hasObject(By.res(X)), 5000)"))

    def test_other_waits_count_nothing(self) -> None:
        self.assertEqual(0, measure.uses("latch.await()\nprocess.waitFor()\ndef waitForIt() = 1\nAwait.result(f, d)"))

    def test_comments_count_nothing(self) -> None:
        text = "// synchronized here\n/* a synchronized\n  /* nested synchronized */ still comment synchronized */\n/** lock.wait() */\nval a = 1\n"
        self.assertEqual(0, measure.uses(text))

    def test_code_after_a_comment_still_counts(self) -> None:
        self.assertEqual(1, measure.uses("/* note */ x.synchronized { y } // synchronized"))

    def test_strings_and_characters_count_nothing(self) -> None:
        text = 'val a = "no synchronized here"\nval b = """a\nsynchronized\n"""\nval c = \'"\'\nval d = "esc \\" synchronized"\n'
        self.assertEqual(0, measure.uses(text))

    def test_a_quote_character_literal_does_not_open_a_string(self) -> None:
        self.assertEqual(1, measure.uses("val q = '\"'\nsynchronized { x }\n"))

    def test_longer_names_are_no_use(self) -> None:
        self.assertEqual(0, measure.uses("Collections.synchronizedMap(m); val notSynchronized = 1; synchronizedPool()"))

    def test_rows_list_each_file_with_a_use_and_skip_the_rest(self) -> None:
        sources = {"a/B.scala": "x.synchronized { 1 }", "a/C.scala": "val x = 1", "a/D.kt": "@Synchronized fun f() {}"}
        self.assertEqual([("sync-use", "a/B.scala", 1), ("sync-use", "a/D.kt", 1)], measure.rows(sources))

    def test_a_lock_counts_where_it_is_constructed(self) -> None:
        text = "val a = ReentrantLock()\nval b = new ReentrantReadWriteLock(true)\nval c = StampedLock()\na.lock()\n// ReentrantLock()\n"
        self.assertEqual(3, measure.count_of("lock-use", "a.scala", text))

    def test_rows_carry_both_kinds(self) -> None:
        self.assertEqual([("sync-use", "a.scala", 1), ("lock-use", "a.scala", 1)],
                         measure.rows({"a.scala": "x.synchronized { 1 }\nval l = ReentrantLock()"}))

    def test_volatile_sleep_and_thread_construction_count(self) -> None:
        text = "@volatile var a = 1\nprivate volatile int b;\nThread.sleep(10)\nval t = new Thread(r)\nval u = Thread(r)\n// @volatile Thread.sleep(1)\n"
        found = {kind: measure.count_of(kind, "x/src/main/A.scala", text) for kind in measure.DESIGN_KINDS}
        self.assertEqual({"lock-use": 0, "volatile-use": 2, "sleep-use": 1, "thread-new": 2, "thread-local": 0}, found)

    def test_a_sleep_counts_in_every_tree_called_passed_or_through_time_unit(self) -> None:
        text = "Thread.sleep(10)\nsleep: Long => Unit = Thread.sleep,\nTimeUnit.SECONDS.sleep(1)\nMILLISECONDS.sleep(5)\nsleep(5)\n"
        self.assertEqual(4, measure.count_of("sleep-use", "x/src/test/A.scala", text))
        self.assertEqual(4, measure.count_of("sleep-use", "x/src/main/A.scala", text))

    def test_a_thread_factory_is_no_thread(self) -> None:
        self.assertEqual(0, measure.count_of("thread-new", "x/src/main/A.scala", "Executors.newThread(r); Thread.currentThread(); MyThread(r)"))

    def test_the_thread_builders_count_like_new_thread(self) -> None:
        text = ("Thread.ofPlatform().daemon().name(n).start(r)\nThread.ofVirtual().unstarted(r)\nThread.startVirtualThread(r)\n"
                "Thread . ofPlatform()\n// Thread.ofPlatform()\nval s = \"Thread.ofVirtual()\"\nmyThread.ofPlatform()\n")
        self.assertEqual(4, measure.count_of("thread-new", "x/src/test/A.scala", text))

    def test_thread_locals_count_but_a_thread_local_random_does_not(self) -> None:
        text = ("private val a = new ThreadLocal[String]\nval b = ThreadLocal.withInitial(() => 0)\nval c = new InheritableThreadLocal[Int]\n"
                "val d = new DynamicVariable(1)\nThreadLocalRandom.current()\n// ThreadLocal\nval s = \"DynamicVariable\"\n")
        self.assertEqual(4, measure.count_of("thread-local", "x/src/main/A.scala", text))

    def test_state_keyed_by_the_current_thread_counts_as_a_thread_local(self) -> None:
        text = ("private val a = new ConcurrentHashMap[Long, LongAdder]()\na.get(Thread.currentThread().threadId())\n"
                "seen.add(Thread.currentThread().getId)\nowners.put(Thread.currentThread, 1)\n"
                "Thread.currentThread().interrupt()\nowner.get eq Thread.currentThread\nnames.add(Thread.currentThread.getName)\n")
        self.assertEqual(3, measure.count_of("thread-local", "x/src/main/A.scala", text))

    MAIN = "common/src/main/scala/tools/A.scala"

    def test_a_suppression_with_no_why_counts_in_production_scala(self) -> None:
        text = "def a(@unused x: Int) = 1\n@nowarn(\"id=E235\")\ndef b = 1\n@annotation.nowarn\ndef c = 1\n"
        self.assertEqual(3, measure.count_of("unexplained-suppression", self.MAIN, text))

    def test_a_why_on_the_same_line_or_the_line_above_explains_it(self) -> None:
        text = ("def a(@unused x: Int) = 1 // a hook: subclasses override it and read the argument\n"
                "// Catching Throwable is the point here: the boundary logs and rethrows nothing\n@nowarn(\"id=E235\")\ndef b = 1\n"
                "/** A default for overriders; they use the parameter. */\ndef c(@unused y: Int) = 1\n")
        self.assertEqual(0, measure.count_of("unexplained-suppression", self.MAIN, text))

    def test_a_blank_line_or_code_above_is_no_why(self) -> None:
        text = "// about something else\n\n@nowarn\ndef a = 1\nval b = 2\n@unused val c = 3\n"
        self.assertEqual(2, measure.count_of("unexplained-suppression", self.MAIN, text))

    def test_a_token_of_a_comment_is_no_why(self) -> None:
        self.assertEqual(1, measure.count_of("unexplained-suppression", self.MAIN, "// TODO\n@unused val a = 1\n"))

    def test_an_import_a_comment_or_a_string_is_no_suppression(self) -> None:
        text = 'import scala.annotation.{nowarn, unused}\n// @unused a\nval s = "@nowarn"\n'
        self.assertEqual(0, measure.count_of("unexplained-suppression", self.MAIN, text))

    def test_only_production_scala_is_held(self) -> None:
        text = "@unused val a = 1\n"
        self.assertEqual([0, 0, 0, 1], [measure.count_of("unexplained-suppression", p, text) for p in
                                        ("common/src/test/scala/A.scala", "a/src/it/scala/A.scala", "x/src/main/java/A.java",
                                         "worker/src/main/scala/A.scala")])

    def test_rows_blank_each_file_once_for_every_kind(self) -> None:
        calls: list = []
        real = measure.blanked
        measure.blanked = lambda text: calls.append(text) or real(text)
        try:
            rows = measure.rows({"a/src/main/scala/A.scala": "x.synchronized { Thread.sleep(1) } // wait()\n",
                                 "b/B.kt": 'val s = "synchronized"\n'})
        finally:
            measure.blanked = real
        self.assertEqual([("sync-use", "a/src/main/scala/A.scala", 1), ("sleep-use", "a/src/main/scala/A.scala", 1)], rows)
        self.assertEqual(2, len(calls), "one blanking a file, not one a kind")

    def test_blanking_keeps_what_opens_no_comment_or_literal_and_newlines(self) -> None:
        self.assertEqual("a / b  ' c\n   \n  \n        \n x",
                         measure.blanked("a / b  ' c\n'y'\n\"q\n/* \"\" */\n x"))

    def test_every_jvm_suffix_is_held(self) -> None:
        self.assertEqual([True, True, True, True, False], [measure.holds(p) for p in ("a.scala", "a.kt", "a.kts", "a.java", "a.py")])


if __name__ == "__main__":
    unittest.main()
