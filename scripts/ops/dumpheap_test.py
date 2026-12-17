#!/usr/bin/env python3
"""dumpheap.py's pure halves: the namespace pid it reads from /proc/<pid>/status and the attach
protocol v1 request it writes, and `attach`'s own sequence over a fake Node (the real one needs a Linux node and a
live HotSpot JVM, which no test layer here reaches). Run: python3 scripts/ops/dumpheap_test.py"""
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parent))
import dumpheap  # noqa: E402


class DumpheapTest(unittest.TestCase):
    def test_a_containers_jvm_is_the_last_nspid(self):
        self.assertEqual(dumpheap.ns_pid("Name:\tjava\nPid:\t812345\nNSpid:\t812345\t1\nPPid:\t812300\n"), 1)
        self.assertEqual(dumpheap.ns_pid("NSpid:\t4242\n"), 4242)

    def test_without_nspid_the_namespace_pid_is_1(self):
        self.assertEqual(dumpheap.ns_pid("Name:\tjava\n"), 1)

    def test_a_request_is_version_command_and_exactly_three_arguments(self):
        self.assertEqual(dumpheap.request("dumpheap", "/data/heapdumps/x.hprof", "-live"),
                         b"1\0dumpheap\0/data/heapdumps/x.hprof\0-live\0\0")
        self.assertEqual(dumpheap.request("inspectheap", "-live"), b"1\0inspectheap\0-live\0\0\0")


class FakeNode:
    """A Node that records what attach asked of it; the listener's socket appears after `polls_until_ready` pauses."""

    def __init__(self, socket_there, polls_until_ready=0, reply="ok"):
        self.socket_there, self.polls_until_ready, self.reply = socket_there, polls_until_ready, reply
        self.log = []

    def status_text(self, host_pid):
        self.log.append(("status", host_pid))
        return "NSpid:\t812345\t1\n"

    def exists(self, path):
        return self.socket_there

    def start_listener(self, host_pid, triggers):
        self.log.append(("start", host_pid, tuple(triggers)))

    def deadline(self, wait_s):
        self.log.append(("wait", wait_s))
        return wait_s

    def arrived(self, sock_path, deadline):
        return self.polls_until_ready <= 0

    def pause(self):
        self.polls_until_ready -= 1
        self.log.append(("pause",))

    def remove_all(self, paths):
        self.log.append(("remove", tuple(paths)))

    def converse(self, sock_path, payload):
        self.log.append(("converse", sock_path, payload))
        if self.reply is None:
            raise OSError("refused")
        return self.reply


class AttachTest(unittest.TestCase):
    SOCK = "/proc/7/root/tmp/.java_pid1"
    TRIGGERS = ("/proc/7/cwd/.attach_pid1", "/proc/7/root/tmp/.attach_pid1")

    def test_a_listener_already_up_is_talked_to_without_a_signal(self):
        node = FakeNode(socket_there=True)
        self.assertEqual("ok", dumpheap.attach(node, 7, b"p"))
        self.assertEqual([("status", 7), ("converse", self.SOCK, b"p"), ("remove", self.TRIGGERS)], node.log)

    def test_an_absent_listener_is_started_and_waited_for_until_its_socket_is_there(self):
        node = FakeNode(socket_there=False, polls_until_ready=2)
        self.assertEqual("ok", dumpheap.attach(node, 7, b"p", wait_s=5))
        self.assertEqual([("status", 7), ("start", 7, self.TRIGGERS), ("wait", 5), ("pause",), ("pause",),
                          ("converse", self.SOCK, b"p"), ("remove", self.TRIGGERS)], node.log)

    def test_the_trigger_files_are_removed_when_the_conversation_fails(self):
        node = FakeNode(socket_there=True, reply=None)
        with self.assertRaises(OSError):
            dumpheap.attach(node, 7, b"p")
        self.assertEqual(("remove", self.TRIGGERS), node.log[-1])


if __name__ == "__main__":
    unittest.main()
