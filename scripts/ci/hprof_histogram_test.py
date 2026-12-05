#!/usr/bin/env python3
"""hprof_histogram.py over a heap dump built record by record in the HPROF 1.0.2 layout HotSpot writes: every
sub-record kind a HotSpot dump holds, so a misread length shows as a wrong count or a refused record.
Run: python3 scripts/ci/hprof_histogram_test.py"""
import os
import struct
import sys
import unittest

sys.dont_write_bytecode = True
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import hprof_histogram  # noqa: E402


def identifier(value: int) -> bytes:
    return struct.pack(">Q", value)


def record(tag: int, body: bytes) -> bytes:
    return struct.pack(">BII", tag, 0, len(body)) + body


def utf8(string_id: int, text: str) -> bytes:
    return record(0x01, identifier(string_id) + text.encode())


def load_class(class_id: int, name_id: int) -> bytes:
    return record(0x02, struct.pack(">I", 1) + identifier(class_id) + struct.pack(">I", 0) + identifier(name_id))


def class_dump(class_id: int) -> bytes:
    fixed = bytes([0x20]) + identifier(class_id) + struct.pack(">I", 0) + identifier(0) * 6 + struct.pack(">I", 24)
    constants = struct.pack(">H", 2) + struct.pack(">HB", 1, 10) + struct.pack(">i", 7) \
        + struct.pack(">HB", 2, 2) + identifier(99)
    statics = struct.pack(">H", 2) + identifier(40) + bytes([11]) + struct.pack(">q", 1) \
        + identifier(41) + bytes([2]) + identifier(98)
    fields = struct.pack(">H", 2) + identifier(42) + bytes([2]) + identifier(43) + bytes([4])
    return fixed + constants + statics + fields


def instance(object_id: int, class_id: int, field_bytes: int) -> bytes:
    return bytes([0x21]) + identifier(object_id) + struct.pack(">I", 0) + identifier(class_id) \
        + struct.pack(">I", field_bytes) + b"\x00" * field_bytes


def object_array(object_id: int, class_id: int, elements: int) -> bytes:
    return bytes([0x22]) + identifier(object_id) + struct.pack(">II", 0, elements) + identifier(class_id) \
        + identifier(0) * elements


def byte_array(object_id: int, elements: int) -> bytes:
    return bytes([0x23]) + identifier(object_id) + struct.pack(">IIB", 0, elements, 8) + b"\x01" * elements


def roots() -> bytes:
    return (bytes([0xFF]) + identifier(1) + bytes([0x01]) + identifier(1) + identifier(2)
            + bytes([0x02]) + identifier(1) + struct.pack(">II", 0, 0) + bytes([0x03]) + identifier(1) + struct.pack(">II", 0, 0)
            + bytes([0x04]) + identifier(1) + struct.pack(">I", 0) + bytes([0x05]) + identifier(1)
            + bytes([0x06]) + identifier(1) + struct.pack(">I", 0) + bytes([0x07]) + identifier(1)
            + bytes([0x08]) + identifier(1) + struct.pack(">II", 0, 0))


def dump() -> bytes:
    header = b"JAVA PROFILE 1.0.2\0" + struct.pack(">IQ", 8, 0)
    names = utf8(10, "java/lang/String") + utf8(11, "[Ljava/lang/Object;") + load_class(100, 10) + load_class(101, 11)
    first = roots() + class_dump(100) + instance(1000, 100, 24) + instance(1001, 100, 24)
    second = object_array(2000, 101, 3) + byte_array(3000, 1000) + instance(1002, 555, 8)
    return header + names + record(0x1C, first) + record(0x1C, second) + record(0x2C, b"")


class HprofHistogramTest(unittest.TestCase):
    def test_every_class_counts_its_instances_and_bytes_largest_first(self):
        rows = hprof_histogram.read_histogram(dump())
        self.assertEqual([(row.name, row.instances, row.shallow_bytes) for row in rows], [
            ("byte[]", 1, 1016),
            ("java.lang.String", 2, 80),
            ("java.lang.Object[]", 1, 40),
            ("<class 0x22b>", 1, 24),
        ])

    def test_an_unknown_sub_record_is_refused_not_skipped(self):
        broken = dump().replace(bytes([0x23]) + identifier(3000), bytes([0x42]) + identifier(3000))
        with self.assertRaisesRegex(ValueError, "unknown heap dump sub-record 0x42"):
            hprof_histogram.read_histogram(broken)

    def test_internal_names_read_as_java_names(self):
        self.assertEqual(hprof_histogram.java_name("[[Lscala/Tuple2;"), "scala.Tuple2[][]")

    def test_the_table_ranks_by_bytes_with_totals(self):
        text = hprof_histogram.render("target/oom-1.hprof", hprof_histogram.read_histogram(dump()), 2)
        self.assertIn("oom-1.hprof (5 objects", text)
        self.assertIn("| `byte[]` |", text)
        self.assertNotIn("Object[]", text)


if __name__ == "__main__":
    unittest.main()
