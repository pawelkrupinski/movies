#!/usr/bin/env python3
"""Which classes filled a JVM's heap: a class histogram (instances and approximate shallow bytes, largest first)
read from the HPROF heap dump `-XX:+HeapDumpOnOutOfMemoryError` writes.

A convergence leg's test JVM that runs out of heap writes `target/oom-*.hprof` and dies (Record scrape fixtures #232:
the UK order row, 4 GB, a 5.7 GB dump); the dump is far too large to keep as an artifact, so the leg prints this
histogram to its log and summary instead, and the next out-of-memory names what it held. Shallow bytes are the
dump's field or element bytes plus a 16-byte header each: an estimate, enough to rank.

Run:  python3 scripts/ci/hprof_histogram.py [--top N] <file.hprof>...
Test: python3 scripts/ci/hprof_histogram_test.py
"""
from __future__ import annotations

import argparse
import os
import struct
import sys
from dataclasses import dataclass
from typing import Dict, List, Sequence, Union

HERE = os.path.dirname(os.path.abspath(__file__))
sys.dont_write_bytecode = True
sys.path[:0] = [os.path.join(os.path.dirname(HERE), "lib")]
from seams.tool_files import Files  # noqa: E402

HEADER_BYTES = 16
UTF8, LOAD_CLASS, HEAP_DUMP, HEAP_DUMP_SEGMENT = 0x01, 0x02, 0x0C, 0x1C
CLASS_DUMP, INSTANCE_DUMP, OBJECT_ARRAY_DUMP, PRIMITIVE_ARRAY_DUMP = 0x20, 0x21, 0x22, 0x23
# The basic types' sizes; 2 (an object) is the dump's identifier size.
TYPE_SIZES = {4: 1, 5: 2, 6: 4, 7: 8, 8: 1, 9: 2, 10: 4, 11: 8}
PRIMITIVE_NAMES = {4: "boolean[]", 5: "char[]", 6: "float[]", 7: "double[]", 8: "byte[]", 9: "short[]",
                   10: "int[]", 11: "long[]"}
# The roots' sub-records: their body sizes in identifiers and 4-byte words.
ROOTS = {0xFF: (1, 0), 0x01: (2, 0), 0x02: (1, 2), 0x03: (1, 2), 0x04: (1, 1), 0x05: (1, 0), 0x06: (1, 1),
         0x07: (1, 0), 0x08: (1, 2)}
U1, U2, U4 = struct.Struct(">B"), struct.Struct(">H"), struct.Struct(">I")


ClassKey = Union[int, str]                           # a class object identifier, or a primitive array's name


@dataclass(frozen=True)
class ClassRow:
    name: str
    instances: int
    shallow_bytes: int


class HeapCounts:
    """Instances and bytes per class identifier (or primitive array name) as the heap dump's records are read."""

    def __init__(self, id_size: int) -> None:
        self.id_size = id_size
        self.identifier = struct.Struct(">I" if id_size == 4 else ">Q")
        self.strings: Dict[int, int] = {}            # string identifier -> offset of its UTF-8 bytes, with the length
        self.string_lengths: Dict[int, int] = {}
        self.class_names: Dict[int, int] = {}        # class object identifier -> its name's string identifier
        self.counts: Dict[ClassKey, List[int]] = {}    # class identifier or primitive array name -> [instances, bytes]

    def add(self, key: ClassKey, size: int) -> None:
        row = self.counts.setdefault(key, [0, 0])
        row[0] += 1
        row[1] += size + HEADER_BYTES


def read_histogram(dump: bytes) -> List[ClassRow]:
    """Every class's instances and shallow bytes, largest first."""
    start = dump.index(b"\0") + 1
    counts = HeapCounts(U4.unpack_from(dump, start)[0])
    offset = start + 12
    while offset < len(dump):
        tag, length = dump[offset], U4.unpack_from(dump, offset + 5)[0]
        body = offset + 9
        read_record(dump, counts, tag, body, length)
        offset = body + length
    return sorted((ClassRow(name_of(dump, counts, key), row[0], row[1]) for key, row in counts.counts.items()),
                  key=lambda row: (-row.shallow_bytes, row.name))


def read_record(dump: bytes, counts: HeapCounts, tag: int, body: int, length: int) -> None:
    id_size = counts.id_size
    if tag == UTF8:
        identifier = counts.identifier.unpack_from(dump, body)[0]
        counts.strings[identifier] = body + id_size
        counts.string_lengths[identifier] = length - id_size
    elif tag == LOAD_CLASS:
        class_id = counts.identifier.unpack_from(dump, body + 4)[0]
        counts.class_names[class_id] = counts.identifier.unpack_from(dump, body + 8 + id_size)[0]
    elif tag in (HEAP_DUMP, HEAP_DUMP_SEGMENT):
        read_heap_segment(dump, counts, body, body + length)


def read_heap_segment(dump: bytes, counts: HeapCounts, offset: int, end: int) -> None:
    id_size = counts.id_size
    while offset < end:
        kind = dump[offset]
        offset += 1
        if kind in ROOTS:
            identifiers, words = ROOTS[kind]
            offset += identifiers * id_size + words * 4
        elif kind == CLASS_DUMP:
            offset = skip_class_dump(dump, id_size, offset)
        elif kind == INSTANCE_DUMP:
            class_id = counts.identifier.unpack_from(dump, offset + id_size + 4)[0]
            size = U4.unpack_from(dump, offset + 2 * id_size + 4)[0]
            counts.add(class_id, size)
            offset += 2 * id_size + 8 + size
        elif kind == OBJECT_ARRAY_DUMP:
            elements = U4.unpack_from(dump, offset + id_size + 4)[0]
            counts.add(counts.identifier.unpack_from(dump, offset + id_size + 8)[0], elements * id_size)
            offset += 2 * id_size + 8 + elements * id_size
        elif kind == PRIMITIVE_ARRAY_DUMP:
            elements = U4.unpack_from(dump, offset + id_size + 4)[0]
            element_type = dump[offset + id_size + 8]
            counts.add(PRIMITIVE_NAMES[element_type], elements * TYPE_SIZES[element_type])
            offset += id_size + 9 + elements * TYPE_SIZES[element_type]
        else:
            raise ValueError(f"unknown heap dump sub-record 0x{kind:02x} at byte {offset - 1}")


def skip_class_dump(dump: bytes, id_size: int, offset: int) -> int:
    """The offset after a CLASS DUMP: its fixed part, the constant pool (index, type, value), the statics (name, type,
    value), then the instance fields (name, type)."""
    offset = skip_typed_values(dump, id_size, offset + 7 * id_size + 8, 2)
    offset = skip_typed_values(dump, id_size, offset, id_size)
    return offset + 2 + U2.unpack_from(dump, offset)[0] * (id_size + 1)


def skip_typed_values(dump: bytes, id_size: int, offset: int, key_size: int) -> int:
    """A u2 count, then that many (key, basic type, value) entries."""
    count, offset = U2.unpack_from(dump, offset)[0], offset + 2
    for _ in range(count):
        offset += key_size
        offset += 1 + value_size(dump[offset], id_size)
    return offset


def value_size(basic_type: int, id_size: int) -> int:
    return id_size if basic_type == 2 else TYPE_SIZES[basic_type]


def name_of(dump: bytes, counts: HeapCounts, key: ClassKey) -> str:
    if isinstance(key, str):
        return key
    string_id = counts.class_names.get(key)
    if string_id is None or string_id not in counts.strings:
        return f"<class 0x{key:x}>"
    start = counts.strings[string_id]
    return java_name(bytes(dump[start:start + counts.string_lengths[string_id]]).decode("utf-8", "replace"))


def java_name(internal: str) -> str:
    """`java/lang/String` -> `java.lang.String`; `[Ljava/lang/Object;` -> `java.lang.Object[]`."""
    dimensions = len(internal) - len(internal.lstrip("["))
    element = internal[dimensions:]
    if dimensions and element.startswith("L") and element.endswith(";"):
        element = element[1:-1]
    return element.replace("/", ".") + "[]" * dimensions


def render(path: str, rows: Sequence[ClassRow], top: int) -> str:
    total_bytes, total_instances = sum(row.shallow_bytes for row in rows), sum(row.instances for row in rows)
    lines = [f"### Heap at out-of-memory: {os.path.basename(path)} "
             f"({total_instances:,} objects, ~{total_bytes / 2**30:.2f} GB shallow; top {top} classes by bytes)",
             "", "| MB | % | instances | class |", "|---:|---:|---:|---|"]
    lines += [f"| {row.shallow_bytes / 2**20:,.1f} | {100 * row.shallow_bytes / max(total_bytes, 1):.1f} "
              f"| {row.instances:,} | `{row.name}` |" for row in rows[:top]]
    return "\n".join(lines) + "\n"


def main(argv: Sequence[str], files: Files) -> int:
    parser = argparse.ArgumentParser(description="A class histogram of an HPROF heap dump, largest first.")
    parser.add_argument("--top", type=int, default=40)
    parser.add_argument("dumps", nargs="+")
    args = parser.parse_args(argv)
    for path in args.dumps:
        print(render(path, read_histogram(files.read_bytes(path)), args.top), flush=True)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files.here()))
