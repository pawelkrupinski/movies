#!/usr/bin/env python3
"""The worker's AOT class list (worker/src/main/resources/aot-classes.txt) from production heap dumps.

Usage: scripts/aot-class-list.py [--keep LIST] [--package JAR:PREFIX ...] [DUMP.hprof[.gz] ...] > NEW_LIST

The list this repo checks in is regenerated with (sbt scrapers/package first):
  scripts/aot-class-list.py --package scrapers/target/scala-*/scrapers_3-1.0-SNAPSHOT.jar:services.cinemas. \
    <PL dumps> <UK dumps> ... > worker/src/main/resources/aot-classes.txt
Scraper classes need no entry: the image's training (tools.ClassArchiveTraining) adds every class the jars
carry under services.cinemas, so a new source or anonymous class is never a list edit.

Reads each dump's LOAD_CLASS records -- every class the JVM had loaded -- and prints the union, sorted,
as binary names. Hidden classes (lambdas, LambdaForms, string-concat shapes, anything named with an
address) are left out: the AOT cache cannot archive Scala's, and they are spun at run time anyway.
Take dumps from several countries' workers; `--package` adds every class a jar holds under a
package prefix -- the scrapers, which is where one country's classes differ from another's, so a
country with no dump still gets its own. A class the list lacks still loads normally, into metaspace
(the `jvm_classes_archived_loaded` gauge against `jvm_classes_currently_loaded` shows how many). Dumps: POST /heapdump, or an OOM's in
/data/heapdumps (docs/heap-dumps.md).
"""
import gzip, os, re, struct, sys, zipfile
from typing import IO, Any, Callable, Iterable, Iterator, List, Optional, Set, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), 'lib'))
from seams.tool_files import Files  # noqa: E402

HIDDEN = re.compile(r'\$\$Lambda|LambdaForm\$|/0x[0-9a-f]+|\+0x|\$Proxy\d|jdk/internal/reflect/Generated|HiddenClass')

def heap_id_size(f: IO[bytes], path: str) -> int:
    """The identifier size of a heap dump's header (and the stream past it); it exits when the dump ends inside it."""
    header = b''
    while not header.endswith(b'\0'):
        byte = f.read(1)
        if not byte:                                      # EOF inside the header: read(1) is b'' for ever
            sys.exit(f"{path}: truncated heap dump (ends inside its header)")
        header += byte
    id_bytes = f.read(4)
    if len(id_bytes) < 4:
        sys.exit(f"{path}: truncated heap dump (ends inside its header)")
    f.read(8)
    return struct.unpack('>I', id_bytes)[0]


def next_head(f: IO[bytes]) -> Optional[Tuple[int, int, int]]:
    """(tag, time offset, body length) of the next record, None when the stream ends (a truncated .gz included)."""
    try:
        head = f.read(9)
    except EOFError:                                      # a truncated .gz: its class records came first
        return None
    return struct.unpack('>BII', head) if len(head) == 9 else None


def class_records(f: IO[bytes], seekable: bool) -> Iterator[Tuple[int, bytes]]:
    """(tag, body) of each STRING (0x01) and LOAD_CLASS (0x02) record, up to the heap itself, which every class precedes."""
    seen_class = False
    while (head := next_head(f)):
        tag, _, length = head
        if tag in (0x01, 0x02):
            seen_class = seen_class or tag == 0x02
            yield tag, f.read(length)
        elif tag in (0x0c, 0x1c) and seen_class:
            return
        elif seekable:
            f.seek(length, 1)
        else:
            f.read(length)


def loaded_classes(path: str) -> Set[str]:
    opener: Callable[..., Any] = gzip.open if path.endswith('.gz') else open
    with opener(path, 'rb') as f:
        id_size = heap_id_size(f, path)
        fmt = '>I' if id_size == 4 else '>Q'
        strings, name_ids = {}, []
        for tag, body in class_records(f, not path.endswith('.gz')):
            if tag == 0x01:                               # STRING: id, utf8
                strings[struct.unpack(fmt, body[:id_size])[0]] = body[id_size:].decode('utf-8', 'replace')
            else:                                         # LOAD_CLASS: serial, class id, stack serial, name id
                name_ids.append(struct.unpack(fmt, body[8 + id_size:8 + 2 * id_size])[0])
    return {strings[i] for i in name_ids if i in strings}

def packaged_classes(jar: str, prefix: str) -> Set[str]:
    path_prefix = prefix.replace('.', '/')
    with zipfile.ZipFile(jar) as z:
        return {n[:-len('.class')] for n in z.namelist()
                if n.endswith('.class') and n.startswith(path_prefix) and not n.startswith('META-INF/')}

def kept_names(files: Files, path: str) -> Set[str]:
    return kept_in(files.read_text(path).splitlines())


def kept_in(lines: Iterable[str]) -> Set[str]:
    """The class names a keep file's lines list, in the dump's slash form: blank and `#` lines are no name."""
    return {line.strip().replace('.', '/') for line in lines if line.strip() and not line.startswith('#')}


def main(argv: List[str], files: Files) -> None:
    arguments: List[str] = argv
    names: Set[str] = set()
    if arguments[:1] == ['--keep']:
        names |= kept_names(files, arguments[1])
        arguments = arguments[2:]
    while arguments[:1] == ['--package']:
        jar, prefix = arguments[1].rsplit(':', 1)
        names |= packaged_classes(jar, prefix)
        arguments = arguments[2:]
    for dump in arguments:
        names |= {n for n in loaded_classes(dump) if not n.startswith('[') and not HIDDEN.search(n)}
    print('# Classes the worker loads in production, for the image\'s AOT cache (tools.ClassArchiveTraining).')
    print('# Generated by scripts/aot-class-list.py from heap dumps; regenerate, do not edit by hand.')
    for name in sorted(n.replace('/', '.') for n in names):
        print(name)


if __name__ == '__main__':
    main(sys.argv[1:], Files.here())
