"""THE SEEDED TEST ORDER the nightly order-independence legs share (ios/scripts/swift_test_shuffled.py,
android/scripts/devtest_shuffled.py).

THE SAME SEED MUST GIVE THE SAME ORDER ON EVERY MACHINE, because the whole point of printing the seed is that a failure
found on a CI runner can be replayed on a laptop. The first version keyed each line with awk's `srand(seed); rand()`,
and awk's generator is the implementation's own: the Android leg ran under Ubuntu's mawk and was replayed under macOS's
BSD awk, which put the same seed's classes in a different order. The key is the POSIX CRC of "<seed>\\n<line>", the
checksum `cksum` prints (the standard fixes it), and lines of equal key fall back to their bytes (the C locale): the
order scripts/seeded-order.sh gave, so a seed printed before the move replays the same order after it."""
from __future__ import annotations

from typing import Iterable, List, Mapping, Optional, Sequence, Tuple

from seams.tool_files import Files

_POLYNOMIAL = 0x04C11DB7


def _table() -> List[int]:
    table: List[int] = []
    for byte in range(256):
        crc = byte << 24
        for _ in range(8):
            crc = ((crc << 1) ^ _POLYNOMIAL if crc & 0x80000000 else crc << 1) & 0xFFFFFFFF
        table.append(crc)
    return table


_TABLE = _table()


def posix_cksum(data: bytes) -> int:
    """The CRC `cksum` prints for `data`: CRC-32 MSB first over the bytes, then their length (least significant byte
    first, as few bytes as it takes), complemented."""
    crc = 0
    length = len(data)
    trailer = bytearray()
    while length:
        trailer.append(length & 0xFF)
        length >>= 8
    for byte in bytes(data) + bytes(trailer):
        crc = ((crc << 8) & 0xFFFFFFFF) ^ _TABLE[(crc >> 24) ^ byte]
    return ~crc & 0xFFFFFFFF


def seeded_order(seed: str, lines: Iterable[str]) -> List[str]:
    """`lines` (blank ones dropped) in the order `seed` names."""
    kept = [line for line in lines if line]
    return sorted(kept, key=lambda line: (posix_cksum(f"{seed}\n{line}".encode()), line.encode()))


def shuffle_outcome(name: str, noun: str, seed: str, count: int, failed: Sequence[str],
                    env: Mapping[str, str]) -> Tuple[str, Optional[Tuple[str, str]], int]:
    """What a shuffled leg says of its run (`noun`: the unit it ran alone), the (path, content) of the failing-units file
    ORDER_FAILED_FILE asks for when any failed, and its exit code."""
    if not failed:
        return f"{name}: all {count} {noun} pass alone under seed {seed}\n", None, 0
    said = f"{name}: {len(failed)} of {count} {noun} fail alone under seed {seed}:\n" + "".join(f"  {unit}\n" for unit in failed)
    path = env.get("ORDER_FAILED_FILE")
    return said, ((path, "".join(f"{unit}\n" for unit in failed)) if path else None), 1


def shuffle_report(name: str, noun: str, seed: str, count: int, failed: Sequence[str], env: Mapping[str, str],
                   files: Files) -> int:
    """`shuffle_outcome` said and its failing-units file written through `files`: the leg's exit code."""
    text, failed_file, code = shuffle_outcome(name, noun, seed, count, failed, env)
    print(text, end="")
    if failed_file:
        files.write_text(*failed_file)
    return code
