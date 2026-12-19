#!/usr/bin/env python3
"""Exit 0 only if a Mongo server ANSWERS on 127.0.0.1:<port> (the wire-protocol probe: lib/mongo/port_probe.py's
MongoWireProbe -- a TCP connect is not enough, `flyctl proxy` binds its port before it has a working upstream).

Usage: mongo-ping.py [port]   (default 27018)
"""
import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from mongo.port_probe import MongoWireProbe  # noqa: E402


def main(argv: "list[str]") -> int:
    return 0 if MongoWireProbe().answers(argv[0] if argv else "27018") else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
