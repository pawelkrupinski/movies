"""THE PYTHON EXTRACTOR of the family measure (families.py; CLAUDE.md, "A family of implementations is reviewed as one"): every
class of the Python tools and their self-tests, read from the stdlib `ast`, as a families.TypeDef.

An ABSTRACTION is a `Protocol` (a class listing `Protocol` among its bases) or an ABC (listing `ABC`, built by `ABCMeta`, or
holding an `@abstractmethod`). Its abstract members are a Protocol's defs, an ABC's abstract methods. A class REACHES an
abstraction by its bases, and -- Python's Protocols being structural, rarely subclassed -- a concrete class also implements a
Protocol it never names when it defines every def the Protocol declares and its source can SEE the Protocol (the same source, or
one importing the Protocol's). Where a value is passed in place of the Protocol is not read: types flowing through calls would
need the type checker. A member is a test one in a self-test (`*_test.py`, `test_*.py`): a fake there copying the logic of a
production member is drift.

Each class's helpers are its defs, its LOGIC its branches (`if`, a ternary, `match` and its cases, `try` and its handlers), loops
(`for`, `while`, a comprehension) and computations (an operator, a comparison, a boolean run), annotations left out; its methods
past a limit are py-quality's own measures (scripts/py-quality/functions.py)."""
from __future__ import annotations

import ast
import os
import sys
from dataclasses import dataclass, replace
from typing import FrozenSet, Iterator, List, Mapping, Sequence, Set, Tuple, Union

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "py-quality"))
import families  # noqa: E402
from families import Helper, OverLimit, Token, TypeDef  # noqa: E402
import functions as py_functions  # noqa: E402  (scripts/py-quality/functions.py)

PROTOCOL = frozenset({"Protocol"})
ABSTRACT_BASES = frozenset({"ABC"})
SKIPPED_BASES = frozenset({"object", "Generic", "Protocol", "ABC", "NamedTuple", "TypedDict", "Enum", "Exception"})
LOGIC = (ast.If, ast.IfExp, ast.For, ast.AsyncFor, ast.While, ast.Try, ast.ExceptHandler, ast.Match, ast.match_case,
         ast.comprehension, ast.BoolOp, ast.Compare, ast.BinOp, ast.AugAssign, ast.UnaryOp)
ANNOTATIONS = ("annotation", "returns")  # the fields of a node that are types, never logic
DefNode = (ast.FunctionDef, ast.AsyncFunctionDef)


def is_test(path: str) -> bool:
    name = os.path.basename(path)
    return name.endswith("_test.py") or name.startswith("test_")


def written(node: ast.expr) -> str:
    """A base or annotation's name as written, its arguments dropped (`Store` of `Store[K]`, `a.B`); "" for anything else."""
    if isinstance(node, ast.Subscript):
        return written(node.value)
    if isinstance(node, ast.Attribute):
        inner = written(node.value)
        return f"{inner}.{node.attr}" if inner else ""
    return node.id if isinstance(node, ast.Name) else ""


def annotation_names(node: ast.AST) -> List[str]:
    """Every name an annotation mentions (`Optional[Files]`: Optional, Files; a string annotation is parsed)."""
    if isinstance(node, ast.Constant) and isinstance(node.value, str):
        try:
            return annotation_names(ast.parse(node.value, mode="eval").body)
        except SyntaxError:
            return []
    return [w for n in ast.walk(node) if isinstance(n, (ast.Name, ast.Attribute)) for w in [written(n)] if w]


def logic_lines(node: ast.AST) -> Iterator[int]:
    """The lines holding logic under `node`, its annotations left out."""
    if isinstance(node, LOGIC):
        yield line_of(node)
    for name, value in ast.iter_fields(node):
        if name in ANNOTATIONS:
            continue
        for child in value if isinstance(value, list) else [value]:
            if isinstance(child, ast.AST):
                yield from logic_lines(child)


def line_of(node: ast.AST) -> int:
    """Where a node of LOGIC is: a comprehension at its target, a match case at its pattern."""
    if isinstance(node, ast.comprehension):
        return node.target.lineno
    if isinstance(node, ast.match_case):
        return node.pattern.lineno
    return int(getattr(node, "lineno", 0))


def decorated_abstract(d: ast.AST) -> bool:
    return isinstance(d, DefNode) and any(written(x).split(".")[-1] == "abstractmethod" for x in d.decorator_list)


def kind_of(node: ast.ClassDef) -> str:
    """"protocol", "abc" or "" (a concrete class)."""
    bases = {written(b).split(".")[-1] for b in node.bases}
    if bases & PROTOCOL:
        return "protocol"
    metaclass = any(k.arg == "metaclass" and written(k.value).split(".")[-1] == "ABCMeta" for k in node.keywords)
    return "abc" if bases & ABSTRACT_BASES or metaclass or any(decorated_abstract(d) for d in node.body) else ""


@dataclass(frozen=True)
class Read:
    """One class as read, before its written names are resolved: the TypeDef, its bases and wrapped types as written."""
    type: TypeDef
    bases: Tuple[str, ...]
    wraps: Tuple[str, ...]
    protocol_defs: FrozenSet[str]


class SourceReader:
    """One source's classes: its tokens, its functions' measures and the method limits."""

    def __init__(self, path: str, tokens: Sequence[Token], limits: Mapping[str, float],
                 measured: Sequence[py_functions.Function]) -> None:
        self.path = path
        self.tokens = tokens
        self.limits = limits
        self.measured = measured

    def body_tokens(self, d: Union[ast.FunctionDef, ast.AsyncFunctionDef]) -> Tuple[str, ...]:
        first = d.body[0].lineno if d.body else d.lineno
        last = d.end_lineno or first
        return tuple(text for text, line in self.tokens if first <= line <= last)

    def over_limit(self, qualified: str, own: Set[str]) -> Tuple[OverLimit, ...]:
        out: List[OverLimit] = []
        for f in self.measured:
            rest = f.name[len(qualified) + 1:] if f.name.startswith(qualified + ".") else ""
            if rest.split(".")[0] in own:
                values = {"cognitive": f.cognitive, "cyclomatic": f.cyclomatic, "method-lines": f.lines}
                out += [OverLimit(rest, f.line, f"{k} {v}") for k, v in values.items() if v > self.limits[k]]
        return tuple(out)

    def read(self, node: ast.ClassDef, qualified: str) -> Read:
        kind = kind_of(node)
        defs = [d for d in node.body if isinstance(d, DefNode)]
        fields = [a for a in node.body if isinstance(a, ast.AnnAssign) and isinstance(a.target, ast.Name)]
        abstract = [d for d in defs if kind == "protocol" or decorated_abstract(d)]
        init = next((d for d in defs if d.name == "__init__"), None)
        wraps = [w for a in (init.args.args + init.args.kwonlyargs if init else []) if a.annotation for w in annotation_names(a.annotation)]
        wraps += [w for a in fields for w in annotation_names(a.annotation)]
        start = min([node.lineno] + [d.lineno for d in node.decorator_list])
        t = TypeDef(
            id=f"{self.path}:{qualified}", name=node.name, path=self.path, start=start, end=node.end_lineno or node.lineno,
            abstract=bool(kind), production=not is_test(self.path), abstract_members=len(abstract),
            declared=frozenset([d.name for d in defs] + [a.target.id for a in fields if isinstance(a.target, ast.Name)]),
            helpers=tuple(Helper(d.name, d.lineno, d.end_lineno or d.lineno, self.body_tokens(d)) for d in defs),
            over_limit=self.over_limit(qualified, {d.name for d in defs}), defs=len(defs),
            logic_lines=tuple(sorted(set(logic_lines(node)))),
            written=tuple(w for w in (written(b) for b in node.bases) if w and w.split(".")[-1] not in SKIPPED_BASES))
        return Read(t, t.written, tuple(wraps), frozenset(d.name for d in defs) if kind == "protocol" else frozenset())

    def classes(self, node: ast.AST, prefix: str = "") -> List[Read]:
        """Every class under `node`, at any depth, qualified as py-quality's functions are (`Outer.Inner`, `test_x.Stub`)."""
        out: List[Read] = []
        for child in statements(node):
            if isinstance(child, ast.ClassDef):
                out.append(self.read(child, prefix + child.name))
                out += self.classes(child, f"{prefix}{child.name}.")
            elif isinstance(child, DefNode):
                out += self.classes(child, f"{prefix}{child.name}.")
            else:
                out += self.classes(child, prefix)
        return out


def statements(node: ast.AST) -> Iterator[ast.stmt]:
    """The statements directly under a node (its body, else branches, handlers' bodies, match cases' bodies): where a class
    can be defined, every expression left unread."""
    for name in ("body", "orelse", "finalbody", "handlers", "cases"):
        for child in getattr(node, name, None) or []:
            if isinstance(child, ast.stmt):
                yield child
            elif isinstance(child, (ast.ExceptHandler, ast.match_case)):
                yield from child.body


def resolved(reads: Sequence[Read], edges: Mapping[str, Set[str]]) -> List[TypeDef]:
    """The types with their written bases and wrapped types resolved to ids, then each concrete class structurally implementing
    a Protocol its source sees (the same source, or one importing the Protocol's) given it as a parent."""
    resolve = families.resolver([r.type for r in reads])
    out: List[TypeDef] = []
    for r in reads:
        visible = frozenset(edges.get(r.type.path, set()))
        parents = tuple(p for p in (resolve(w, r.type.path, visible) for w in r.bases) if p and p != r.type.id)
        wrapped = tuple(dict.fromkeys(p for p in (resolve(w, r.type.path, visible) for w in r.wraps) if p))
        out.append(replace(r.type, parents=parents, wrapped=wrapped))
    return structural(out, [r for r in reads if r.protocol_defs], edges)


def structural(types: List[TypeDef], protocols: Sequence[Read], edges: Mapping[str, Set[str]]) -> List[TypeDef]:
    """Each concrete class given every Protocol it implements by its defs alone, in a source that sees the Protocol."""
    def implements(t: TypeDef, p: Read) -> bool:
        sees = t.path == p.type.path or p.type.path in edges.get(t.path, set())
        return not t.abstract and p.type.id not in t.parents and sees and p.protocol_defs <= t.declared
    return [replace(t, parents=t.parents + tuple(p.type.id for p in protocols if implements(t, p))) for t in types]


def types_of(trees: Mapping[str, ast.AST], tokens: Mapping[str, Sequence[Token]], edges: Mapping[str, Set[str]],
             measured: Mapping[str, Sequence[py_functions.Function]], limits: Mapping[str, float]) -> List[TypeDef]:
    """Every class of the parsed sources, resolved: `tokens` each source's (scripts/py-quality/clones.py), `measured` its
    functions' measures (scripts/py-quality/functions.py), both as py-quality read them already."""
    reads: List[Read] = []
    for path, tree in sorted(trees.items()):
        reads += SourceReader(path, tokens.get(path, []), limits, measured.get(path, [])).classes(tree)
    return resolved(reads, edges)


