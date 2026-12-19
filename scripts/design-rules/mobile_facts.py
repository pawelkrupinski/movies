"""THE SWIFT AND KOTLIN EXTRACTOR of the general rule core (the owner, 2026-12-16: "make it a rule for new code (add ratchets
where missing)"): a production Swift (ios/Kinowo) or Kotlin (an android module's src/main|tuning|noTuning) file read from its
text -- comments and strings blanked, positions kept -- into the `Module` every rule reads (model.py), as python_facts.py
reads Python's `ast` and scripts/js-quality/facts.js the JS/TS parsers:

  names       its top-level types (`class`, `struct`, `enum`, `protocol`, `actor`; `class`, `object`, `interface`), each with
              its public functions, its functions' names and its top-level functions'
  effects     each platform's clock, environment, process, files, storage and network calls (EFFECTS below; a type named in
              a declaration -- `session: URLSession` -- is an injected dependency, no use), and logging, randomness, threads
  import_io   the effects its top-level code runs (outside every type and function)
  state       its global, `static` or `object` `var`s: a stateful singleton
  imports     the other files of its language whose types it names (Swift has one module, Kotlin's packages are read alike)
  functions   each `func` / `fun` / `init` (and a Swift computed property): its effects, its cyclomatic complexity (`if`,
              `guard`, `for`, `while`, a `case` or `when` arm, `catch`, `&&`, `||`, `??`, `?:`, a ternary), the same-file
              functions it calls and the files whose types it calls into; a nested function is a function of its own and
              left out of its holder's counts, a closure folded into its holder

The design rules then hold naming, effects outside an `adapter` row, state, import-time IO, `mixed` and fan-out over them
(design_check.py). Known limits: no dispatch head is read (a pure dispatch's branches count toward `mixed` as an inline
decision's do), no data type (no data guard), and a name declared in two files of a language is read as both."""
from __future__ import annotations

import os
import re
import dataclasses
from typing import Callable, Dict, FrozenSet, List, Optional, Sequence, Tuple

import optional_booleans
from model import INJECTED, DispatchHead, Function, Module, Name

NOT_CODE = re.compile(r'"""[\s\S]*?"""|"(?:\\.|[^"\\\n])*"|//[^\n]*|/\*[\s\S]*?\*/')
IMPORT = re.compile(r"^\s*import\s+[^\n]*", re.M)
# a declared type use (`x: T`, `-> T`, `<T>`, `as T`, `is T`): an injected dependency named, no effect performed
TYPE_USE = re.compile(r"(?:[:<,]|->|\bas[?!]?|\bis)\s*$")
EFFECTS: Dict[str, Tuple[Tuple[str, str], ...]] = {
    "swift": (
        ("clock", r"\bDate\s*\(\s*\)|\bDate\.now\b|\bCFAbsoluteTimeGetCurrent\b|\bDispatchTime\.now\b"),
        ("env", r"\bProcessInfo\.processInfo\.environment\b|\bBundle\.main\b"),
        ("process", r"\bProcess\s*\(\s*\)"),
        ("network", r"\bURLSession\b|\bNWPathMonitor\b"),
        ("storage", r"\bUserDefaults\b|\bSecItem\w+|\bNSUbiquitousKeyValueStore\b|\bHTTPCookieStorage\b"),
        ("files", r"\bFileManager\b|\b(?:NS)?(?:Data|String|Dictionary|Array)\s*\(\s*contentsOf(?:File|URL)?\b|"
                 r"\.write\s*\(\s*to(?:File)?\s*:|\bFileHandle\b"),
        ("random", r"\.random\s*\(|\bUUID\s*\(\s*\)|\bSecRandomCopyBytes\b"),
        ("logging", r"\bprint\s*\(|\bos_log\b|\bLogger\s*\(|\bNSLog\b"),
        ("threads", r"\bDispatchQueue\b|\bThread\.\w+|\bTask\.detached\b"),
    ),
    "kotlin": (
        ("clock", r"\bSystem\.currentTimeMillis\b|\bSystem\.nanoTime\b|\bSystemClock\.\w+|\bClock\.system\w*|"
                  r"\b(?:Instant|LocalDate|LocalDateTime|LocalTime|ZonedDateTime|OffsetDateTime)\.now\b|\bDate\s*\(\s*\)"),
        ("env", r"\bSystem\.getenv\b|\bSystem\.getProperty\b"),
        ("process", r"\bProcessBuilder\b|\bRuntime\.getRuntime\s*\(\s*\)\s*\.exec\b"),
        ("network", r"\bOkHttpClient\b|\bHttpURLConnection\b|\bopenConnection\s*\(|\bRetrofit\b"),
        ("storage", r"\bgetSharedPreferences\b|\bSharedPreferences\b|\bpreferencesDataStore\b|\bDataStore\b|\bRoom\.\w+|"
                    r"\bCookieManager\b"),
        ("files", r"\bFile\s*\(|\bFileInputStream\b|\bFileOutputStream\b|\bopenFileInput\b|\bopenFileOutput\b|"
                  r"\.(?:readText|writeText|readBytes|writeBytes|readLines|useLines|bufferedReader|bufferedWriter|inputStream|"
                  r"outputStream|appendText)\s*[({]|\bFile(?:Reader|Writer)\b|\.(?:cacheDir|filesDir)\b"),
        ("random", r"\bRandom\.\w+|\bUUID\.randomUUID\b|\bSecureRandom\b|\.random\s*\("),
        ("logging", r"\bLog\.(?:[dviwe]|wtf)\s*\(|\bprintln\s*\("),
        ("threads", r"\bThread\s*\(|\bExecutors\.\w+|\bDispatchers\.\w+"),
    ),
}
COMPILED = {language: tuple((kind, re.compile(rx)) for kind, rx in table) for language, table in EFFECTS.items()}
TYPE = {"swift": re.compile(r"\b(?:(class|struct|enum|protocol|actor)|extension)\s+([A-Z]\w*)"),
        "kotlin": re.compile(r"\b(?:(class|interface)|(object))\s+([A-Z]\w*)|\bcompanion\s+object\b")}
ABSTRACT = {"swift": re.compile(r"\bprotocol\s+[A-Z]"), "kotlin": re.compile(r"\binterface\s+[A-Z]|\babstract\s+class\s+[A-Z]")}
FUNCTION = {"swift": re.compile(r"\bfunc\s+([A-Za-z_]\w*)\s*(?:<[^>{]*>)?\s*\(|\b(init|deinit)\b\s*[?!]?\s*[({]|"
                                r"\bvar\s+(\w+)\s*:\s*[^={}\n]+\{"),
            "kotlin": re.compile(r"\bfun\s+(?:<[^>]*>\s*)?(?:[\w.<>?, ]+\.)?([A-Za-z_]\w*)\s*\(|\b(init)\s*\{")}
DECISIONS = {"swift": re.compile(r"\bif\b|\bguard\b|\bfor\b|\bwhile\b|^\s*case\b|\bcatch\b|&&|\|\||\?\?|\s\?\s", re.M),
             "kotlin": re.compile(r"\bif\b|\bfor\b|\bwhile\b|\bcatch\b|&&|\|\||\?:|^[^{\n]*?(?<!else)\s->", re.M)}
STATE = {"swift": re.compile(r"\bstatic\s+(?:private\s+|fileprivate\s+)?var\s+(\w+)"),
         "kotlin": re.compile(r"\bvar\s+(\w+)")}
GLOBAL_VAR = re.compile(r"^(?:(?:public|private|internal|fileprivate|lateinit)\s+)*var\s+(\w+)", re.M)
PRIVATE = re.compile(r"\b(?:private|fileprivate)\s+(?:\w+\s+)*$")
EXPRESSION_BODY = re.compile(r"(?<![=!<>])=(?![=>])")
# a `switch` / `when (subject)` dispatching on a value: its arms, `default` / `else` among them (no decision of its own)
SWITCH = {"swift": re.compile(r"\bswitch\b[^{\n]*\{"), "kotlin": re.compile(r"\bwhen\s*\([^{\n]*\)\s*\{")}
ARM = {"swift": re.compile(r"\s*(case\b|default\s*:)"), "kotlin": re.compile(r"[^{\n]*?\s->")}
DEFAULT_ARM = re.compile(r"\s*(?:default\s*:|else\s*->)")
CALL = re.compile(r"\b([a-z_]\w*)\s*\(")
TYPE_NAME = re.compile(r"\b([A-Z]\w*)\b")
Span = Tuple[int, int]


@dataclasses.dataclass(frozen=True)
class TypeDecl:
    kind: str           # class, struct, enum, protocol, actor, extension; class, interface, object, companion
    name: str           # '' for a Kotlin companion
    body: Span
    whole: Span         # from its keyword to its body's end
    line: int
    declared: bool      # False for a Swift extension or a Kotlin companion: its functions are the named type's


@dataclasses.dataclass(frozen=True)
class FunctionDecl:
    name: str           # qualified: `Type.method`, `outer.inner`
    body: Span
    whole: Span         # from its keyword (its parameters and their defaults) to its body's end
    line: int
    public: bool


def code_of(text: str) -> str:
    """The code: comments, strings and import lines blanked to spaces, every position and line kept."""
    blank = NOT_CODE.sub(lambda m: re.sub(r"[^\n]", " ", m.group(0)), text)
    return IMPORT.sub(lambda m: " " * len(m.group(0)), blank)


def closing(code: str, start: int, opening: str = "{", close: str = "}") -> int:
    """The index after the group opened at `code[start]` (the text's end for an unclosed one)."""
    depth = 0
    for i in range(start, len(code)):
        depth += (code[i] == opening) - (code[i] == close)
        if depth == 0:
            return i + 1
    return len(code)


def line_of(code: str, at: int) -> int:
    return code.count("\n", 0, at) + 1


def blanked(code: str, spans: Sequence[Span], keep: Span) -> str:
    """`code[keep]` with every other span inside it blanked, positions kept."""
    text = list(code[keep[0]:keep[1]])
    for start, end in spans:
        if keep[0] <= start and end <= keep[1] and (start, end) != keep:
            text[start - keep[0]:end - keep[0]] = re.sub(r"[^\n]", " ", code[start:end])
    return "".join(text)


def brace_after(code: str, at: int) -> Optional[int]:
    """The `{` opening a declaration's body: the first after `at` before a blank line or a `}` (a body-less declaration)."""
    stop = min((i for i in (code.find("\n\n", at), code.find("}", at)) if i >= 0), default=len(code))
    found = code.find("{", at, stop)
    return found if found >= 0 else None


def expression_end(code: str, at: int) -> int:
    """A Kotlin `= expression` body's end: the first later line indented no deeper than the declaration's."""
    start = code.rfind("\n", 0, at) + 1
    indent = len(code[start:at]) - len(code[start:at].lstrip())
    for m in re.finditer(r"\n([ \t]*)(\S)", code[at:]):
        if len(m.group(1)) <= indent:
            return at + m.start()
    return len(code)


def function_body(language: str, code: str, end: int) -> Optional[Span]:
    """The body of the function whose match ends at `end`, its last character the parameter list's `(` or the body's `{`:
    its brace group, a Kotlin `= expression`, or None (a declaration with no body: a protocol's or interface's)."""
    if code[end - 1] == "{":
        return end - 1, closing(code, end - 1)
    signature_end = closing(code, end - 1, "(", ")")
    brace = brace_after(code, signature_end)
    line_end = code.find("\n", signature_end) % (len(code) + 1)
    equals = EXPRESSION_BODY.search(code, signature_end, min(line_end, len(code) if brace is None else brace))
    if language == "kotlin" and equals:
        return equals.end(), expression_end(code, equals.end())
    return None if brace is None else (brace, closing(code, brace))


def types_of(language: str, code: str) -> List[TypeDecl]:
    """Each type, extension and companion of the code."""
    out: List[TypeDecl] = []
    for m in TYPE[language].finditer(code):
        brace = brace_after(code, m.end())
        body = (m.end(), m.end()) if brace is None else (brace, closing(code, brace))
        kind, name = ((m.group(1) or "extension", m.group(2)) if language == "swift"
                      else (m.group(1) or m.group(2) or "companion", m.group(3) or ""))
        out.append(TypeDecl(kind, name, body, (m.start(), body[1]), line_of(code, m.start()), kind not in ("extension", "companion")))
    return out


def inside(at: int, span: Span) -> bool:
    return span[0] <= at < span[1]


def owner_of(at: int, types: Sequence[TypeDecl]) -> str:
    """The innermost named type holding `at` ('' at the top level); a companion's functions are its holder's."""
    holding = [t for t in types if inside(at, t.body) and t.name]
    return min(holding, key=lambda t: t.body[1] - t.body[0]).name if holding else ""


def named_types(code: str, declared_uses: bool) -> List[str]:
    """The type names `code` names: every one, or (`declared_uses` False) those it constructs or calls, not a declared
    type use (`x: T`, `-> T`: an injected dependency, whose calls go through the instance)."""
    return [m.group(1) for m in TYPE_NAME.finditer(code)
            if declared_uses or not TYPE_USE.search(code[max(0, m.start() - 12):m.start()])]


def effects_in(language: str, code: str) -> Dict[str, int]:
    """Each effect kind's uses in `code`: its matches, a declared type use left out."""
    out: Dict[str, int] = {}
    for kind, rx in COMPILED[language]:
        n = sum(1 for m in rx.finditer(code) if not TYPE_USE.search(code[max(0, m.start() - 12):m.start()]))
        if n:
            out[kind] = n
    return out


def declared_functions(language: str, code: str, types: Sequence[TypeDecl]) -> List[FunctionDecl]:
    """Each function with a body; one inside another is `outer.inner`."""
    found: List[FunctionDecl] = []
    for m in FUNCTION[language].finditer(code):
        body = function_body(language, code, m.end())
        if body is None:
            continue
        name = next(g for g in m.groups() if g)
        holders = [f for f in found if inside(m.start(), f.body)]
        outer = max(holders, key=lambda f: f.body[0]).name if holders else owner_of(m.start(), types)
        public = not PRIVATE.search(code[code.rfind("\n", 0, m.start()) + 1:m.start()])
        found.append(FunctionDecl(f"{outer}.{name}" if outer else name, body, (m.start(), body[1]), line_of(code, m.start()), public))
    return found


def arms_of(language: str, interior: str) -> List[str]:
    """A `switch` / `when` body's arms, each from its `case` / `->` line (at the body's own depth) to the next."""
    starts: List[int] = []
    depth, at = 0, 0
    for line in interior.split("\n"):
        if depth == 0 and ARM[language].match(line):
            starts.append(at)
        depth += line.count("{") - line.count("}")
        at += len(line) + 1
    return [interior[a:b] for a, b in zip(starts, starts[1:] + [len(interior)])]


Candidates = Tuple[str, ...]
LABEL_END = {"swift": ":", "kotlin": "->"}


def deciding(language: str, arm: str) -> bool:
    """Whether an arm decides by itself: a `where` guard on its label, or a decision in its statements."""
    label, _, statements = arm.partition(LABEL_END[language])
    return " where " in label or bool(DECISIONS[language].findall(statements))


def dispatch_heads(language: str, body: str, candidates: Callable[[str], Candidates]) -> Tuple[DispatchHead, ...]:
    """The body's outermost `switch` / `when (subject)` heads whose arms hold no decision (DispatchHead: the subject's
    effect candidates, the branches it adds, each arm's candidates and those since the previous head)."""
    heads: List[DispatchHead] = []
    previous_end = 0
    for m in SWITCH[language].finditer(body):
        end = closing(body, m.end() - 1)
        arms = arms_of(language, body[m.end():end - 1])
        if m.start() < previous_end or not arms or any(deciding(language, arm) for arm in arms):
            continue
        subject = candidates(body[m.start():m.end()])
        heads.append(DispatchHead(subject[0] if subject else "", sum(1 for arm in arms if not DEFAULT_ARM.match(arm)),
                                  tuple(candidates(arm) for arm in arms), candidates(body[previous_end:m.start()])))
        previous_end = end
    return tuple(heads)


def functions_of(language: str, code: str, declared: List[FunctionDecl], defines: Dict[str, str], path: str) -> Tuple[Function, ...]:
    """Each function's own effects, decisions, same-file calls and the other files whose types it calls (a nested
    function's body left to itself)."""
    nested = [f.whole for f in declared]
    by_short: Dict[str, List[str]] = {}
    for f in declared:
        by_short.setdefault(f.name.rsplit(".", 1)[-1], []).append(f.name)
    out: List[Function] = []
    for f in declared:
        body = blanked(code, nested, f.body)
        local = frozenset(q for call in CALL.findall(body) for q in by_short.get(call, ()) if q != f.name)
        calls = frozenset(defines[t] for t in named_types(body, False) if defines.get(t, path) != path)

        def candidates(text: str) -> Candidates:
            """The effect candidates of a stretch of the body: its effects, same-file calls and calls into another file."""
            effects = tuple(f"effect:{kind}" for kind, n in effects_in(language, text).items() for _ in range(n))
            return effects + tuple(f"local:{c}" for c in CALL.findall(text) if c in by_short) + tuple(
                defines[t] for t in named_types(text, False) if defines.get(t, path) != path)
        out.append(Function(f.name, f.line, effects_in(language, body), calls, 1 + len(DECISIONS[language].findall(body)),
                            dispatch_heads(language, body, candidates), local))
    return tuple(out)


def state_of(language: str, code: str, types: Sequence[TypeDecl], declared: Sequence[FunctionDecl]) -> Tuple[str, ...]:
    """Its global, `static` (Swift) or `object` / companion (Kotlin) `var`s: a stateful singleton."""
    everything = (0, len(code))
    outside_functions = blanked(code, [f.whole for f in declared], everything)
    found = GLOBAL_VAR.findall(blanked(code, [t.whole for t in types] + [f.whole for f in declared], everything))
    if language == "swift":
        found += STATE["swift"].findall(outside_functions)
    for t in types:
        if language == "kotlin" and t.kind in ("object", "companion"):
            found += STATE["kotlin"].findall(blanked(outside_functions, [o.whole for o in types], t.body))
    return tuple(sorted(set(found)))


def top_level(types: Sequence[TypeDecl]) -> List[TypeDecl]:
    """The declared types no other named type holds."""
    return [t for t in types if t.declared and not any(o is not t and o.name and inside(t.whole[0], o.body) for o in types)]


def public_functions(t: TypeDecl, declared: Sequence[FunctionDecl]) -> int:
    return sum(1 for f in declared if f.public and inside(f.whole[0], t.body))


def names_of(types: Sequence[TypeDecl], declared: Sequence[FunctionDecl]) -> Tuple[Name, ...]:
    """Its top-level types, each with its public functions, and its functions' own names (not `init`)."""
    out = [Name("type", t.name, public_functions(t, declared), t.line) for t in top_level(types)]
    short = [(f.name.rsplit(".", 1)[-1], f.line) for f in declared]
    return tuple(out + [Name("function", name, 0, line) for name, line in short if name not in ("init", "deinit")])


def defined_types(language: str, text: str) -> List[str]:
    """The type names a file declares (not extends): the import index's entries."""
    return [t.name for t in types_of(language, code_of(text)) if t.declared]


DELEGATE = re.compile(r"^[^\n=]*\bva[lr]\s[^\n=]*\bby\s+[\w.]+\s*\(", re.M)


def delegated_properties(language: str, code: str) -> List[Span]:
    """A Kotlin `val x by f(...)`: the delegate defers its work to the first read, so loading the file runs none of it."""
    if language != "kotlin":
        return []
    spans: List[Span] = []
    for m in DELEGATE.finditer(code):
        depth, end = 0, m.end() - 1
        for end in range(m.end() - 1, len(code)):
            depth += (code[end] == "(") - (code[end] == ")")
            if depth == 0:
                break
        spans.append((m.start(), end + 1))
    return spans


def module(language: str, path: str, text: str, defines: Dict[str, str], new: bool = False) -> Module:
    """One Swift or Kotlin file's facts; `defines` maps every type name of the language to the file declaring it."""
    code = code_of(text)
    types = types_of(language, code)
    declared = declared_functions(language, code, types)
    imports: FrozenSet[str] = frozenset(defines[t] for t in named_types(code, True) if defines.get(t, path) != path)
    load = blanked(code, [t.whole for t in types] + [f.whole for f in declared] + delegated_properties(language, code), (0, len(code)))
    count = optional_booleans.swift_count if language == "swift" else optional_booleans.kotlin_count
    return Module(language=language, path=path, package=os.path.dirname(path), names=names_of(types, declared),
                  effects=effects_in(language, code), state=state_of(language, code, types, declared),
                  import_io=sum(n for kind, n in effects_in(language, load).items() if kind in INJECTED),
                  abstract_types=len(ABSTRACT[language].findall(code)), imports=imports, new=new, optional_booleans=count(text),
                  functions=functions_of(language, code, declared, defines, path))


def modules(language: str, texts: Dict[str, str], added: FrozenSet[str] = frozenset()) -> Dict[str, Module]:
    """Every file of one language, read against the index of the types they declare (the first file declaring a name)."""
    defines: Dict[str, str] = {}
    for path, text in sorted(texts.items()):
        for name in defined_types(language, text):
            defines.setdefault(name, path)
    return {path: module(language, path, text, defines, path in added) for path, text in texts.items()}
