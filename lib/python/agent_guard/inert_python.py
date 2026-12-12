"""Inline Python that provably cannot run anything, read a credential or reach
the network (2026-12-06).

The secret guard denies an interpreter program that names `security`,
`pbpaste` or a 1Password broker, because the program may run it. Most such
programs only write prose that contains the word. `blank_inert_program` empties
the body of a Python heredoc when the program is in the closed language below,
so that the guard's shell-text rules see no program at all. Everything else,
including whatever this module merely fails to understand, is returned
unchanged and stays denied.

The language, checked on the syntax tree, never by running it:

- imports only the names listed in MODULES, and uses a module only as
  `module.listed_name`;
- builtins only from BUILTINS (no exec, eval, compile, getattr, __import__,
  globals, type, input), and attributes only from ATTRIBUTES, so neither a
  dunder nor a frame attribute can lead to one of those;
- no classes, decorators, attribute assignment, async code or `match`;
- every path it opens or builds has values this module can compute, none of
  them a credential file, and every path it writes is a document, not code
  or configuration that something runs later.

The shell around it is closed too: at most `cd DIR &&` before `python3 -`, the
output shown or piped to head, tail, wc or cat, and only the commands in
_AFTER later, so nothing can run what the program printed or wrote. Like
lib-python-heredoc.py, it assumes the standard library resolves normally.
"""

from __future__ import annotations

import ast
import builtins
import datetime
import pathlib
import posixpath
import re
from collections import Counter

from .inert_text import _writes_no_file
from .shell_grammar import _ASSIGNMENT, _OutsideGrammar, _command_words, _parse_segments

PROTECTED = re.compile(r"(?<![A-Za-z0-9_-])(?:security|pbpaste|op-automations|op-desktop)(?![A-Za-z0-9_-])")

MODULES = {
    "__future__": {"annotations"},
    "json": {"dump", "dumps", "load", "loads", "JSONDecodeError"},
    "re": {"sub", "subn", "compile", "search", "match", "fullmatch", "findall", "finditer", "split", "escape", "I", "M",
           "S", "X", "IGNORECASE", "MULTILINE", "DOTALL", "VERBOSE"},
    "pathlib": {"Path"},
    "sys": {"stdout", "stderr", "exit"},
    "csv": {"reader", "writer", "DictReader", "DictWriter", "QUOTE_ALL", "QUOTE_MINIMAL"},
    "datetime": {"date", "datetime", "time", "timedelta", "timezone"},
    "collections": {"Counter", "defaultdict", "OrderedDict", "deque"},
    "textwrap": {"dedent", "indent", "fill", "wrap", "shorten"},
    "itertools": {"chain", "groupby", "islice", "count", "product", "zip_longest", "combinations", "permutations",
                  "accumulate", "repeat"},
    "math": {"ceil", "floor", "sqrt", "log", "log10", "log2", "exp", "pi", "inf", "nan", "isnan", "isclose"},
}
BUILTINS = set(
    "print len range enumerate zip sorted reversed list dict set frozenset tuple str int float bool bytes min max sum any "
    "all map filter abs round repr isinstance open next iter ord chr slice divmod format exit __name__ Exception "
    "ValueError KeyError IndexError TypeError AssertionError SystemExit FileNotFoundError OSError StopIteration "
    "UnicodeDecodeError RuntimeError".split())


def _public(*kinds) -> set[str]:
    return {name for kind in kinds for name in dir(kind) if not name.startswith("_")}


_PATH_WRITES = {"write_text", "write_bytes", "touch"}
_PATH_BUILDS = {"joinpath", "with_name", "with_stem", "with_suffix"}
ATTRIBUTES = (
    _public(str, bytes, list, dict, set, tuple, int, float, Counter, datetime.date, datetime.datetime, datetime.timedelta,
            re.Pattern, re.Match)
    - {"format_map"}
    | {"read", "readline", "readlines", "write", "writelines", "flush", "close", "writerow", "writerows", "writeheader",
       "fieldnames"}
    | {"read_text", "read_bytes", "exists", "is_file", "is_dir", "name", "stem", "suffix", "suffixes", "parts", "parent",
       "expanduser", "resolve", "absolute", "as_posix", "home", "cwd"}
    | _PATH_WRITES | _PATH_BUILDS)

_REFUSED_NODES = (ast.ClassDef, ast.AsyncFunctionDef, ast.AsyncFor, ast.AsyncWith, ast.Await, ast.Global, ast.Nonlocal,
                  ast.Match)

# Suffixes of files that nothing runs, and JSON files whose strings are commands.
_DOCUMENTS = {".md", ".org", ".txt", ".json", ".jsonl", ".csv", ".tsv", ".html", ".bib", ".rst"}
_COMMAND_FILES = re.compile(r"(?:settings(?:\.local)?|hooks|package|tasks|launch|\.?mcp|\.claude|composer|deno)\.json", re.I)
_CREDENTIAL_PATH = re.compile(
    r"(?:^|/)(?:\.ssh|\.gnupg|\.aws|\.azure|\.kube|\.docker|\.1password|\.gmail-mcp[^/]*|\.codex[^/]*"
    r"|Keychains|op-automations|slack-chrome|Google/Chrome|\.config/(?:gh|gcloud|op|agent-guard))(?:/|$)"
    r"|(?:^|/)\.(?:netrc|npmrc|pypirc|pgpass|env|envrc|git-credentials|credentials|[a-z_]*_history|zsh_sessions"
    r"|mcp|claude\.json)(?:[./]|$)"
    r"|zshenv-secrets|(?:^|/)(?:id_[^/]*|hosts\.yml|auth\.json|mcp\.json|cookies[^/]*|login data[^/]*)$"
    r"|\.(?:pem|key|p12|pfx|keychain(?:-db)?|kdbx|sqlite3?|db)$|^/(?:dev|proc)(?:/|$)", re.I)
# In a file name, these words mark a credential store unless the file is prose.
_CREDENTIAL_WORD = re.compile(r"secret|credential|token|passw|private", re.I)
_PROSE = {".md", ".org", ".rst", ".html", ".bib"}

# A field of str.format that looks inside its argument can walk from a generator
# or function to os.environ.
_FORMAT_LOOKUP = re.compile(r"\{[^{}:!]*[.\[]")

_HOME = "/HOME"
_LIMIT = 300


class _Refused(Exception):
    """Why a program is outside the language, in words for the denial."""


# The brokers' own scripts. _CREDENTIAL_PATH names `op-automations` for its
# cache directory (~/.local/state/op-automations), which holds secrets; the
# script bin/op-automations is source code, and reading it shows none.
_BROKER_SCRIPT = re.compile(r"(?:^|/)bin/op-(?:automations|desktop)$")


def _credential(path: str) -> bool:
    path = posixpath.normpath(path)
    if _BROKER_SCRIPT.search(path):
        return False
    return (_CREDENTIAL_PATH.search(path) is not None
            or (_CREDENTIAL_WORD.search(posixpath.basename(path)) is not None
                and posixpath.splitext(path)[1].lower() not in _PROSE))


def _document(path: str) -> bool:
    return (posixpath.splitext(path)[1].lower() in _DOCUMENTS
            and not _COMMAND_FILES.fullmatch(posixpath.basename(posixpath.normpath(path))))


class _Program:
    """One parsed program; check() raises _Refused unless it is in the language."""

    def __init__(self, tree: ast.Module, directory: str = "", inline: bool = False):
        self.inline = inline          # given with -c: see inline_refusal
        self.directory = directory    # where the command changes to first
        self.nodes = list(ast.walk(tree))
        self.parents = {child: parent for parent in self.nodes for child in ast.iter_child_nodes(parent)}
        self.modules: dict[str, str] = {}    # local name -> module
        self.objects: dict[str, str] = {}    # local name -> "module.name"
        self.bindings: dict[str, list[ast.AST]] = {}
        self.loads: dict[str, list[ast.Name]] = {}

    def check(self) -> None:
        self.collect()
        for name in sorted(set(self.bindings) & (set(self.modules) | set(self.objects) | {"open"})):
            raise _Refused(f"it rebinds `{name}`")
        # Bound in one scope, such a name is still the builtin in another.
        for name in sorted({*self.bindings, *self.modules, *self.objects}):
            if name.startswith("__") or (hasattr(builtins, name) and name not in BUILTINS):
                raise _Refused(f"it uses `{name}` as a name")
        for node in self.nodes:
            if isinstance(node, _REFUSED_NODES):
                raise _Refused(f"it uses `{type(node).__name__}`")
            if isinstance(node, ast.FunctionDef) and node.decorator_list:
                raise _Refused("it uses a decorator")
            if isinstance(node, ast.Name):
                self.check_name(node)
            elif isinstance(node, ast.Attribute):
                self.check_attribute(node)
            elif isinstance(node, (ast.BinOp, ast.AugAssign)) and isinstance(node.op, ast.Div) and self.uses_paths():
                if isinstance(node, ast.AugAssign):
                    raise _Refused("it builds a path with `/=`")
                self.safe_paths(node)

    def uses_paths(self) -> bool:
        return "pathlib" in self.modules.values() or "pathlib.Path" in self.objects.values()

    def imported(self, table: dict[str, str], name: str, target: str) -> None:
        if {**self.modules, **self.objects}.get(name, target) != target:
            raise _Refused(f"it imports two things as `{name}`")
        table[name] = target

    def collect(self) -> None:
        for node in self.nodes:
            if isinstance(node, ast.Import):
                for alias in node.names:
                    if alias.name not in MODULES:
                        raise _Refused(f"it imports `{alias.name}`")
                    self.imported(self.modules, alias.asname or alias.name, alias.name)
            elif isinstance(node, ast.ImportFrom):
                for alias in node.names:
                    if node.level or alias.name not in MODULES.get(node.module or "", ()):
                        raise _Refused(f"it imports `{alias.name}` from `{node.module}`")
                    self.imported(self.objects, alias.asname or alias.name, f"{node.module}.{alias.name}")
            elif isinstance(node, ast.Name):
                (self.loads if isinstance(node.ctx, ast.Load) else self.bindings).setdefault(node.id, []).append(node)
            elif isinstance(node, ast.arg):
                self.bindings.setdefault(node.arg, []).append(node)
            elif isinstance(node, (ast.FunctionDef, ast.ExceptHandler)) and node.name:
                self.bindings.setdefault(node.name, []).append(node)

    # --- names and attributes ---------------------------------------------------

    def called(self, node: ast.AST) -> ast.Call | None:
        """The call NODE is the function of."""
        parent = self.parents.get(node)
        return parent if isinstance(parent, ast.Call) and parent.func is node else None

    def check_name(self, node: ast.Name) -> None:
        if not isinstance(node.ctx, ast.Load):
            return
        parent = self.parents.get(node)
        if node.id in self.modules:
            if not (isinstance(parent, ast.Attribute) and parent.value is node):
                raise _Refused(f"it passes the module `{node.id}` around")
        elif self.objects.get(node.id) == "pathlib.Path":
            self.check_path_class(node)
        elif node.id in self.objects or node.id in self.bindings:
            return
        elif node.id not in BUILTINS:
            raise _Refused(f"it uses `{node.id}`")
        elif node.id == "open":
            self.check_open(self.called(node))

    def check_attribute(self, node: ast.Attribute) -> None:
        if not isinstance(node.ctx, ast.Load):
            raise _Refused("it assigns an attribute")
        if isinstance(node.value, ast.Name) and node.value.id in self.modules:
            module = self.modules[node.value.id]
            if node.attr not in MODULES[module] and not (self.inline and module == "sys" and node.attr in ("stdin", "argv")):
                raise _Refused(f"it uses `{module}.{node.attr}`")
            if module == "pathlib":
                self.check_path_class(node)
            return
        if node.attr not in ATTRIBUTES:
            raise _Refused(f"it uses the attribute `.{node.attr}`")
        if node.attr not in _PATH_WRITES | _PATH_BUILDS | {"replace", "copy", "format"}:
            return
        call = self.called(node)
        if call is None:
            raise _Refused(f"it passes `.{node.attr}` around")
        if node.attr == "format":
            template = node.value.value if isinstance(node.value, ast.Constant) else None
            if not isinstance(template, str) or _FORMAT_LOOKUP.search(template):
                raise _Refused("it calls `.format` on something other than a literal with plain fields")
            return
        if node.attr in _PATH_WRITES:
            self.safe_paths(node.value, written=True)
        elif node.attr in _PATH_BUILDS:
            self.safe_paths(call)
        # str.replace takes two or three arguments and datetime.replace named
        # ones; with one argument it is Path.replace, which moves a file.
        # Path.copy takes a target, the copy of a container nothing.
        elif node.attr == "replace":
            named = {keyword.arg for keyword in call.keywords}
            if (any(isinstance(value, ast.Starred) for value in call.args) or len(call.args) == 1
                    or None in named or "target" in named):
                raise _Refused("it may move a file with `.replace`")
        elif call.args or call.keywords:
            raise _Refused("it may copy a file with `.copy`")

    def check_path_class(self, node: ast.AST) -> None:
        """`Path` may only be called, or give Path.home() and Path.cwd()."""
        parent = self.parents.get(node)
        if isinstance(parent, ast.Attribute) and parent.attr in ("home", "cwd") and self.called(parent) is not None:
            return
        call = self.called(node)
        if call is None:
            raise _Refused("it passes the class `Path` around")
        self.safe_paths(call)

    def check_open(self, call: ast.Call | None) -> None:
        if call is None:
            raise _Refused("it passes `open` around")
        mode: ast.AST | None = call.args[1] if len(call.args) > 1 else None
        for keyword in call.keywords:
            if keyword.arg == "mode" and mode is None:
                mode = keyword.value
            elif keyword.arg not in ("encoding", "newline", "errors"):
                raise _Refused("it calls `open` with an option the guard does not read")
        if not 1 <= len(call.args) <= 2 or (mode is not None and not (
                isinstance(mode, ast.Constant) and isinstance(mode.value, str))):
            raise _Refused("it calls `open` with arguments the guard cannot read")
        self.safe_paths(call.args[0], written=mode is not None and bool(set(mode.value) - set("rbt")))

    # --- path values --------------------------------------------------------------

    def safe_paths(self, node: ast.AST, written: bool = False) -> None:
        values = self.values(node, frozenset())
        if values is None:
            raise _Refused("it opens or builds a path the guard cannot compute")
        values = {posixpath.join(self.directory, value) for value in values}
        if written and self.inline:
            raise _Refused("it writes a file")
        if any(_credential(value) for value in values):
            raise _Refused("it names a file that can hold credentials")
        if written and not all(_document(value) for value in values):
            raise _Refused("it writes a file that is not a plain document (" + ", ".join(sorted(_DOCUMENTS)) + ")")

    def values(self, node: ast.AST, seen: frozenset) -> set[str] | None:
        """Every string or path NODE can be, or None when that is not known."""
        found = self._values(node, seen)
        return None if found is None or len(found) > _LIMIT else found

    @staticmethod
    def combined(left: set[str] | None, right: set[str] | None, join) -> set[str] | None:
        if left is None or right is None or len(left) * len(right) > _LIMIT:
            return None
        return {join(x, y) for x in left for y in right}

    def is_path_class(self, node: ast.AST) -> bool:
        if isinstance(node, ast.Name):
            return self.objects.get(node.id) == "pathlib.Path"
        return (isinstance(node, ast.Attribute) and node.attr == "Path" and isinstance(node.value, ast.Name)
                and self.modules.get(node.value.id) == "pathlib")

    def _values(self, node: ast.AST, seen: frozenset) -> set[str] | None:
        if isinstance(node, ast.Constant):
            return {node.value} if isinstance(node.value, str) else None
        if isinstance(node, ast.Name):
            return self.name_values(node.id, seen)
        if isinstance(node, ast.BinOp) and isinstance(node.op, (ast.Add, ast.Div)):
            return self.combined(self.values(node.left, seen), self.values(node.right, seen),
                                 posixpath.join if isinstance(node.op, ast.Div) else str.__add__)
        if isinstance(node, ast.JoinedStr):
            out: set[str] | None = {""}
            for part in node.values:
                if isinstance(part, ast.FormattedValue):
                    if part.conversion != -1 or part.format_spec is not None:
                        return None
                    part = part.value
                out = self.combined(out, self.values(part, seen), str.__add__)
            return out
        if isinstance(node, ast.Attribute) and node.attr == "parent":
            values = self.values(node.value, seen)
            return None if values is None else {posixpath.dirname(value) or "." for value in values}
        if not isinstance(node, ast.Call) or node.keywords:
            return None
        if self.is_path_class(node.func):
            return self.joined(node.args, {""}, seen) if node.args else {"."}
        if isinstance(node.func, ast.Name) and node.func.id == "str" and "str" not in self.bindings and len(node.args) == 1:
            return self.values(node.args[0], seen)
        if not isinstance(node.func, ast.Attribute):
            return None
        method, receiver = node.func.attr, node.func.value
        if self.is_path_class(receiver):
            return {_HOME} if method == "home" else {"."} if method == "cwd" else None
        base = self.values(receiver, seen)
        if base is None:
            return None
        if method in ("expanduser", "resolve", "absolute", "as_posix") and not node.args:
            return base
        if method == "joinpath":
            return self.joined(node.args, base, seen)
        if method in ("with_name", "with_stem", "with_suffix") and len(node.args) == 1:
            try:
                return self.combined(base, self.values(node.args[0], seen),
                                     lambda x, y: str(getattr(pathlib.PurePosixPath(x), method)(y)))
            except ValueError:
                return None
        return None

    def joined(self, arguments: list[ast.expr], base: set[str] | None, seen: frozenset) -> set[str] | None:
        for argument in arguments:
            base = self.combined(base, self.values(argument, seen), posixpath.join)
        return base

    def name_values(self, name: str, seen: frozenset) -> set[str] | None:
        """The values of every binding of NAME in any scope, so whichever one
        a use refers to is among them."""
        if name in seen or name not in self.bindings:
            return None
        out: set[str] = set()
        for binding in self.bindings[name]:
            sources = self.sources(binding)
            if sources is None:
                return None
            for source in sources:
                values = self.values(source, seen | {name})
                if values is None:
                    return None
                out |= values
        return out

    def sources(self, binding: ast.AST) -> list[ast.AST] | None:
        """The expressions a binding of a name takes its value from."""
        if isinstance(binding, ast.arg):
            return self.argument_sources(binding)
        parent = self.parents.get(binding)
        if isinstance(parent, ast.Assign):
            return [parent.value] if binding in parent.targets else None
        index = None
        if isinstance(parent, ast.Tuple):
            index, binding, parent = parent.elts.index(binding), parent, self.parents.get(parent)
        if not (isinstance(parent, (ast.For, ast.comprehension)) and parent.target is binding):
            return None
        items = self.items(parent.iter, pairs=index is not None)
        if items is None or index is None:
            return items
        rows = [getattr(item, "elts", None) for item in items]
        if any(row is None or len(row) != len(binding.elts) for row in rows) or any(
                isinstance(element, ast.Starred) for row in [*rows, binding.elts] for element in row):
            return None
        return [row[index] for row in rows]

    def items(self, node: ast.AST, pairs: bool) -> list[ast.AST] | None:
        """The elements of a literal sequence, or the pairs of a literal
        dictionary's .items(), written in place or bound once to a name that
        is only iterated."""
        dictionary = False
        if (pairs and isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute) and node.func.attr == "items"
                and not node.args and not node.keywords):
            node, dictionary = node.func.value, True
        if isinstance(node, ast.Name):
            bound = self.bindings.get(node.id, [])
            statement = self.parents.get(bound[0]) if len(bound) == 1 else None
            if not (isinstance(statement, ast.Assign) and statement.targets == bound
                    and all(self.only_iterated(load) for load in self.loads.get(node.id, []))):
                return None
            node = statement.value
        if dictionary:
            if not isinstance(node, ast.Dict) or None in node.keys:
                return None
            return [ast.Tuple(elts=[key, value], ctx=ast.Load()) for key, value in zip(node.keys, node.values)]
        if not isinstance(node, (ast.List, ast.Tuple)) or any(isinstance(item, ast.Starred) for item in node.elts):
            return None
        return list(node.elts)

    def only_iterated(self, load: ast.AST) -> bool:
        parent = self.parents.get(load)
        if isinstance(parent, ast.Attribute) and parent.attr == "items" and (call := self.called(parent)) is not None:
            load, parent = call, self.parents.get(call)
        if isinstance(parent, (ast.For, ast.comprehension)):
            return parent.iter is load
        return (isinstance(parent, ast.Call) and isinstance(parent.func, ast.Name) and parent.func.id == "len"
                and "len" not in self.bindings)

    def argument_sources(self, argument: ast.arg) -> list[ast.AST] | None:
        """What every call passes for a plain positional parameter of a
        function that is defined once and only called."""
        signature = self.parents.get(argument)
        function = self.parents.get(signature)
        if not isinstance(function, ast.FunctionDef) or len(self.bindings[function.name]) != 1:
            return None
        if (signature.vararg or signature.kwarg or signature.kwonlyargs or signature.defaults or signature.posonlyargs
                or argument not in signature.args):
            return None
        index, sources = signature.args.index(argument), []
        for load in self.loads.get(function.name, []):
            call = self.called(load)
            if (call is None or call.keywords or len(call.args) != len(signature.args)
                    or any(isinstance(value, ast.Starred) for value in call.args)):
                return None
            sources.append(call.args[index])
        return sources


# --- the shell around the program ---------------------------------------------------

_COMMAND = re.compile(
    r"\s*(?:cd[ \t]+(?P<directory>'[^'\n]*'|\"[^\"$`\\\n]*\"|[A-Za-z0-9_./~@%+=:,-]+)[ \t]*&&[ \t]*)?"
    r"(?:/[A-Za-z0-9_./-]+/)?python(?:3(?:\.[0-9]+)?)?(?:[ \t]+-)?[ \t]*<<[ \t]*"
    r"(?:'(?P<single>[A-Za-z_][A-Za-z0-9_]*)'|\"(?P<double>[A-Za-z_][A-Za-z0-9_]*)\")"
    r"(?:[ \t]*2>&1)?(?:[ \t]*\|[ \t]*(?:head|tail|wc|cat)(?:[ \t]+-?[A-Za-z0-9]+)*)*[ \t]*\n")
# Commands that may follow the program: none runs a file or what it reads.
_AFTER = {"ls", "wc", "head", "tail", "cat", "grep", "echo", "true"}
_AFTER_GIT = {"diff", "status", "log", "show", "add"}


def _split(command: str) -> tuple[str, str, str] | None:
    """COMMAND as the text before the body of its first heredoc, that body, and
    the rest from the delimiter line on; None unless a Python program in the
    shape above reads it."""
    opener = _COMMAND.match(command)
    if opener is None:
        return None
    delimiter = opener["single"] or opener["double"]
    lines = command[opener.end():].split("\n")
    if delimiter not in lines:
        return None
    end = lines.index(delimiter)
    return command[:opener.end()], "\n".join(lines[:end]), "\n".join(lines[end:])


def _harmless_rest(rest: str) -> bool:
    after = rest.partition("\n")[2]
    if not after.strip():
        return True
    try:
        segments = _parse_segments(after)
    except _OutsideGrammar:
        return False
    for stage in (stage for segment in segments for stage in segment.stages):
        words = _command_words(stage)
        if words is None or _ASSIGNMENT.match(stage) or not _writes_no_file(stage):
            return False
        if words[0] == "git":
            if len(words) < 2 or words[1] not in _AFTER_GIT or "--ext-diff" in words:
                return False
        elif words[0] not in _AFTER:
            return False
    return True


def _judge(before: str, body: str, rest: str) -> None:
    """Raise _Refused unless the program is inert and names a protected tool
    only in strings and comments."""
    _judge_program(body, (_COMMAND.match(before)["directory"] or "").strip("'\""))
    if not _harmless_rest(rest):
        raise _Refused("another command in the same call could run what it prints or writes")


def _judge_program(body: str, directory: str = "", inline: bool = False) -> None:
    try:
        tree = ast.parse(body)
    except (SyntaxError, ValueError, RecursionError, MemoryError) as error:
        raise _Refused("it does not parse as Python") from error
    for node in ast.walk(tree):
        for name in (getattr(node, field, None) for field in ("id", "attr", "arg", "name", "asname", "module")):
            if isinstance(name, str) and PROTECTED.search(name):
                raise _Refused(f"`{name}` is a name in it, not text")
    try:
        _Program(tree, directory, inline).check()
    except RecursionError as error:
        raise _Refused("it is too deeply nested to check") from error


def inline_refusal(code: str) -> str:
    """Why CODE, the program of `python3 -c`, is not inert; "" when it is. It may
    read its standard input and arguments, which are data there, and may write
    no file, so the commands around it need no check."""
    try:
        _judge_program(code, inline=True)
    except _Refused as error:
        return str(error)
    return ""


def refusal(command: str) -> str | None:
    """Why the Python heredoc of COMMAND is not inert: "" when it is, None when
    COMMAND does not have the shape above."""
    parts = _split(command)
    if parts is None:
        return None
    try:
        _judge(*parts)
    except _Refused as error:
        return str(error)
    return ""


def blank_inert_program(command: str) -> str:
    """COMMAND with the body of its Python heredoc emptied when the program is
    inert (see above); COMMAND unchanged otherwise."""
    if refusal(command) != "":
        return command
    before, _, rest = _split(command)
    return before + rest
