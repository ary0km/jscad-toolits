"""Small AutoLISP subset that executes the AAD sources outside CAD.

The evaluator runs the real ``.lsp`` forms. Host services that need a
drawing editor (registry, ActiveX, commands, reactors) are absent: a call
that the Lisp wraps in ``vl-catch-all-apply`` becomes a caught error, and
the few calls the tests actually reach are provided here.

``open`` accepts both ``\\`` and ``/`` so ``aad-join-path`` (which always
inserts a backslash) can see the toolkit folder on Linux. ``trans`` is the
identity, so points passed in are already UCS XY. ``getstring`` reads a
scripted queue. None of that reimplements an AAD rule; the Lisp does.
"""

from __future__ import annotations

import math
import os
import re
from pathlib import Path


class LispError(Exception):
    pass


class LispFail:
    """Object returned by vl-catch-all-apply when the call raises."""

    def __init__(self, error):
        self.error = error

    def __repr__(self):
        return f"LispFail({self.error!r})"


class Symbol:
    _cache = {}

    def __init__(self, name):
        self.name = name

    @classmethod
    def intern(cls, name):
        key = name.upper()
        found = cls._cache.get(key)
        if found is None:
            found = cls(key)
            cls._cache[key] = found
        return found

    def __repr__(self):
        return self.name

    def __eq__(self, other):
        return isinstance(other, Symbol) and self.name == other.name

    def __hash__(self):
        return hash(self.name)


class Pair:
    """Improper list cell. Proper lists are Python lists; nil is None."""

    def __init__(self, car, cdr):
        self.car = car
        self.cdr = cdr

    def __repr__(self):
        return f"({self.car!r} . {self.cdr!r})"


class EName:
    def __init__(self, n):
        self.n = n

    def __repr__(self):
        return f"<EName {self.n}>"

    def __hash__(self):
        return hash(self.n)

    def __eq__(self, other):
        return isinstance(other, EName) and self.n == other.n


class SelSet:
    def __init__(self, ents):
        self.ents = list(ents)


class _EOF:
    def __repr__(self):
        return "EOF"


EOF = _EOF()

_NUMBER = re.compile(r"[+-]?(\d+(\.\d*)?|\.\d+)([eE][+-]?\d+)?\Z")
_DELIM = set(" \t\r\n\f\v()\";'")


def _is_int(value):
    return isinstance(value, int) and not isinstance(value, bool)


def _is_num(value):
    return _is_int(value) or isinstance(value, float)


class Env:
    def __init__(self):
        self.values = {}
        self.present = set()

    def is_bound(self, sym):
        return sym.name in self.present

    def get(self, sym):
        return self.values[sym.name]

    def bind(self, sym, value):
        name = sym.name
        previous = (name in self.present, self.values.get(name))
        self.present.add(name)
        self.values[name] = value
        return previous

    def restore(self, sym, previous):
        name = sym.name
        was, value = previous
        if was:
            self.present.add(name)
            self.values[name] = value
        else:
            self.present.discard(name)
            self.values.pop(name, None)

    def setq(self, sym, value):
        self.present.add(sym.name)
        self.values[sym.name] = value


class UserFunc:
    def __init__(self, params, locals_, body):
        self.params = params
        self.locals = locals_
        self.body = body


class Builtin:
    def __init__(self, name, fn):
        self.name = name
        self.fn = fn

    def __repr__(self):
        return f"#<subr {self.name}>"


def car(value):
    if value is None:
        return None
    if isinstance(value, list):
        return value[0] if value else None
    if isinstance(value, Pair):
        return value.car
    raise LispError(f"car of {value!r}")


def cdr(value):
    if value is None:
        return None
    if isinstance(value, list):
        if len(value) <= 1:
            return None
        return value[1:]
    if isinstance(value, Pair):
        return value.cdr
    raise LispError(f"cdr of {value!r}")


def cons(left, right):
    if right is None:
        return [left]
    if isinstance(right, list):
        return [left, *right]
    return Pair(left, right)


def cxr(code, value):
    for op in reversed(code):
        value = car(value) if op == "A" else cdr(value)
    return value


def _chain(items, tail):
    result = tail
    for item in reversed(items):
        result = cons(item, result)
    return result


def _items(value):
    if value is None:
        return []
    if isinstance(value, list):
        return list(value)
    out = []
    while isinstance(value, Pair):
        out.append(value.car)
        value = value.cdr
    if value is not None:
        raise LispError(f"improper list in call: {value!r}")
    return out


def _coords(point):
    z = cxr("ADD", point)
    return (
        float(car(point)),
        float(cxr("AD", point)),
        0.0 if z is None else float(z),
    )


def _truthy_symbol():
    return Symbol.intern("T")


class Reader:
    def __init__(self, text):
        self.text = text
        self.n = len(text)
        self.i = 0
        self.line = 1

    def _peek(self):
        if self.i >= self.n:
            return ""
        return self.text[self.i]

    def _get(self):
        char = self.text[self.i]
        self.i += 1
        if char == "\n":
            self.line += 1
        return char

    def _skip(self):
        while self.i < self.n:
            char = self._peek()
            if char in " \t\r\n\f\v":
                self._get()
                continue
            if char == ";":
                while self.i < self.n and self._peek() != "\n":
                    self._get()
                continue
            break

    def read_form(self):
        self._skip()
        if self.i >= self.n:
            return EOF
        char = self._peek()
        if char == "(":
            return self._read_list()
        if char == ")":
            raise LispError(f"unexpected ) at line {self.line}")
        if char == "'":
            self._get()
            inner = self.read_form()
            if inner is EOF:
                raise LispError(f"quote at end of file, line {self.line}")
            return [Symbol.intern("QUOTE"), inner]
        if char == '"':
            return self._read_string()
        return self._classify(self._read_token())

    def _is_lone_dot(self):
        nxt = self.i + 1
        if nxt >= self.n:
            return True
        return self.text[nxt] in _DELIM

    def _read_list(self):
        self._get()
        items = []
        while True:
            self._skip()
            if self.i >= self.n:
                raise LispError(f"unclosed list at line {self.line}")
            if self._peek() == ")":
                self._get()
                return _chain(items, None)
            if self._peek() == "." and self._is_lone_dot():
                self._get()
                tail = self.read_form()
                if tail is EOF:
                    raise LispError(f"dotted list ended early at line {self.line}")
                self._skip()
                if self._peek() != ")":
                    raise LispError(f"malformed dotted list at line {self.line}")
                self._get()
                return _chain(items, tail)
            item = self.read_form()
            if item is EOF:
                raise LispError(f"unclosed list at line {self.line}")
            items.append(item)

    def _read_token(self):
        chars = []
        while self.i < self.n and self._peek() not in _DELIM:
            chars.append(self._get())
        if not chars:
            raise LispError(f"empty token at line {self.line}")
        return "".join(chars)

    def _classify(self, token):
        if _NUMBER.fullmatch(token):
            if re.search(r"[.eE]", token):
                return float(token)
            return int(token)
        if token.upper() == "NIL":
            return None
        return Symbol.intern(token)

    def _read_string(self):
        self._get()
        chars = []
        while self.i < self.n:
            char = self._get()
            if char == '"':
                return "".join(chars)
            if char == "\\":
                if self.i >= self.n:
                    break
                esc = self._get()
                mapped = {"n": "\n", "t": "\t", "r": "\r", "\\": "\\", '"': '"', "e": "\x1b"}
                chars.append(mapped.get(esc, esc))
                continue
            chars.append(char)
        raise LispError(f"unclosed string at line {self.line}")


def _short(form):
    text = repr(form)
    if len(text) > 240:
        return text[:240] + "..."
    return text


class Interpreter:
    def __init__(self):
        self.env = Env()
        self.specials = {}
        self.sysvars = {}
        self.inputs = []
        self.prompts = []
        self.output = []
        self.loaded = []
        self.load_errors = []
        self.drawing = {}
        self._ename_seq = 0
        t_symbol = _truthy_symbol()
        self.env.setq(t_symbol, t_symbol)
        self.env.setq(Symbol.intern("PI"), math.pi)
        self._install_specials()
        self._install_builtins()

    def set_var(self, name, value):
        self.sysvars[name.upper()] = value

    def call(self, name, *args):
        function = self.eval(Symbol.intern(name))
        return self.apply(function, list(args))

    def load_path(self, path):
        path = str(path)
        text = Path(path).read_text(encoding="latin-1")
        reader = Reader(text)
        last = None
        while True:
            form = reader.read_form()
            if form is EOF:
                return last
            try:
                last = self.eval(form)
            except Exception as exc:
                raise LispError(
                    f"{path}:{reader.line}: {exc}\n  form: {_short(form)}"
                ) from exc

    def add_entity(self, dxf):
        self._ename_seq += 1
        ename = EName(self._ename_seq)
        self.drawing[ename] = dxf
        return ename

    def eval(self, form):
        if form is None or _is_num(form) or isinstance(form, str):
            return form
        if isinstance(form, Symbol):
            if not self.env.is_bound(form):
                raise LispError(f"unbound symbol {form.name}")
            return self.env.get(form)
        if isinstance(form, list):
            if not form:
                return None
            head = form[0]
            if isinstance(head, Symbol) and head.name in self.specials:
                return self.specials[head.name](form[1:])
            function = self.eval(head)
            args = [self.eval(arg) for arg in form[1:]]
            return self.apply(function, args)
        raise LispError(f"cannot eval {_short(form)}")

    def apply(self, function, args):
        if isinstance(function, Symbol):
            if not self.env.is_bound(function):
                raise LispError(f"unbound function {function.name}")
            function = self.env.get(function)
        if isinstance(function, UserFunc):
            return self._apply_user(function, args)
        if isinstance(function, Builtin):
            return function.fn(*args)
        raise LispError(f"not a function: {_short(function)}")

    def _apply_user(self, function, args):
        if len(args) != len(function.params):
            raise LispError(
                f"arity: expected {len(function.params)} got {len(args)}"
            )
        saved = []
        for sym, value in zip(function.params, args):
            saved.append((sym, self.env.bind(sym, value)))
        for sym in function.locals:
            saved.append((sym, self.env.bind(sym, None)))
        try:
            result = None
            for form in function.body:
                result = self.eval(form)
            return result
        finally:
            for sym, previous in reversed(saved):
                self.env.restore(sym, previous)

    def _install_specials(self):
        self.specials = {
            "QUOTE": self._quote,
            "SETQ": self._setq,
            "DEFUN": self._defun,
            "IF": self._if,
            "COND": self._cond,
            "AND": self._and,
            "OR": self._or,
            "WHILE": self._while,
            "FOREACH": self._foreach,
            "PROGN": self._progn,
        }

    def _quote(self, args):
        if len(args) != 1:
            raise LispError("quote")
        return args[0]

    def _setq(self, args):
        if len(args) % 2 != 0:
            raise LispError("setq needs pairs")
        result = None
        for index in range(0, len(args), 2):
            name = args[index]
            if not isinstance(name, Symbol):
                raise LispError(f"setq of {_short(name)}")
            result = self.eval(args[index + 1])
            self.env.setq(name, result)
        return result

    def _defun(self, args):
        if len(args) < 2:
            raise LispError("defun")
        name = args[0]
        if not isinstance(name, Symbol):
            raise LispError("defun name")
        params, locals_ = _split_params(args[1])
        self.env.setq(name, UserFunc(params, locals_, args[2:]))
        return name

    def _if(self, args):
        if len(args) not in (2, 3):
            raise LispError("if")
        if self.eval(args[0]) is not None:
            return self.eval(args[1])
        if len(args) == 3:
            return self.eval(args[2])
        return None

    def _cond(self, clauses):
        for clause in clauses:
            forms = _items(clause)
            if not forms:
                continue
            test = self.eval(forms[0])
            if test is None:
                continue
            result = test
            for form in forms[1:]:
                result = self.eval(form)
            return result
        return None

    def _and(self, args):
        result = _truthy_symbol()
        for arg in args:
            result = self.eval(arg)
            if result is None:
                return None
        return result

    def _or(self, args):
        for arg in args:
            result = self.eval(arg)
            if result is not None:
                return result
        return None

    def _while(self, args):
        result = None
        while self.eval(args[0]) is not None:
            for form in args[1:]:
                result = self.eval(form)
        return result

    def _foreach(self, args):
        var = args[0]
        if not isinstance(var, Symbol):
            raise LispError("foreach variable")
        seq = self.eval(args[1])
        previous = self.env.bind(var, None)
        try:
            result = None
            while seq is not None:
                self.env.setq(var, car(seq))
                for form in args[2:]:
                    result = self.eval(form)
                seq = cdr(seq)
            return result
        finally:
            self.env.restore(var, previous)

    def _progn(self, args):
        result = None
        for arg in args:
            result = self.eval(arg)
        return result

    def _define(self, name, fn):
        self.env.setq(Symbol.intern(name), Builtin(name, fn))

    def _install_builtins(self):
        t_symbol = _truthy_symbol()

        def flag(ok):
            return t_symbol if ok else None

        def same(left, right):
            if _is_num(left) and _is_num(right):
                return float(left) == float(right)
            if isinstance(left, str) and isinstance(right, str):
                return left == right
            if isinstance(left, Symbol) and isinstance(right, Symbol):
                return left.name == right.name
            return left is None and right is None

        def less(left, right):
            if _is_num(left) and _is_num(right):
                return float(left) < float(right)
            if isinstance(left, str) and isinstance(right, str):
                return left < right
            raise LispError(f"cannot compare {_short(left)} and {_short(right)}")

        def nil_if_missing(fn):
            # AutoLISP arithmetic returns nil when any argument is nil.
            # aad-deg relies on that: a failed included angle stays nil.
            def wrapped(*args):
                if any(arg is None for arg in args):
                    return None
                return fn(*args)

            return wrapped

        def iadd(left, right):
            return left + right

        def isub(left, right):
            return left - right

        def imul(left, right):
            return left * right

        def idiv(left, right):
            if right == 0:
                raise LispError("division by zero")
            if _is_int(left) and _is_int(right):
                sign = -1 if (left < 0) ^ (right < 0) else 1
                return sign * (abs(left) // abs(right))
            return float(left) / float(right)

        def fold(op, args):
            result = args[0]
            for arg in args[1:]:
                if op is idiv:
                    result = idiv(result, arg)
                elif _is_int(result) and _is_int(arg):
                    result = op(result, arg)
                else:
                    result = op(float(result), float(arg))
            return result

        def lisp_equal(left, right, fuzz=None):
            if _is_num(left) and _is_num(right):
                if fuzz is None:
                    return flag(float(left) == float(right))
                return flag(abs(float(left) - float(right)) <= float(fuzz))
            if isinstance(left, str) and isinstance(right, str):
                return flag(left == right)
            if isinstance(left, Symbol) and isinstance(right, Symbol):
                return flag(left.name == right.name)
            if left is None and right is None:
                return t_symbol
            if isinstance(left, list) and isinstance(right, list):
                if len(left) != len(right):
                    return None
                for a, b in zip(left, right):
                    if lisp_equal(a, b, fuzz) is None:
                        return None
                return t_symbol
            if isinstance(left, Pair) and isinstance(right, Pair):
                if lisp_equal(left.car, right.car, fuzz) is None:
                    return None
                return lisp_equal(left.cdr, right.cdr, fuzz)
            return flag(left is right)

        def lisp_eq(left, right):
            if isinstance(left, Symbol) and isinstance(right, Symbol):
                return flag(left.name == right.name)
            if isinstance(left, str) and isinstance(right, str):
                return flag(left == right)
            if _is_num(left) and _is_num(right):
                return flag(float(left) == float(right))
            if left is None and right is None:
                return t_symbol
            return flag(left is right)

        def member(item, lst):
            while lst is not None:
                if lisp_equal(car(lst), item) is not None:
                    return lst
                lst = cdr(lst)
            return None

        def assoc(key, alist):
            while alist is not None:
                item = car(alist)
                if item is not None and lisp_equal(car(item), key) is not None:
                    return item
                alist = cdr(alist)
            return None

        def subst(new, old, lst):
            out = []
            while lst is not None:
                item = car(lst)
                out.append(new if lisp_equal(item, old) is not None else item)
                lst = cdr(lst)
            return out or None

        def vl_remove(item, lst):
            out = []
            while lst is not None:
                cur = car(lst)
                if lisp_equal(cur, item) is None:
                    out.append(cur)
                lst = cdr(lst)
            return out or None

        def nth(index, lst):
            index = int(index)
            while index > 0 and lst is not None:
                lst = cdr(lst)
                index -= 1
            if lst is None:
                return None
            return car(lst)

        def last(lst):
            if lst is None:
                return None
            while cdr(lst) is not None:
                lst = cdr(lst)
            return car(lst)

        def length(lst):
            count = 0
            while lst is not None:
                count += 1
                lst = cdr(lst)
            return count

        def reverse(lst):
            out = None
            while lst is not None:
                out = cons(car(lst), out)
                lst = cdr(lst)
            return out

        def append(*lists):
            out = []
            for lst in lists:
                while lst is not None:
                    out.append(car(lst))
                    lst = cdr(lst)
            return out or None

        def mapcar(fn, *seqs):
            if isinstance(fn, Symbol):
                fn = self.eval(fn)
            seqs = list(seqs)
            out = []
            while seqs and all(seq is not None for seq in seqs):
                out.append(self.apply(fn, [car(seq) for seq in seqs]))
                seqs = [cdr(seq) for seq in seqs]
            return out or None

        def lisp_type(value):
            if value is None:
                return None
            if _is_int(value):
                return Symbol.intern("INT")
            if isinstance(value, float):
                return Symbol.intern("REAL")
            if isinstance(value, str):
                return Symbol.intern("STR")
            if isinstance(value, Symbol):
                return Symbol.intern("SYM")
            if isinstance(value, (list, Pair)):
                return Symbol.intern("LIST")
            if isinstance(value, EName):
                return Symbol.intern("ENAME")
            if isinstance(value, (UserFunc, Builtin)):
                return Symbol.intern("SUBR")
            return Symbol.intern("STR")

        def distance(a, b):
            ax, ay, az = _coords(a)
            bx, by, bz = _coords(b)
            return math.sqrt((ax - bx) ** 2 + (ay - by) ** 2 + (az - bz) ** 2)

        def angle(a, b):
            ax, ay, _az = _coords(a)
            bx, by, _bz = _coords(b)
            return math.atan2(by - ay, bx - ax)

        def atan(y, x=None):
            if x is None:
                return math.atan(float(y))
            return math.atan2(float(y), float(x))

        def one_plus(value):
            if _is_int(value):
                return value + 1
            return float(value) + 1.0

        def one_minus(value):
            if _is_int(value):
                return value - 1
            return float(value) - 1.0

        def minus(*args):
            if len(args) == 1:
                value = args[0]
                return -value if _is_int(value) else -float(value)
            return fold(isub, args)

        def lisp_abs(value):
            if _is_int(value):
                return abs(value)
            return abs(float(value))

        def lisp_min(*args):
            result = args[0]
            for arg in args[1:]:
                if less(arg, result):
                    result = arg
            return result

        def lisp_max(*args):
            result = args[0]
            for arg in args[1:]:
                if less(result, arg):
                    result = arg
            return result

        def logand(*args):
            result = int(args[0])
            for arg in args[1:]:
                result &= int(arg)
            return result

        def substr(text, start, count=None):
            if not isinstance(text, str):
                raise LispError("substr")
            start = int(start)
            if start < 1:
                start = 1
            index = start - 1
            if index >= len(text):
                return ""
            if count is None:
                return text[index:]
            count = int(count)
            if count <= 0:
                return ""
            return text[index : index + count]

        def resolve_path(path):
            if not isinstance(path, str) or path == "":
                return None
            if os.path.isfile(path):
                return path
            alt = path.replace("\\", "/")
            if alt != path and os.path.isfile(alt):
                return alt
            return None

        def lisp_open(path, mode="r"):
            resolved = resolve_path(path)
            if resolved is None:
                return None
            return resolved

        def lisp_close(_handle):
            return None

        def lisp_load(path, onfail=None):
            name = path.replace("\\", "/").rsplit("/", 1)[-1] if isinstance(path, str) else str(path)
            resolved = resolve_path(path)
            if resolved is None:
                self.load_errors.append((path, "not found"))
                if onfail is not None:
                    return onfail
                raise LispError(f"load failed: {path}")
            try:
                result = self.load_path(resolved)
            except Exception as exc:
                self.load_errors.append((path, exc))
                if onfail is not None:
                    return onfail
                raise
            self.loaded.append(name)
            return result

        def getvar(name):
            if not isinstance(name, str):
                raise LispError("getvar")
            return self.sysvars.get(name.upper())

        def getstring(prompt=None):
            if prompt is not None:
                self.prompts.append(prompt)
            if not self.inputs:
                return None
            return self.inputs.pop(0)

        def getreal(prompt=None):
            if prompt is not None:
                self.prompts.append(prompt)
            if not self.inputs:
                return None
            value = self.inputs.pop(0)
            if _is_num(value):
                return value
            return None

        def princ(*args):
            if not args:
                return None
            self.output.append(args[0])
            return args[0]

        def prompt(text=None):
            self.prompts.append(text)
            return None

        def vl_catch(fn, args=None):
            try:
                if isinstance(fn, Symbol):
                    fn = self.eval(fn)
                return self.apply(fn, _items(args))
            except Exception as exc:
                return LispFail(exc)

        def entget(ename, _apps=None):
            return self.drawing.get(ename)

        def trans(point, _from, _to, _disp=None):
            return point

        def sslength(selection):
            return len(selection.ents)

        def ssname(selection, index):
            return selection.ents[int(index)]

        def boundp(sym):
            if not isinstance(sym, Symbol):
                return None
            return flag(self.env.is_bound(sym))

        builtins = {
            "CAR": car,
            "CDR": cdr,
            "CONS": cons,
            "LIST": lambda *args: list(args) or None,
            "APPEND": append,
            "REVERSE": reverse,
            "LENGTH": length,
            "NTH": nth,
            "LAST": last,
            "MEMBER": member,
            "ASSOC": assoc,
            "SUBST": subst,
            "VL-REMOVE": vl_remove,
            "MAPCAR": mapcar,
            "=": lambda *args: flag(all(same(args[0], other) for other in args[1:])) if len(args) >= 2 else t_symbol,
            "/=": lambda *args: flag(all(not same(a, b) for a, b in zip(args, args[1:]))),
            "<": lambda *args: flag(all(less(a, b) for a, b in zip(args, args[1:]))),
            ">": lambda *args: flag(all(less(b, a) for a, b in zip(args, args[1:]))),
            "<=": lambda *args: flag(all(not less(b, a) for a, b in zip(args, args[1:]))),
            ">=": lambda *args: flag(all(not less(a, b) for a, b in zip(args, args[1:]))),
            "EQ": lisp_eq,
            "EQUAL": lisp_equal,
            "NULL": lambda value: flag(value is None),
            "NOT": lambda value: flag(value is None),
            "LISTP": lambda value: flag(value is None or isinstance(value, (list, Pair))),
            "NUMBERP": lambda value: flag(_is_num(value)),
            "ZEROP": lambda value: flag(_is_num(value) and float(value) == 0.0),
            "BOUNDP": boundp,
            "TYPE": lisp_type,
            "+": nil_if_missing(lambda *args: fold(iadd, args) if args else 0),
            "-": nil_if_missing(minus),
            "*": nil_if_missing(lambda *args: fold(imul, args) if args else 1),
            "/": nil_if_missing(lambda *args: fold(idiv, args)),
            "1+": nil_if_missing(one_plus),
            "1-": nil_if_missing(one_minus),
            "ABS": nil_if_missing(lisp_abs),
            "FIX": nil_if_missing(lambda value: math.trunc(float(value))),
            "FLOAT": nil_if_missing(lambda value: float(value)),
            "REM": nil_if_missing(
                lambda a, b: (
                    int(a) - int(b) * math.trunc(int(a) / int(b))
                    if _is_int(a) and _is_int(b)
                    else float(a) - float(b) * math.trunc(float(a) / float(b))
                )
            ),
            "MIN": nil_if_missing(lisp_min),
            "MAX": nil_if_missing(lisp_max),
            "SQRT": nil_if_missing(lambda value: math.sqrt(float(value))),
            "SIN": nil_if_missing(lambda value: math.sin(float(value))),
            "COS": nil_if_missing(lambda value: math.cos(float(value))),
            "ATAN": nil_if_missing(atan),
            "LOGAND": logand,
            "DISTANCE": distance,
            "ANGLE": angle,
            "STRCAT": lambda *args: "".join(args),
            "SUBSTR": substr,
            "STRLEN": lambda text: len(text),
            "STRCASE": lambda text, lower=None: text.lower() if lower is not None else text.upper(),
            "ASCII": lambda text: ord(text[0]) if text else 0,
            "CHR": lambda code: chr(int(code)),
            "ITOA": lambda value: str(int(value)),
            "PRINC": princ,
            "PROMPT": prompt,
            "GETSTRING": getstring,
            "GETREAL": getreal,
            "GETVAR": getvar,
            "OPEN": lisp_open,
            "CLOSE": lisp_close,
            "LOAD": lisp_load,
            "VL-LOAD-COM": lambda: None,
            # Called as an argument of vl-catch-all-apply, so it is evaluated
            # before the catch. A missing drawing editor must not abort boot;
            # the apply around the method still fails and the lookup returns nil.
            "VLAX-GET-ACAD-OBJECT": lambda: Symbol.intern("<ACAD>"),
            "VL-CATCH-ALL-APPLY": vl_catch,
            "VL-CATCH-ALL-ERROR-P": lambda value: flag(isinstance(value, LispFail)),
            "ENTGET": entget,
            "TRANS": trans,
            "SSLENGTH": sslength,
            "SSNAME": ssname,
        }
        for name in ("CAAR", "CADR", "CDAR", "CDDR", "CADDR", "CADDDR"):
            code = name[1:-1]

            def make(code=code):
                return lambda value: cxr(code, value)

            builtins[name] = make()
        for name, fn in builtins.items():
            self._define(name, fn)


def _split_params(spec):
    items = _items(spec)
    names = []
    for item in items:
        if not isinstance(item, Symbol):
            raise LispError(f"bad parameter {_short(item)}")
        names.append(item)
    slash = Symbol.intern("/")
    if slash in names:
        index = names.index(slash)
        return names[:index], names[index + 1 :]
    return names, []
