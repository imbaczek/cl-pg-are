#!/usr/bin/env python3
"""Generate postgres-cases.lisp from a PostgreSQL test_regex module directory."""

import argparse
from collections import Counter
from hashlib import sha256
from pathlib import Path
import re
import sys


SOURCE_COMMIT = "45762084545ec14dbbe66ace1d69d7e89f8978ac"
SOURCE_HASHES = {
    "sql/test_regex.sql": "5a441e78be29b093208e87ec8d9f606494a018f0e09a339cd674e967c651e3f6",
    "expected/test_regex.out": "8ccd9a1225e108048d50fc7441af7e7cce4336347a8b1da36f1ed6a4139c5139",
}
SQL_STRING = r"(?:\$\$[\s\S]*?\$\$|[eE]'(?:''|\\[\s\S]|[^'\\])*'|'(?:''|[^'])*')"
CALL = re.compile(
    rf"^select \* from test_regex\(\s*"
    rf"({SQL_STRING}|repeat\({SQL_STRING}, \d+\)),\s*"
    rf"({SQL_STRING}),\s*({SQL_STRING})\);",
    re.MULTILINE,
)
SQL_ESCAPE = re.compile(r"\\([0-7]{1,3}|x[0-9a-fA-F]{1,2}|u[0-9a-fA-F]{4}|U[0-9a-fA-F]{8}|.)")
CONTROL = {"b": "\b", "f": "\f", "n": "\n", "r": "\r", "t": "\t"}
ARRAY_ITEM = re.compile(r'"((?:\\.|[^"\\])*)"|([^,}]+)', re.DOTALL)
ROW_COUNT = re.compile(r"^\((\d+) rows?\)$")


def decode_sql(token):
    if token.startswith("$$"):
        return token[2:-2]
    if token.startswith("repeat("):
        body, count = token[7:-1].rsplit(", ", 1)
        return decode_sql(body) * int(count)
    if not token[:1].lower() == "e":
        return token[1:-1].replace("''", "'")

    def unescape(match):
        escape = match[1]
        if escape[0] in "xUu" and len(escape) > 1:
            return chr(int(escape[1:], 16))
        if escape[0] in "01234567":
            return chr(int(escape, 8))
        return CONTROL.get(escape, escape)

    return SQL_ESCAPE.sub(unescape, token[2:-1]).replace("''", "'")


def calls(source):
    matches = list(CALL.finditer(source))
    if len(matches) != len(re.findall(r"^select \* from test_regex\(", source, re.MULTILINE)):
        raise ValueError("unparsed test_regex call")
    return matches


def decode_display(value):
    def unescape(match):
        escape = match[1]
        return chr(int(escape[1:], 16)) if len(escape) == 3 else CONTROL.get(escape, escape)

    return re.sub(r"\\(x[0-9A-Fa-f]{2}|.)", unescape, value, flags=re.DOTALL)


def output_rows(output):
    lines = output.strip("\n").split("\n")
    if lines[0].startswith("ERROR:  invalid regular expression: "):
        return ("error", lines[0].split(": ", 2)[-1])
    assert lines[0].strip() == "test_regex" and set(lines[1].strip()) == {"-"}
    rows = []
    cell = ""
    for line in lines[2:]:
        count = ROW_COUNT.fullmatch(line)
        if count:
            assert int(count[1]) == len(rows) and not cell
            return rows
        assert line.startswith(" "), line
        if line.endswith("+"):
            cell += line[1:-1].rstrip() + "\n"
            continue
        cell += line[1:].rstrip()
        assert cell.startswith("{") and cell.endswith("}"), cell
        fields = []
        cursor = 1
        while cursor < len(cell) - 1:
            match = ARRAY_ITEM.match(cell, cursor)
            assert match, cell
            quoted, plain = match.groups()
            fields.append(None if plain == "NULL" else decode_display(quoted if quoted is not None else plain))
            cursor = match.end()
            assert cell[cursor] in ",}"
            cursor += 1
        rows.append(fields)
        cell = ""
    raise ValueError("missing row count")


def matched_text(value, text):
    if value is None or value in text:
        return value
    # psql pads continuation lines, hiding trailing subject whitespace there.
    parts = value.split("\n")
    if len(parts) > 1 or "\t" in text:
        escaped = [re.sub(r"(?:\\ )+", r"[ \\t]+", re.escape(part)) for part in parts]
        pattern = r" *\n".join(escaped)
        options = set(re.findall(pattern, text))
        if len(options) == 1:
            return options.pop()
    raise ValueError(f"{value!r} is not unambiguously displayed in {text!r}")


def normalize_pattern(pattern, flags):
    if "q" in flags:
        return "***=" + pattern
    if pattern.startswith(("***?", "***=")):
        return pattern
    director = "***:" if pattern.startswith("***:") else ""
    body = pattern[len(director):]
    syntax = "" if director else ("b" if "b" in flags else "e" if "e" in flags and "a" not in flags else "")
    options = syntax + "".join(flag for flag in flags if flag in "npxw")
    if not options:
        return pattern
    if not syntax and re.match(r"\(\?[A-Za-z]", body):
        return director + "(?" + options + body[2:]
    return director + f"(?{options})" + body


def lisp(value):
    if value is None or value is False:
        return "nil"
    if value is True:
        return "t"
    if isinstance(value, int):
        return str(value)
    if isinstance(value, str):
        if re.search(r"[\x00-\x1f\x7f]", value):
            parts = (ord(part) if len(part) == 1 and not part.isprintable() else part
                     for part in re.split(r"([\x00-\x1f\x7f])", value) if part)
            return "(:string " + " ".join(map(lisp, parts)) + ")"
        return '"' + value.replace("\\", "\\\\").replace('"', '\\"') + '"'
    if value[0] == "error":
        return "(:error " + lisp(value[1]) + ")"
    return "(" + " ".join(map(lisp, value)) + ")"


def source_file(module, relative_path):
    data = (module / relative_path).read_bytes()
    if sha256(data).hexdigest() != SOURCE_HASHES[relative_path]:
        raise ValueError(f"{relative_path} differs from upstream commit {SOURCE_COMMIT}")
    return data.decode("utf-8")


def collect(module, backreferences=None):
    sql = source_file(module, "sql/test_regex.sql")
    expected = source_file(module, "expected/test_regex.out")
    sql_calls = calls(sql)
    expected_calls = calls(expected)
    counts = Counter()
    cases = []
    for index, (query, echoed) in enumerate(zip(sql_calls, expected_calls, strict=True)):
        assert query.groups() == echoed.groups(), query.group()
        line = sql.count("\n", 0, query.start()) + 1
        pattern, text, flags = map(decode_sql, query.groups())
        end = expected_calls[index + 1].start() if index + 1 < len(expected_calls) else len(expected)
        rows = output_rows(expected[echoed.end():end])
        if set(flags) & set("ct!"):
            counts["partial matching"] += 1
            continue
        if set(flags) & set("^$s"):
            counts["execution flags"] += 1
            continue
        if "+" in flags:
            counts["fake collation"] += 1
            continue
        if rows == ("error", "invalid argument to regex function"):
            counts["invalid harness flags"] += 1
            continue
        if isinstance(rows, tuple):
            result = rows
        elif len(rows) == 1:
            result = None
        elif "o" in flags:
            result = True
        elif "0" in flags:
            pairs = [tuple(map(int, value.split())) for value in rows[1]]
            result = [None if begin < 0 else (begin, end + 1) for begin, end in pairs]
        elif 625 <= line <= 628:
            # psql alignment hides the two spaces before the newline.
            assert rows[1] == ["\n  "]
            result = ["  \n  "]
        else:
            result = [matched_text(value, text) for value in rows[1]]
        cases.append((line, normalize_pattern(pattern, flags), text, "i" in flags, result))
        counts["cases"] += 1
        if isinstance(rows, list) and any(
            field in {"REG_UBACKREF", "unexpected REG_UBACKREF!"} for field in rows[0]
        ):
            counts["backreferences"] += 1
            if backreferences is not None:
                backreferences.append(line)
        if len(rows) > 2:
            counts["first-match only"] += 1
    return cases, counts


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("module", type=Path, help="path to src/test/modules/test_regex")
    args = parser.parse_args()
    backreferences = []
    cases, counts = collect(args.module, backreferences)
    print(";;; Generated by tools/import-postgres-tests.py.")
    print(";;; PostgreSQL src/test/modules/test_regex, last changed in " + SOURCE_COMMIT + ".")
    print(";;; Adapted from Tcl reg.test and the PostgreSQL expected output.")
    print(";;; Copyright (c) 1998, 1999 Henry Spencer. See LICENSE.")
    print("\n(in-package #:pg-are-tests)")
    print("\n(defparameter *postgres-backreference-cases*")
    print("  '(" + " ".join(map(str, backreferences)) + "))")
    print("\n(defparameter *postgres-cases*\n  '(")
    for case in cases:
        print("    " + lisp(case))
    print("    ))")
    print(dict(counts), file=sys.stderr)


if __name__ == "__main__":
    main()
