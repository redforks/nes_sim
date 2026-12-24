#!/usr/bin/env python3
"""Shared scaffold for the HQ3x/HQ4x weight-table generators.

`hq3x_table.py` and `hq4x_table.py` differ only in their output positions,
their per-macro op coding, and their entry encoding; everything else --
parsing the `PIXELxy` macros, parsing the `switch (pattern)` cases, and
emitting/rewriting the WGSL table -- is shared here so the two generators
cannot drift apart. Each generator supplies its `op_for_macro` mapping
plus its positions/encoding and delegates the rest to this module.
"""

import argparse
import re
import sys

# The four conditional neighbour pairs the C switch tests, as condition ids.
CONDITIONS = {
    (2, 6): 1,
    (6, 8): 2,
    (8, 4): 3,
    (4, 2): 4,
}

# An if/else group assigns one or more outputs on each branch; a bare
# assignment is unconditional.
MASTER = re.compile(
    r"if \(Diff\(w\[(\d)\], w\[(\d)\]\)\)\s*"
    r"\{\s*((?:PIXEL\d\d(?:_\w+)?\s*)+)\}\s*"
    r"else\s*\{\s*((?:PIXEL\d\d(?:_\w+)?\s*)+)\}"
    r"|PIXEL(\d\d)(?:_(\w+))?",
    re.S,
)
PIXEL = re.compile(r"PIXEL(\d\d)(?:_(\w+))?")


def collect_macros(source, op_for_macro, expected_count):
    """Parse every `PIXELxy` macro definition in `source`.

    Maps each macro through `op_for_macro(position, interp, args)` (plain
    centre assignments map to op 0) and checks the total count.
    """
    macros = {}
    for match in re.finditer(
        r"#define\s+PIXEL(\d\d)(?:_(\w+))?\s+Interp(\d+)\(([^)]*)\)", source
    ):
        position, suffix, interp = match.group(1), match.group(2), int(match.group(3))
        args = [int(arg) for arg in re.findall(r"w\[(\d)\]", match.group(4))]
        op = op_for_macro(position, interp, args)
        if (position, suffix) in macros:
            raise ValueError(f"duplicate macro PIXEL{position}_{suffix}")
        macros[(position, suffix)] = op
    plain = {}
    for match in re.finditer(r"#define\s+PIXEL(\d\d)(?:_(\w+))?\s+(.+);", source):
        body = match.group(3)
        if "Interp" in body:
            continue
        if not re.search(r"=\s*w\[5\]\s*$", body.strip()):
            raise ValueError(f"PIXEL{match.group(1)}_{match.group(2)}: not a centre assignment: {body!r}")
        plain[(match.group(1), match.group(2))] = 0
    if not macros or not plain:
        raise ValueError("PIXELxy macros not found in both forms")
    all_macros = {**plain, **macros}
    if len(all_macros) != expected_count:
        raise ValueError(f"expected {expected_count} PIXEL macros, found {len(all_macros)}: {sorted(all_macros)}")
    return all_macros


def switch_body(source):
    """The text between `switch (pattern)` and its matching closing brace."""
    start = source.index("switch (pattern)")
    brace = source.index("{", start)
    depth = 0
    for index in range(brace, len(source)):
        if source[index] == "{":
            depth += 1
        elif source[index] == "}":
            depth -= 1
            if depth == 0:
                return source[brace + 1 : index]
    raise ValueError("unterminated switch (pattern)")


def parse_cases(body, macro_ops, positions):
    """Map each pattern 0..255 to {position: (false_op, true_op, condition)}."""
    table = {}
    pending = []
    lines = body.splitlines()
    index = 0
    while index < len(lines):
        stripped = lines[index].strip()
        case = re.fullmatch(r"case (\d+):", stripped)
        if case:
            pending.append(int(case.group(1)))
            index += 1
            continue
        if pending and stripped.startswith("{"):
            block = []
            depth = 1
            index += 1
            while index < len(lines) and depth > 0:
                depth += lines[index].count("{") - lines[index].count("}")
                if depth > 0:
                    block.append(lines[index])
                index += 1
            if depth > 0:
                raise ValueError("unterminated case block")
            text = "\n".join(block)
            for pattern in pending:
                if pattern in table:
                    raise ValueError(f"duplicate case {pattern}")
                table[pattern] = parse_block(text, pattern, macro_ops, positions)
            pending = []
            continue
        index += 1
    if pending:
        raise ValueError(f"cases without a block: {pending}")
    if sorted(table) != list(range(256)):
        missing = sorted(set(range(256)) - set(table))
        raise ValueError(f"switch does not cover every pattern; missing {missing}")
    return table


def parse_block(text, pattern, macro_ops, positions):
    def op(position, suffix):
        # PIXEL tokens store suffix None for a bare PIXELxy.
        key = (position, suffix)
        if key not in macro_ops:
            raise ValueError(f"pattern {pattern}: PIXEL{position}_{suffix} has no macro")
        return macro_ops[key]

    entries = {}
    for match in MASTER.finditer(text):
        if match.group(1) is not None:
            first, second = int(match.group(1)), int(match.group(2))
            condition = CONDITIONS.get((first, second))
            if condition is None:
                raise ValueError(f"pattern {pattern}: unknown condition ({first}, {second})")
            true_ops = {pos: op(pos, suf) for pos, suf in PIXEL.findall(match.group(3))}
            false_ops = {pos: op(pos, suf) for pos, suf in PIXEL.findall(match.group(4))}
            if sorted(true_ops) != sorted(false_ops):
                raise ValueError(
                    f"pattern {pattern}: branches assign different outputs "
                    f"{sorted(true_ops)} vs {sorted(false_ops)}"
                )
            for position, true_op in true_ops.items():
                if position in entries:
                    raise ValueError(f"pattern {pattern}: output {position} assigned twice")
                entries[position] = (false_ops[position], true_op, condition)
        else:
            position, suffix = match.group(5), match.group(6)
            if (position, suffix) not in macro_ops:
                continue
            if position in entries:
                raise ValueError(f"pattern {pattern}: output {position} assigned twice")
            code = op(position, suffix)
            entries[position] = (code, code, 0)
    if sorted(entries) != sorted(positions):
        raise ValueError(f"pattern {pattern}: outputs {sorted(entries)}")
    return entries


def emit(argv, *, doc, c_arg, c_help, positions, validate_macros, encode, wgsl_table,
         expected_words, begin, end):
    """Shared generator driver: parse the reference C file, generate the
    WGSL table, and print it or rewrite it in place between the markers."""
    parser = argparse.ArgumentParser(description=doc)
    parser.add_argument(c_arg, help=c_help)
    parser.add_argument(
        "--in-place",
        metavar="FRAME_WGSL",
        help="rewrite the table between the markers in this file",
    )
    args = parser.parse_args(argv)

    with open(getattr(args, c_arg.replace("-", "_")), encoding="utf-8") as source:
        text = source.read()
    macro_ops = validate_macros(text)
    table = parse_cases(switch_body(text), macro_ops, positions)
    words = []
    for pattern in range(256):
        words.extend(encode(table[pattern]))
    assert len(words) == expected_words
    generated = wgsl_table(words)

    if args.in_place:
        with open(args.in_place, encoding="utf-8") as target:
            body = target.read()
        before, marker, rest = body.partition(begin)
        if not marker:
            sys.exit(f"{args.in_place}: missing {begin!r}")
        _, end_marker, after = rest.partition(end)
        if not end_marker:
            sys.exit(f"{args.in_place}: missing {end!r}")
        with open(args.in_place, "w", encoding="utf-8") as target:
            target.write(before + generated + after)
        return
    sys.stdout.write(generated)
