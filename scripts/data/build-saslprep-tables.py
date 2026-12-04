#!/usr/bin/env python3
"""Regenerate the Unicode 3.2 character classes used by RFC 4013, section 2."""

import argparse
import hashlib
from pathlib import Path
import stringprep


# RFC 3454 tables, provided by Python's standard library.
TABLES = {
    "mapped_to_nothing": ("b1",),
    "spaces": ("c12",),
    "unassigned": ("a1",),
    "prohibited": ("c12", "c21", "c22", "c3", "c4", "c5", "c6", "c7", "c8", "c9"),
    "right_to_left": ("d1",),
    "left_to_right": ("d2",),
}
EXPECTED_SHA256 = "75f534be7a888363a4eb6b2935bd99dabefaa4642ccdb3b453a78ba69249fb0a"
BEGIN = "  # Begin generated SASLprep tables.\n"
END = "  # End generated SASLprep tables.\n"


def character_class(tables):
    predicates = [getattr(stringprep, "in_table_" + table) for table in tables]
    ranges = []
    first = None
    # Surrogates cannot occur in a UTF-8 string. The last iteration closes
    # any range ending at U+10FFFF without calling chr() on the sentinel.
    for point in range(0x110001):
        if point < 0x110000 and not 0xD800 <= point <= 0xDFFF:
            char = chr(point)
            if any(predicate(char) for predicate in predicates):
                if first is None:
                    first = point
                continue
        if first is not None:
            last = point - 1
            span = rf"\x{{{first:X}}}"
            if first != last:
                span += rf"-\x{{{last:X}}}"
            ranges.append(span)
            first = None
    return "".join(ranges)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true", help="verify without writing")
    args = parser.parse_args()
    lines = "".join(
        f"  @{name} ~r/[{character_class(tables)}]/u\n" for name, tables in TABLES.items()
    )
    if hashlib.sha256(lines.encode("ascii")).hexdigest() != EXPECTED_SHA256:
        raise SystemExit("generated ranges differ from the pinned Unicode 3.2 tables")

    path = Path(__file__).resolve().parents[2] / "lib/pdf/saslprep.ex"
    before, rest = path.read_text().split(BEGIN)
    current, after = rest.split(END)
    if current != lines:
        if args.check:
            raise SystemExit("SASLprep tables are out of date")
        path.write_text(before + BEGIN + lines + END + after)


if __name__ == "__main__":
    main()
