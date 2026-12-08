#!/usr/bin/env python3
"""Check the Markdown documentation: README.md, CHANGELOG.md and docs/*.md.

  scripts/check-docs.py

The manual is many files that link to each other, so a section that moves
or changes its title breaks links that no build reads. And GitHub does not
show a large file whole. The script fails, with one line for each problem,
on:

- a link to a file that does not exist, or to a section that the file does
  not have;
- a reference link, such as [BIP39], whose target the file does not define:
  GitHub then shows the brackets;
- a file too large for GitHub. It shows the first 500 KiB of the README of a
  repository and cuts the rest. On the page of any other file, it showed a
  file of 258 kB as formatted text and one of 278 kB as its source (measured
  on 2026-12-08). The limit here leaves room below both.

The anchors are the ones GitHub makes from a heading: lower case, without
punctuation, a hyphen for each space, and -1, -2 for a title that repeats.
"""
import pathlib
import re
import sys

ROOT = pathlib.Path(__file__).resolve().parent.parent
LARGEST = 200 * 1024

FENCE = re.compile(r"^(?:\s*>)*\s*(`{3,}|~{3,})")
HEADING = re.compile(r"^#{1,6} (.*)$")
LINK = re.compile(r"\]\(([^)\s]+)\)")
DEFINITION = re.compile(r"^\[([^\]]+)\]: \S+$")
REFERENCE = re.compile(r"\]\[([^\]]+)\]")


def files():
    return [ROOT / "README.md", ROOT / "CHANGELOG.md", *sorted((ROOT / "docs").glob("*.md"))]


def prose(path):
    """The lines of a file that are not in a code block, with their numbers."""
    fence = None
    for number, line in enumerate(path.read_text(encoding="utf-8").split("\n"), 1):
        mark = FENCE.match(line)
        if mark and fence is None:
            fence = mark.group(1)[0]
        elif mark and mark.group(1)[0] == fence:
            fence = None
        elif fence is None:
            yield number, line


def anchors(path):
    """The anchors of the headings of a file, as GitHub names them."""
    seen = {}
    found = set()
    for _, line in prose(path):
        heading = HEADING.match(line)
        if heading:
            slug = re.sub(r"[^\w\- ]", "", heading.group(1).strip().lower()).replace(" ", "-")
            count = seen.get(slug, 0)
            seen[slug] = count + 1
            found.add(slug if count == 0 else f"{slug}-{count}")
    return found


def definitions(path):
    return {m.group(1) for _, line in prose(path) if (m := DEFINITION.match(line))}


def link_problem(path, destination, anchors_of):
    """What is wrong with a link of a file, or None."""
    if re.match(r"^[a-z]+:", destination):
        return None
    file_part, _, anchor = destination.partition("#")
    target = (path.parent / file_part).resolve() if file_part else path
    if not target.exists():
        return f"no file {file_part}"
    if anchor and target.suffix == ".md":
        if target not in anchors_of:
            anchors_of[target] = anchors(target)
        if anchor not in anchors_of[target]:
            return f"no section #{anchor} in {target.relative_to(ROOT)}"
    return None


def problems():
    anchors_of = {}
    known = {path: definitions(path) for path in files()}
    every_label = set().union(*known.values())
    for path in files():
        name = path.relative_to(ROOT)
        size = path.stat().st_size
        if size > LARGEST:
            yield f"{name}: {size // 1024} KiB, more than the {LARGEST // 1024} KiB that GitHub shows well"
        for number, line in prose(path):
            for destination in LINK.findall(line):
                problem = link_problem(path, destination, anchors_of)
                if problem:
                    yield f"{name}:{number}: {problem}"
            # A label alone in brackets is a link only when a file defines it
            used = set(REFERENCE.findall(line)) | {
                label for label in every_label if re.search(r"\[" + re.escape(label) + r"\](?![(:\[])", line)
            }
            for label in sorted(used - known[path]):
                yield f"{name}:{number}: no target for [{label}]"


def main():
    found = list(problems())
    for problem in found:
        print(problem)
    if found:
        sys.exit(f"{len(found)} problems in the documentation")
    print(f"{len(files())} files checked: every link has its target, and no file is too large")


if __name__ == "__main__":
    main()
