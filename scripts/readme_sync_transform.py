#!/usr/bin/env python3
"""Normalize docs.snyk.io markdown exports for the Eclipse plugin README sync."""

from __future__ import annotations

import argparse
import pathlib
import re
import sys


def transform(text: str) -> str:
    """Return README-ready markdown, or raise ValueError if the export is unusable."""
    text = text.replace("\r\n", "\n").replace("\r", "\n")
    if text.startswith("\ufeff"):
        text = text[1:]
    text = text.lstrip("\n")

    # Mintlify: drop YAML frontmatter between the first two --- fences.
    if text.startswith("---\n"):
        # Start at index 3 so an empty frontmatter (`---\n---\n`) still matches.
        end = text.find("\n---\n", 3)
        if end == -1:
            raise ValueError("opened YAML frontmatter without a closing --- fence")
        text = text[end + 5 :]

    # Mintlify: drop the leading Documentation Index blockquote.
    # GitBook (pre-cutover) serves a similar agent/llms.txt preamble blockquote.
    text = re.sub(
        r"(?s)\A(?:\s*>[^\n]*\n)+\n*",
        lambda m: (
            ""
            if re.search(
                r"(?i)Documentation Index|llms\.txt|Markdown versions of documentation",
                m.group(0),
            )
            else m.group(0)
        ),
        text,
        count=1,
    )

    # GitBook (pre-cutover): drop the trailing Agent Instructions appendix.
    text = re.split(r"\n---\n+# Agent Instructions\b", text, maxsplit=1)[0]

    # GitBook (pre-cutover): drop liquid hint wrappers; keep inner content.
    text = re.sub(r"\{%.*?%\}", "", text)

    text = re.sub(
        r"(\]\(<?https://docs\.snyk\.io/[^)\s#?>]*?)\.md(?=[)#?>\s])",
        r"\1",
        text,
    )

    text = text.strip() + "\n"

    # Only reject document-leading HTML so fenced HTML examples in docs stay valid.
    if re.match(r"(?is)\s*<!DOCTYPE\s+html|\s*<html[\s>]", text):
        raise ValueError("fetched body looks like HTML, not markdown")
    if re.search(r"(?im)^#\s+Page Not Found\s*$", text):
        raise ValueError("fetched body is a docs soft-404 page")
    if not re.search(r"(?m)^#\s+\S", text):
        raise ValueError("fetched markdown has no top-level heading")
    if len(text) < 200:
        raise ValueError("fetched markdown is unexpectedly short")

    return text


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("path", type=pathlib.Path, help="markdown file to rewrite in place")
    args = parser.parse_args(argv)

    try:
        raw = args.path.read_text(encoding="utf-8")
        args.path.write_text(transform(raw), encoding="utf-8")
    except ValueError as exc:
        print(f"README sync: {exc}", file=sys.stderr)
        return 1
    except (OSError, UnicodeError) as exc:
        print(f"README sync: failed to read or write {args.path}: {exc}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
