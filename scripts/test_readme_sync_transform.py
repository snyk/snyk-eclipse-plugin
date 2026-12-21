#!/usr/bin/env python3
"""Unit tests for scripts/readme_sync_transform.py."""

from __future__ import annotations

import unittest

from readme_sync_transform import transform


MIN_BODY = (
    "# Eclipse plugin\n\n"
    + ("Useful plugin documentation content. " * 8)
    + "\n"
)


class ReadmeSyncTransformTest(unittest.TestCase):
    def test_strips_mintlify_frontmatter_and_documentation_index(self) -> None:
        raw = (
            "---\n"
            'title: "Eclipse plugin"\n'
            "---\n"
            "> ## Documentation Index\n"
            ">\n"
            "> See [llms.txt](https://docs.snyk.io/llms.txt).\n"
            "\n"
            f"{MIN_BODY}"
        )
        out = transform(raw)
        self.assertTrue(out.startswith("# Eclipse plugin\n"))
        self.assertNotIn("Documentation Index", out)
        self.assertNotIn("---\n", out[:20])

    def test_strips_md_extension_from_docs_snyk_io_links(self) -> None:
        raw = (
            f"{MIN_BODY}\n"
            "[a](https://docs.snyk.io/foo/bar.md) "
            "[b](https://docs.snyk.io/foo/bar.md#anchor) "
            "[c](https://docs.snyk.io/foo/bar.md?x=1#anchor) "
            "[d](https://example.com/x.md) "
            "[e](https://docs.snyk.io/foo/bar)\n"
        )
        out = transform(raw)
        self.assertIn("[a](https://docs.snyk.io/foo/bar)", out)
        self.assertIn("[b](https://docs.snyk.io/foo/bar#anchor)", out)
        self.assertIn("[c](https://docs.snyk.io/foo/bar?x=1#anchor)", out)
        self.assertIn("[d](https://example.com/x.md)", out)
        self.assertIn("[e](https://docs.snyk.io/foo/bar)", out)

    def test_strips_empty_frontmatter(self) -> None:
        out = transform(f"---\n---\n{MIN_BODY}")
        self.assertTrue(out.startswith("# Eclipse plugin\n"))

    def test_normalizes_crlf_and_strips_agent_instructions(self) -> None:
        raw = (
            "> For agents, see llms.txt\r\n"
            "\r\n"
            f"{MIN_BODY.replace(chr(10), chr(13) + chr(10))}"
            "\r\n---\r\n\r\n# Agent Instructions\r\nDo not keep.\r\n"
        )
        out = transform(raw)
        self.assertIn("# Eclipse plugin", out)
        self.assertNotIn("Agent Instructions", out)
        self.assertNotIn("\r", out)

    def test_strips_liquid_hints(self) -> None:
        raw = (
            f"{MIN_BODY}"
            '{% hint style="info" %}\n'
            "Keep this sentence.\n"
            "{% endhint %}\n"
        )
        out = transform(raw)
        self.assertIn("Keep this sentence.", out)
        self.assertNotIn("{%", out)

    def test_rejects_unclosed_frontmatter(self) -> None:
        with self.assertRaisesRegex(ValueError, "closing --- fence"):
            transform(f"---\ntitle: x\n{MIN_BODY}")

    def test_rejects_soft_404(self) -> None:
        with self.assertRaisesRegex(ValueError, "soft-404"):
            transform("# Page Not Found\n\n" + ("missing page. " * 20) + "\n")

    def test_rejects_html(self) -> None:
        with self.assertRaisesRegex(ValueError, "HTML"):
            transform("<!DOCTYPE html><html><body>" + ("x" * 200) + "</body></html>\n")

    def test_allows_fenced_html_examples(self) -> None:
        raw = (
            f"{MIN_BODY}"
            "Example:\n\n"
            "```html\n"
            "<!DOCTYPE html><html></html>\n"
            "```\n"
        )
        out = transform(raw)
        self.assertIn("<!DOCTYPE html>", out)

    def test_rejects_soft_404_case_insensitive(self) -> None:
        with self.assertRaisesRegex(ValueError, "soft-404"):
            transform("# page not found\n\n" + ("missing page. " * 20) + "\n")

    def test_strips_bom_before_frontmatter(self) -> None:
        out = transform(f"\ufeff---\ntitle: x\n---\n{MIN_BODY}")
        self.assertTrue(out.startswith("# Eclipse plugin\n"))

    def test_rejects_short_or_headingless_body(self) -> None:
        with self.assertRaisesRegex(ValueError, "top-level heading"):
            transform("just prose without a heading " * 20 + "\n")
        with self.assertRaisesRegex(ValueError, "unexpectedly short"):
            transform("# Eclipse plugin\n\nshort\n")


if __name__ == "__main__":
    unittest.main()
