#!/usr/bin/env python3
"""Check standalone source trees and, optionally, their root-mounted build output."""
import argparse
from html.parser import HTMLParser
from pathlib import Path
import re
import subprocess
import sys
from urllib.parse import unquote, urlsplit

REPO = Path(__file__).resolve().parents[1]
ROOT = REPO / "static"
# On-device ML weights/runtimes (static/<site>/models/**, static/<site>/runtime/**)
# have their own reviewed budget so they never eat the ordinary media budget.
MODEL_DIRS = ("models", "runtime")
MEDIA_BUDGET = 25_000_000
MODEL_BUDGET = 40_000_000


def local_link(value, source, site):
    url = urlsplit(value)
    if url.scheme or url.netloc or not url.path:
        return
    assert not url.path.startswith("/"), f"Use preview-safe relative links: {source}: {value}"
    target = (source.parent / unquote(url.path)).resolve()
    assert target.is_relative_to(site), f"Link escapes subsite: {source}: {value}"
    assert target.is_file() or (target / "index.html").is_file(), f"Missing: {source}: {value}"


class Links(HTMLParser):
    def __init__(self, source, site):
        super().__init__()
        self.source, self.site = source, site

    def handle_starttag(self, tag, attrs):
        assert tag != "base", f"Use relative links, not <base>: {self.source}"
        for key, value in attrs:
            if not value:
                continue
            if key in ("href", "src", "poster"):
                local_link(value, self.source, self.site)
            elif key == "srcset":
                for candidate in value.split(","):
                    local_link(candidate.strip().split()[0], self.source, self.site)


def check_unlisted_writing(built):
    archive = built / "posts/index.html"
    index = archive.read_text()
    for page in archive.parent.rglob("*.html"):
        assert '<meta name="robots" content="noindex, nofollow">' in page.read_text(), f"Indexable: {page}"
        if page != archive:
            route = page.parent.relative_to(built).as_posix()
            assert f'/{route}/"' in index, f"Missing archive link: {page}"
    for name in ("index.html", "404.html", "all/index.html", "feed.xml"):
        assert "/posts/" not in (built / name).read_text(), f"Writing exposed by {name}"
    assert "<entry>" not in (built / "feed.xml").read_text(), "Legacy posts are disabled"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--built", type=Path, help="Jekyll destination to check byte-for-byte")
    args = parser.parse_args()
    total = models = count = 0
    for site in sorted(ROOT.iterdir()):
        assert site.is_dir() and not site.is_symlink(), f"Only subsite directories belong in static/: {site}"
        assert (site / "index.html").is_file(), f"Missing index.html: {site}"
        for file in sorted(site.rglob("*")):
            assert not file.is_symlink(), f"Symlinks are not publishable: {file}"
            assert not any(p.startswith((".", "_")) for p in file.relative_to(ROOT).parts), f"Jekyll-hidden path: {file}"
            if not file.is_file():
                continue
            data = file.read_bytes()
            assert len(data) < 10_000_000, f"Asset exceeds 10 MB: {file}"
            if file.relative_to(site).parts[0] in MODEL_DIRS:
                models += len(data)
            else:
                total += len(data)
            count += 1
            if file.suffix == ".html":
                assert not data.startswith(b"---"), f"Standalone HTML must not have Jekyll front matter: {file}"
                Links(file, site).feed(data.decode())
            elif file.suffix == ".css":
                for value in re.findall(r"url\(['\"]?([^) '\"]+)", data.decode()):
                    local_link(value, file, site)
            if args.built:
                output = args.built / file.relative_to(ROOT)
                assert output.is_file(), f"Missing root-mounted output: {output}"
                assert data == output.read_bytes(), f"Static asset was changed: {output}"
    assert total < MEDIA_BUDGET, "Static assets exceed 25 MB"
    assert models < MODEL_BUDGET, "On-device model/runtime assets exceed 40 MB"
    if args.built:
        check_unlisted_writing(args.built)
        assert not (args.built / "static").exists(), "Unexpected /static/ output"
    subprocess.run([sys.executable, str(REPO / "scripts/check-alex.py")], check=True)
    # App-specific consistency checks (e.g. Jay's build stamp and vendored model shards).
    for tool in sorted((REPO / "_tools").glob("*.py")):
        subprocess.run([sys.executable, str(tool), "--check"], check=True)
    print(f"Static sites: {count} files; {total:,} media + {models:,} model bytes; links and budgets valid" +
          ("; all files published unchanged at root" if args.built else ""))


if __name__ == "__main__":
    main()
