"""Check that the pkgdown preview will work when extracted or deployed."""

from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import unquote, urlsplit
import sys


class Page(HTMLParser):
    def __init__(self, path):
        super().__init__()
        self.links = []
        self.assets = []
        self.feed(path.read_text(encoding="utf-8"))

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if tag == "a" and "href" in attrs:
            self.links.append(attrs["href"])
        if tag == "link" and attrs.get("rel") == "stylesheet":
            self.assets.append(attrs["href"])
        if tag == "script" and "src" in attrs:
            self.assets.append(attrs["src"])


def local_path(parent, href):
    parts = urlsplit(href)
    path = unquote(parts.path)
    if parts.scheme or parts.netloc or not path or path.startswith("/"):
        return None
    return (parent / path).resolve()


site = Path(sys.argv[1]).resolve()
coverage = site / "coverage"
report = coverage / "index.html"
badge = coverage / "coverage.svg"

for page in (site / "index.html", site / "reference" / "index.html"):
    links = Page(page).links
    if report not in {local_path(page.parent, link) for link in links}:
        raise SystemExit(f"No working relative coverage link in {page.relative_to(site)}")

if "<svg " not in badge.read_text(encoding="utf-8"):
    raise SystemExit("Missing or invalid SVG badge")

assets = [local_path(coverage, href) for href in Page(report).assets]
if not assets or any(
    path is None or not path.is_relative_to(coverage) or not path.is_file()
    for path in assets
):
    raise SystemExit("The HTML coverage report has missing or nonlocal assets")

print("Coverage menu links, badge and report assets verified.")
