#!/usr/bin/env python3
"""Build ddar.datavis.ca as a static site.

    python3 build.py [outdir]        # default: dist

Needs only Python 3.8+: no PHP, Composer or downloads. index.php is the page template: the few
PHP calls in it are filled in here, so the header and menu are still edited in one place.

Output, with the same addresses as the old PHP site:
    /                      index.html                       (the same page as /pages/home)
    /pages/using           pages/using.html
    /pages/chapters/ch07/  pages/chapters/ch07/index.html   (next to the chapter's figures)
    404.html               pages/error.html
The host should serve /pages/using from using.html, and redirect /pages/chapters/ch07 to
/pages/chapters/ch07/. Cloudflare's default html_handling and GitHub Pages both do.

Relative links in the pages are made absolute (/pages/...), so they don't depend on a final
slash. The build fails if a local link or image is missing, or if index.php has PHP that
isn't handled here.
"""
import re
import shutil
import sys
from pathlib import Path
from urllib.parse import unquote, urljoin, urlsplit

ROOT = Path(__file__).resolve().parent
STATIC = ["images", "pages", "scripts", "styles"]
SKIP = shutil.ignore_patterns("*.html", "*.md", "*.bak", "*.sed", "*~", ".*")
LINK = re.compile(r'\b(src|href)="([^"]*)"')
CSS_URL = re.compile(r"url\(\s*['\"]?([^'\")]+)")


def read(path):
    return path.read_text(encoding="utf-8")


def is_local(url):
    parts = urlsplit(url)
    return not parts.scheme and not parts.netloc and bool(parts.path)


def make_template():
    """index.php with everything filled in except the page content."""
    html = read(ROOT / "index.php")
    chapters = sorted((ROOT / "pages/chapters").glob("ch[0-9][0-9].html"))
    menu = "\n".join(
        f'<li><a class="page chapter" href="/pages/chapters/{c.stem}">Chapter {c.stem[2:]}</a></li>'
        for c in chapters)
    html = re.sub(r"\A<\?php.*?\?>\s*", "", html, flags=re.S)
    html = re.sub(r"<\?php echo urlfor\('([^']*)'\); \?>", r"\1", html)
    html = html.replace("<?php echo $router->getBasepath(); ?>", "")
    html = re.sub(r"<\?php\s+\$path = 'pages/chapters';\s+echo renderChapterNavigation\(\$path\);\s+\?>",
                  lambda m: menu, html)
    content = "<?php echo $router->match(); ?>"
    if html.count(content) != 1 or html.count("<?") != 1 or menu not in html:
        sys.exit("build.py: index.php has changed in a way this script doesn't handle")
    return html.split(content)


def absolute_links(html, base):
    def fix(m):
        url = m.group(2)
        return f'{m.group(1)}="{urljoin(base, url)}"' if is_local(url) else m.group(0)
    return LINK.sub(fix, html)


def build(out):
    before, after = make_template()
    if out.exists():
        # Only ever delete an earlier build
        if not (out / "404.html").is_file():
            sys.exit(f"build.py: {out} exists and isn't an earlier build; not touching it")
        shutil.rmtree(out)
    out.mkdir(parents=True)
    for d in STATIC:
        shutil.copytree(ROOT / d, out / d, ignore=SKIP)
    shutil.copy2(ROOT / "favicon.ico", out)

    def write(source, target, base):
        page = before + absolute_links(read(source), base) + after
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(page, encoding="utf-8", newline="\n")

    n = 0
    for source in sorted((ROOT / "pages").rglob("*.html")):
        rel = source.relative_to(ROOT)
        url = "/" + rel.with_suffix("").as_posix()
        if rel.name == "error.html":
            write(source, out / "404.html", "/")
        elif source.with_suffix("").is_dir():    # a chapter, with a folder of figures
            write(source, out / rel.with_suffix("") / "index.html", url + "/")
        else:
            write(source, out / rel, url)
        n += 1
    write(ROOT / "pages/home.html", out / "index.html", "/pages/home")
    return n + 1


def check(out):
    """Every local link in the pages, and every image in our own CSS, must exist."""
    # Compare names exactly: Linux hosts are case-sensitive, Windows isn't
    files = {"/" + p.relative_to(out).as_posix() for p in out.rglob("*") if p.is_file()}
    missing, n = set(), 0

    def look(source, url):
        nonlocal n
        n += 1
        path = unquote(urlsplit(url).path)
        stem = path.rstrip("/")
        if not {path, stem + ".html", stem + "/index.html"} & files:
            missing.add((source, path))

    for page in out.rglob("*.html"):
        for _, url in LINK.findall(read(page)):
            if is_local(url):
                look(page.relative_to(out).as_posix(), url)
    for css in (out / "styles").rglob("*.css"):
        if css.parent.name == "bootstrap":       # its icon fonts aren't used here
            continue
        rel = css.relative_to(out).as_posix()
        for url in CSS_URL.findall(read(css)):
            if is_local(url):
                look(rel, urljoin("/" + rel, url))
    return n, sorted(missing)


def main():
    out = Path(sys.argv[1] if len(sys.argv) > 1 else ROOT / "dist").resolve()
    pages = build(out)
    links, missing = check(out)
    print(f"{pages} pages in {out}; {links} local links checked, {len(missing)} missing")
    for source, path in missing:
        print(f"  {source}: {path}")
    sys.exit(1 if missing else 0)


if __name__ == "__main__":
    main()
