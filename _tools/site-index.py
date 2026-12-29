#!/usr/bin/env python3
"""Generate /all: an index of every site served under a.skh.am/<name>/.

Site roots are derived rather than registered:

* Pages — every static/<slug>/index.html in this repository, except /all and
  the pages made for one person, which atlas.json lists under "personal".
  Title, description and favicon come from that file; no network is needed.
* Repos — every harryaskham/* repository whose GitHub Pages site is served at
  exactly https://a.skh.am/<repo>/ (the user site at / is excluded by the rule).
  Discovery needs the GitHub API, so the last result is kept in
  _tools/site-index.json and only replaced by an explicit --refresh.

Inside the roots, refresh also reads the public Android, Apple, Tools and
Playground catalogues. atlas.json adds individual routes, journeys and films.

    python3 _tools/site-index.py            # render static/all/index.html (offline)
    python3 _tools/site-index.py --refresh  # rediscover repos + live metadata, then render
    python3 _tools/site-index.py --check    # CI: fail if the rendered page is stale

The rendered page depends only on what is indexed (no dates), so an unchanged
refresh is byte-identical: the daily check compares it with gh-pages and
deploys only on a real difference.

--refresh uses `gh api`. With the owner's token it sees private repos and exact
Pages URLs; with any other token (e.g. Actions' GITHUB_TOKEN) it discovers
public repos only and keeps snapshot entries it cannot see. Network failures
never fail a deploy: the snapshot is kept and a warning is printed.
"""
import argparse
import concurrent.futures as cf
import datetime as dt
from html import escape, unescape
from html.parser import HTMLParser
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import time
from string import Template
from textwrap import shorten
import urllib.error
import urllib.request
from urllib.parse import urljoin

REPO = Path(__file__).resolve().parents[1]
STATIC = REPO / "static"
OUT = STATIC / "all" / "index.html"
SNAPSHOT = Path(__file__).with_suffix(".json")
OWNER = "harryaskham"
UNLISTED = "unlisted"
HOST = "https://a.skh.am"
SELF = "all"
SOURCE = f"https://github.com/{OWNER}/{OWNER}.github.io/tree/main/static"
# A site may file itself under a named section with <meta name="a.skh.am:group" content="libraries">.
# Declared sections follow Repos; keep the smaller local Pages collection at the end.
GROUP_META = "a.skh.am:group"
GROUPS = {"libraries": "Libraries"}
# A site names its own films with <meta name="a.skh.am:films" content="films.json">: a list, newest
# first, of {"title", "length", "film", "still"} with addresses relative to that file. /all shows
# the first two in place of any that atlas.json lists for the site.
FILMS_META = "a.skh.am:films"
FILMS_EACH = 2


# ── metadata ────────────────────────────────────────────────────────────────

class Meta(HTMLParser):
    """Collect <title>, description and the best favicon from a page head."""

    def __init__(self):
        super().__init__(convert_charrefs=True)
        self.title, self.description, self.icons, self.group = "", "", [], ""
        self.films, self.picture = "", ""
        self._in_title = self._seen_title = self._in_svg = False

    def handle_starttag(self, tag, attrs):
        a = {k.lower(): (v or "") for k, v in attrs}
        if tag == "svg":
            self._in_svg = True
        elif tag == "title" and not self._in_svg and not self._seen_title:
            self._in_title = True  # the document title only, never inline-SVG <title>s
        elif tag == "meta" and a.get("name", a.get("property", "")).lower() in ("description", "og:description"):
            self.description = self.description or a.get("content", "")
        elif tag == "meta" and a.get("name", "").lower() == GROUP_META:
            self.group = self.group or re.sub(r"[^a-z0-9-]", "", a.get("content", "").lower())
        elif tag == "meta" and a.get("name", "").lower() == FILMS_META:
            self.films = self.films or a.get("content", "")
        elif tag == "meta" and a.get("property", a.get("name", "")).lower() == "og:image":
            self.picture = self.picture or a.get("content", "")
        elif tag == "link" and a.get("href"):
            rel = a.get("rel", "").lower().split()
            if "icon" in rel:
                self.icons.insert(0, a["href"])
            elif "apple-touch-icon" in rel:
                self.icons.append(a["href"])

    def handle_endtag(self, tag):
        if tag == "svg":
            self._in_svg = False
        elif tag == "title" and self._in_title:
            self._in_title, self._seen_title = False, True

    def handle_data(self, data):
        if self._in_title:
            self.title += data


def tidy(text):
    text = re.sub(r"\uFFFD+", "—", unescape(text or ""))  # upstream mojibake, e.g. a mangled em dash
    return re.sub(r"\s+", " ", text).strip()


def parse(html, base):
    m = Meta()
    m.feed(html)
    icon = next((urljoin(base, i) for i in m.icons if not i.startswith("data:")), "")
    return {"title": tidy(m.title), "description": tidy(m.description), "icon": icon, "group": m.group,
            "films": urljoin(base, m.films) if m.films else "", "picture": m.picture}


def local_pages():
    pages = []
    for site in sorted(p for p in STATIC.iterdir() if p.is_dir() and p.name not in {SELF, *ATLAS['personal']}):
        index = site / "index.html"
        if not index.is_file():
            continue
        meta = parse(index.read_text(errors="replace"), f"{HOST}/{site.name}/")
        meta.pop("films"), meta.pop("picture")
        pages.append({"name": site.name, **meta, "live": True, "source": f"{SOURCE}/{site.name}"})
    return pages


# ── discovery (--refresh) ───────────────────────────────────────────────────

def gh(*args):
    out = subprocess.run(["gh", "api", *args], capture_output=True, text=True, timeout=60)
    if out.returncode:
        raise RuntimeError(out.stderr.strip() or f"gh api {' '.join(args)} failed")
    return out.stdout


def fetch(url, tries=3, limit=512_000):
    """GET a page; return (live, html). Live means 200 at this exact path, no off-path redirect.

    4xx is a definite answer. Network errors and 5xx are retried so a momentary
    blip cannot flip a site offline (and so trigger a pointless deploy)."""
    req = urllib.request.Request(url, headers={"User-Agent": "a.skh.am site-index"})
    for attempt in range(tries):
        try:
            with urllib.request.urlopen(req, timeout=20) as r:
                final = r.geturl().split("?")[0].split("#")[0]
                body = r.read(limit).decode(r.headers.get_content_charset() or "utf-8", errors="replace")
                return final.rstrip("/") == url.rstrip("/"), body
        except urllib.error.HTTPError as e:
            if e.code < 500:
                return False, ""
        except (urllib.error.URLError, TimeoutError, ConnectionError, OSError):
            pass
        time.sleep(2 * (attempt + 1))
    return False, ""


def named_films(url, previous):
    """Read a site's films.json. A broken or missing file keeps the last good list."""
    if not url:
        return []
    live, text = fetch(url)
    try:
        films = [{"title": tidy(f["title"]), "length": tidy(f["length"]),
                  "film": urljoin(url, f["film"]), "still": urljoin(url, f["still"])} for f in json.loads(text)[:FILMS_EACH]]
        assert live and films and all(f["title"] and re.fullmatch(r"\d+(:\d\d){1,2}", f["length"])
                                      and f["film"].startswith(HOST + "/") and f["still"].startswith(HOST + "/") for f in films)
        return films
    except (ValueError, KeyError, TypeError, AssertionError):
        print(f"site-index: cannot use {url}; keeping the films already known", file=sys.stderr)
        return previous


HUBS = {'android-utils', 'apple-utils', 'tools'}
ATLAS = json.loads(SNAPSHOT.with_name('atlas.json').read_text())


class HubLinks(HTMLParser):
    """The three app catalogues expose their public routes on sidebar anchors."""
    def __init__(self):
        super().__init__()
        self.links, self.anchor = {}, None

    def handle_starttag(self, tag, attrs):
        if tag != 'a':
            return
        a = dict(attrs)
        key = a.get('data-route') or ''
        if re.fullmatch('[a-z0-9-]+', key) and a.get('href') == f'about/{key}/':
            self.anchor = (key, a.get('title') or '', [])

    def handle_data(self, value):
        if self.anchor:
            self.anchor[2].append(value)

    def handle_endtag(self, tag):
        if tag == 'a' and self.anchor:
            key, summary, parts = self.anchor
            self.links[key] = [tidy(''.join(parts)) or key, tidy(summary)]
            self.anchor = None


def inside(name, html, previous):
    if name not in HUBS | {'playground'}:
        return {}
    if name == 'playground':
        # Read the same catalogue as the public launcher. Never evaluate its JS.
        marker = re.search(r'window\.PLAYGROUND_APPS\s*=\s*', html)
        try:
            apps = json.JSONDecoder().raw_decode(html[marker.end():])[0] if marker else {}
        except json.JSONDecodeError:
            apps = {}  # truncated response; keep this hub's snapshot, still refresh other sites
        if not isinstance(apps, dict):
            apps = {}
        entries = {
            k: [v['title'], v['group'], shorten(tidy(v.get('summary')), width=92, placeholder='…'),
                ' '.join(label for flag, label in [('cam', 'camera'), ('midi', 'midi'), ('midiOut', 'midi out')] if v.get(flag))]
            for k, v in apps.items() if re.fullmatch('[a-z0-9-]+', k) and isinstance(v, dict)
            and v.get('path') == k + '/' and v.get('title') and v.get('group')
        }
    else:
        parser = HubLinks()
        parser.feed(html)
        entries = parser.links
    if not entries:
        print(f'site-index: no child routes for {name}; keeping previous catalogue', file=sys.stderr)
        entries = previous.get('inside', {})
    return {'inside': dict(sorted(entries.items()))}


def discover(snapshot):
    """Return [{name, description, exact}] for repos whose Pages site is a.skh.am/<name>/."""
    try:
        me = gh("user", "--jq", ".login").strip()
    except RuntimeError:
        me = ""
    owner = me.lower() == OWNER.lower()
    listing = f"user/repos?per_page=100&affiliation=owner&visibility=all" if owner else f"users/{OWNER}/repos?per_page=100&type=owner"
    repos = [json.loads(line) for line in gh("--paginate", listing, "--jq", ".[] | select(.has_pages) | {name, description, private, topics}").splitlines() if line]
    # A site whose repo has the GitHub topic "unlisted" stays out of /all, the snapshot and the log.
    repos = [r for r in repos if not r["name"].lower().endswith(".github.io") and UNLISTED not in (r.pop("topics", None) or [])]

    def exact(r):
        try:
            url = gh(f"repos/{OWNER}/{r['name']}/pages", "--jq", ".html_url").strip()
        except RuntimeError:
            return None  # Pages metadata not visible to this token; decide by HTTP below
        return re.sub(r"^http:", "https:", url).rstrip("/").lower() == f"{HOST}/{r['name']}".lower()

    with cf.ThreadPoolExecutor(8) as pool:
        for r, ok in zip(repos, pool.map(exact, repos)):
            r["exact"] = ok
    found = [r for r in repos if r["exact"] is not False]
    if not owner:  # cannot see private repos: keep what the snapshot already knew
        seen = {r["name"] for r in found}
        found += [{"name": r["name"], "description": "", "exact": None} for r in snapshot.get("repos", []) if r["name"] not in seen]
    return found, owner


def report_pictures(missing, total):
    """Say which sites' links arrive without a picture. A note in the run, never a failure."""
    line = (f"Links without a picture (og:image with a full https address): {len(missing)} of {total} sites. "
            + ", ".join(missing)) if missing else f"All {total} sites' links bring a picture."
    print("site-index: " + line)
    if summary := os.environ.get("GITHUB_STEP_SUMMARY"):
        with open(summary, "a") as out:
            out.write(line + "\n")


def refresh(snapshot):
    found, owner = discover(snapshot)
    old = {r["name"]: r for r in snapshot.get("repos", [])}
    pictureless = []

    def describe(r):
        url = f"{HOST}/{r['name']}/"
        live, html = fetch(url, limit=5_000_000 if r["name"] == "playground" else 512_000)
        if not live and r["exact"] is None and r["name"] not in old:
            return None  # unverified public repo that isn't serving here (e.g. its own domain)
        meta = parse(html, url) if live else {"title": "", "description": "", "icon": "", "group": "", "films": "", "picture": ""}
        if meta["icon"] and not fetch(meta["icon"])[0]:
            meta["icon"] = ""
        prev = old.get(r["name"], {})
        if live and not meta["picture"].startswith("https://") and r["name"] not in ATLAS["no_picture"]:
            pictureless.append(r["name"])
        films = named_films(meta["films"], prev.get("films", [])) if live else prev.get("films", [])
        return {
            "name": r["name"],
            "title": meta["title"] or prev.get("title") or r["name"],
            "description": meta["description"] or tidy(r.get("description")) or prev.get("description", ""),
            "icon": meta["icon"] or (prev.get("icon", "") if not live else ""),
            "live": live,
            "source": f"https://github.com/{OWNER}/{r['name']}" if r.get('private', True) is False else "",
            **inside(r["name"], html if live else "", prev),
            **({"films": films} if films else {}),
            **({"group": g} if (g := meta["group"] or (prev.get("group", "") if not live else "")) else {}),
        }

    with cf.ThreadPoolExecutor(8) as pool:
        repos = sorted((r for r in pool.map(describe, found) if r), key=lambda r: r["name"].lower())
    report_pictures(sorted(pictureless), len(repos))
    same = repos == snapshot.get("repos")
    return {
        "refreshed": snapshot.get("refreshed") if same else dt.date.today().isoformat(),
        "complete": owner,
        "repos": repos,
    }


# ── rendering ───────────────────────────────────────────────────────────────

ICONS = """<svg xmlns="http://www.w3.org/2000/svg" hidden>
  <symbol id="i-out" viewBox="0 0 24 24"><path d="M14 5h5v5M19 5l-8 8M17 14v4a1 1 0 0 1-1 1H6a1 1 0 0 1-1-1V8a1 1 0 0 1 1-1h4"/></symbol>
  <symbol id="i-find" viewBox="0 0 24 24"><circle cx="10.5" cy="10.5" r="5.5"/><path d="M15 15l4.5 4.5"/></symbol>
  <symbol id="i-reload" viewBox="0 0 24 24"><path d="M19 12a7 7 0 1 1-2.05-4.95M19 5v4h-4"/></symbol>
  <symbol id="i-code" viewBox="0 0 24 24"><path d="M9 7l-5 5 5 5M15 7l5 5-5 5"/></symbol>
  <symbol id="i-back" viewBox="0 0 24 24"><path d="M15 5l-7 7 7 7"/></symbol>
  <symbol id="i-rail" viewBox="0 0 24 24"><rect x="4" y="5" width="16" height="14" rx="1.5"/><path d="M10 5v14"/></symbol>
</svg>"""


def item(site):
    name, label = site['name'], site.get('label', '/' + site['name'])
    url = site.get('url', f'{HOST}/{name}/')
    description = site['description'] or site['title']
    title = site['title'] if 'label' in site else re.split(r' [·—] ', site['title'], maxsplit=1)[-1] or description
    if title.lower() in (name.lower(), HOST.removeprefix('https://')):
        title = re.sub(r'^[^:]{1,18}: ', '', description)
    icon = (f'<img src="{escape(site["icon"])}" alt="" width="18" height="18" loading="lazy" decoding="async">'
            if site.get('icon') else '')
    note = '' if site['live'] else '<span class="off">offline</span>'
    terms = ' '.join([name, label, site['title'], description, ATLAS['keywords'].get(name, '')])
    return (
        f'      <li data-name="{escape(name)}" data-source="{escape(site["source"])}" data-find="{escape(terms.lower())}">'
        f'<a class="go" href="{escape(url)}" title="{escape(description)}">'
        f'<span class="ico" data-letter="{escape(label.lstrip("/")[:1].upper())}">{icon}</span>'
        f'<span class="path">{escape(label)}</span>{note}<span class="title">{escape(title)}</span></a>'
        f'<a class="out" href="{escape(url)}" target="_blank" rel="noopener" aria-label="Open {escape(label)} in a new tab" title="New tab">'
        '<svg aria-hidden="true"><use href="#i-out"/></svg></a></li>'
    )


def group(key, label, sites):
    rows = '\n'.join(item(s) for s in sites)
    return (f'    <section class="group" aria-labelledby="g-{key}"><h2 id="g-{key}">{escape(label)}<span>{len(sites)}</span></h2>\n'
            f'      <ul>\n{rows}\n      </ul>\n    </section>')


def render(snapshot):
    # atlas.json can correct what a site says about itself, e.g. a front page that only redirects.
    sites = [{**s, **ATLAS['sites'].get(s['name'], {})} for s in local_pages() + snapshot.get('repos', [])]
    roots = {s['name']: s for s in sites}
    groups = {'repos': [], **{k: [] for k in GROUPS}, 'pages': []}
    for s in sites:
        category = s.get('group') or ('pages' if s['source'].startswith(SOURCE) else 'repos')
        groups.setdefault(category, []).append(s)
    headings = {'repos': 'Repositories', **GROUPS, 'pages': 'Pages'}
    sections = [group(g, headings.get(g, g.replace('-', ' ').capitalize()), rows)
                for g, rows in groups.items() if rows]

    destinations = dict(ATLAS['destinations'])
    for hub in HUBS:
        for key, (label, summary) in roots.get(hub, {}).get('inside', {}).items():
            destinations[f'{hub}/{key}'] = [f'about/{key}/', label, summary]
    projects = {}
    urls = {k: f'{HOST}/{k}/' for k in roots}
    for route, (suffix, label, summary) in sorted(destinations.items()):
        parent = route.split('/')[0]
        if parent not in roots:
            continue
        urls[route] = f'{HOST}/{parent}/{suffix}'
        projects.setdefault(parent, []).append({
            'name': route, 'label': label, 'title': f'{parent}  /  {summary}',
            'description': summary, 'url': urls[route], 'live': roots[parent]['live'],
            'source': roots[parent]['source']})
    inside = [group('inside-' + p, p, rows) for p, rows in projects.items()]
    lab = roots.get('playground', {}).get('inside', {})
    urls.update({f'playground/{k}': f'{HOST}/playground/{k}/' for k in lab})

    chapters, journeys = [], []
    for j in ATLAS['journeys']:
        # Retired sites must not break future daily discovery. Skip just the missing stop.
        stops = [s for s in j['stops'] if s[0] in urls]
        if not stops:
            continue
        n, key = len(chapters) + 1, j['id']
        chapters.append(f'<a href="#journey/{key}" data-chapter="{key}"><span>{n:02d}</span> {escape(j["name"])}</a>')
        steps = ''.join(
            f'<li><a href="{escape(urls[route])}" data-stop="{escape(route)}"><b>{escape(label)}</b>'
            f'<span>{escape(note)}</span></a></li>' for route, label, note in stops)
        journeys.append(f'''<article class="journey" id="journey/{key}" data-route="{key}">
        <div class="cover" style="--print:url('plates/{j['plate']}.webp')">
          <div class="copy">
            <span class="eyebrow">Journey {n:02d} <i></i> {len(stops)} stops</span>
            <h2>{escape(j['title'])}</h2>
            <p>{escape(j['intro'])}</p>
            <a class="start" href="{escape(urls[stops[0][0]])}">Start journey <svg aria-hidden="true"><use href="#i-next"/></svg></a>
          </div>
        </div>
        <ol class="stops">{steps}</ol>
      </article>''')
    # A site's own list takes the place of the entries kept here for it.
    shelf, named = [], {s['name']: s for s in sites if s.get('films')}
    def own(site):
        subject = next((film[2] for film in ATLAS['films'] if film[4] == site['name']),
                       re.split(r' [·—] ', site['title'], maxsplit=1)[0])
        return [(f['still'], f['title'], subject, f['length'], site['name'], f['film']) for f in site['films']]
    for still, title, subject, length, route, media in ATLAS['films']:
        site = route.split('/')[0]
        if site in named:
            shelf += own(named.pop(site))
        elif route in urls and not (site in roots and roots[site].get('films')):
            shelf.append((f'stills/{still}.webp', title, subject, length, route, f'{HOST}/{media}'))
    for site in named.values():
        shelf += own(site)
    films = []
    for still, title, subject, length, route, media in shelf:
        films.append(f'''<a class="film" href="{escape(media)}" data-project="{escape(route)}">
        <span class="frame"><img src="{escape(still)}" alt="" width="520" height="292" loading="lazy">
          <svg aria-hidden="true"><use href="#i-play"/></svg><span class="duration">{length}</span></span>
        <small>{escape(subject)}</small><b>{escape(title)}</b></a>''')

    template = Template(SNAPSHOT.with_name('atlas.html').read_text())
    return template.substitute(
        icons=ICONS, sites='\n'.join(sections), projects='\n'.join(inside),
        lab=json.dumps(lab, ensure_ascii=False, separators=(',', ':')).replace('<', r'\u003c'),
        site_count=len(sites), project_count=sum(map(len, projects.values())), app_count=len(lab),
        chapters='\n'.join(chapters), journeys='\n'.join(journeys), films='\n'.join(films), film_count=len(films))


# ── entry point ─────────────────────────────────────────────────────────────

def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    mode = ap.add_mutually_exclusive_group()
    mode.add_argument("--refresh", action="store_true", help="rediscover repo sites and live metadata (network)")
    mode.add_argument("--check", action="store_true", help="fail if static/all/index.html is stale")
    ap.add_argument("--strict", action="store_true", help="with --refresh: fail unless discovery was complete")
    args = ap.parse_args()
    snapshot = json.loads(SNAPSHOT.read_text()) if SNAPSHOT.is_file() else {"repos": []}

    if args.check:
        if not OUT.is_file() or OUT.read_text() != render(snapshot):
            sys.exit("static/all/index.html is stale: run python3 _tools/site-index.py")
        print("site-index: /all is current")
        return

    if args.refresh:
        try:
            fresh = refresh(snapshot)
        except Exception as exc:  # never block a deploy on discovery
            if args.strict:
                sys.exit(f"site-index: refresh failed: {exc}")
            print(f"site-index: refresh failed, keeping snapshot: {exc}", file=sys.stderr)
        else:
            if not fresh.pop("complete"):
                if args.strict:
                    sys.exit("site-index: token cannot see private repos (is SITE_INDEX_TOKEN valid?)")
                print("site-index: token cannot see private repos; kept snapshot entries it could not verify", file=sys.stderr)
            snapshot = fresh
            SNAPSHOT.write_text(json.dumps(snapshot, indent=2, ensure_ascii=False) + "\n")

    OUT.parent.mkdir(exist_ok=True)
    OUT.write_text(render(snapshot))
    live = sum(r["live"] for r in snapshot["repos"])
    print(f"site-index: {len(local_pages())} pages + {len(snapshot['repos'])} repos ({live} live) → {OUT.relative_to(REPO)}")


if __name__ == "__main__":
    main()
