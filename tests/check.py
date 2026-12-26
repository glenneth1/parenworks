#!/usr/bin/env python3
"""Check a running site: pages, links, redirects, the enquiry form and the live board.

Usage: tests/check.py [http://127.0.0.1:5312]
Sends test enquiries, so use it only on a development copy (PAREN_ENQUIRY_LIMIT=50 ./serve).
"""
import html
import http.cookiejar
import re
import sys
import time
import urllib.error
import urllib.parse
import urllib.request

BASE = (sys.argv[1] if len(sys.argv) > 1 else "http://127.0.0.1:5312").rstrip("/")
failures = 0


class NoRedirect(urllib.request.HTTPRedirectHandler):
    def redirect_request(self, *args):
        return None


def check(name, ok, detail=""):
    global failures
    failures += not ok
    print("ok  " if ok else "FAIL", name, "" if ok else f"- {str(detail)[:300]}")


def fetch(path, data=None, headers=None, opener=None, method=None):
    opener = opener or urllib.request.build_opener(NoRedirect)
    body = urllib.parse.urlencode(data).encode() if isinstance(data, dict) else data
    try:
        with opener.open(urllib.request.Request(BASE + path, body, headers or {}, method=method), timeout=10) as r:
            return r.status, r.headers, r.read().decode("utf-8", "replace")
    except urllib.error.HTTPError as e:
        return e.code, e.headers, e.read().decode("utf-8", "replace")


pages = [p.split("paren.works", 1)[1] for p in re.findall(r"<loc>(.*?)</loc>", fetch("/sitemap.xml")[2])]
check("sitemap lists the pages", len(pages) >= 11, pages)
bodies, titles, descriptions = {}, set(), set()
for path in pages:
    status, headers, body = fetch(path)
    bodies[path] = body
    titles.add(re.search(r"<title>(.*?)</title>", body, re.S).group(1))
    descriptions.add(re.search(r"name=['\"]?description['\"]? content=[\"'](.*?)[\"']>", body, re.S).group(1))
    problems = [p for p, bad in (("status", status != 200), ("cookie", "Set-Cookie" in headers), ("h1", len(re.findall(r"<h1", body)) != 1),
                                 ("policy", "Content-Security-Policy" not in headers), ("long dash", "\u2014" in body or "\u2013" in body),
                                 ("alt", any("alt" not in i for i in re.findall(r"<img[^>]*>", body)))) if bad]
    check(f"page {path}", not problems, problems)
check("titles and descriptions are unique", len(titles) == len(descriptions) == len(pages))

directory = bodies.get("/projects", "")
family = bodies.get("/projects/clatter", "")
for repo in ("CLatter", "clatter-irc", "clatter-clim", "clatter.el"):
    check(f"Clatter family links to {repo}", f'href="https://github.com/parenworks/{repo}"' in family)
for slug in ("sextant", "rhizome", "hypomnema", "clatter"):
    path = "/projects/" + slug
    page = bodies.get(path, "")
    check(f"{slug} discoverable from the directory with a guide and screenshot",
          path in directory and f"/images/{slug}.webp" in page and "/blob/main/" in page)
check("CLoak links to the public site and demo",
      all("/work/cloak" in bodies.get(path, "") for path in ("/", "/projects", "/open-source"))
      and "https://bouncer.paren.works/#demo" in bodies.get("/work/cloak", ""))
for slug, fragment in (("sextant", "demo"), ("rhizome", "playground"),
                       ("hypomnema", "notebook"), ("hypomnema", "history"), ("clatter", "demo")):
    site = f"https://{slug}.paren.works/"
    guide = f"/projects/{slug}"
    check(f"{slug} links to its website and {fragment}",
          all(f'href="{site}"' in bodies.get(path, "") for path in ("/projects", guide, "/open-source"))
          and f'href="{site}#{fragment}"' in bodies.get(guide, ""))

study = bodies.get("/work/sleevenotes", "")
check("Sleevenotes is discoverable from the directory, work and both technology pages",
      all('href="/work/sleevenotes"' in bodies.get(path, "")
          for path in ("/projects", "/work", "/work/fluxion", "/work/kairos")))
check("Sleevenotes links to the journal and dated catalogue views",
      "/images/sleevenotes.webp" in study and all(f'href="https://sleevenotes.cc/{path}"' in study
                                                  for path in ("", "albums", "albums/2024", "albums/2025")))

links = {html.unescape(h) for b in bodies.values() for h in re.findall(r"(?:href|src)=[\"']?([^\"' >]+)", b)}
broken = []
for link in sorted(l for l in links if l.startswith("/")):
    path, _, fragment = link.partition("#")
    status, _, body = fetch(path)
    if status != 200 or (fragment and not re.search(rf"id=[\"']?{re.escape(fragment)}[\"' >]", body)):
        broken.append(link)
check(f"{len(links)} links and assets resolve", not broken, broken)
check("old addresses redirect", all(fetch(a)[1].get("Location", "").endswith(b) for a, b in
                                    (("/services", "/solutions"), ("/portfolio", "/work"), ("/portfolio/clabber", "/work/clabber"), ("/about/", "/about"))))
outside = ["/static/../server.lisp", "/static/%2e%2e/server.lisp", "/static//etc/hostname", "/static/%2fetc/hostname", "/static/brand/../../server.lisp", "/static/", "/static/*.css"]
check("nothing outside the static folder is served", all(fetch(p)[0] == 404 for p in outside), [(p, fetch(p)[0]) for p in outside])
check("unknown address is 404", fetch("/nope")[0] == 404)
check("HEAD works", fetch("/", method="HEAD")[0] == 200)

# The enquiry form
form = fetch("/contact")[2]
token = re.search(r"name=['\"]?token['\"]? value=['\"]?([\w.]+)", form).group(1)
good = {"token": token, "website": "", "name": 'Test "b" <i>Person</i>', "organisation": "", "email": "test@example.com", "type": "Technical consultancy",
        "message": "A test enquiry with enough detail in it.", "timescale": "", "budget": ""}
status, _, body = fetch("/contact", good)
check("an instant reply is questioned", status == 422 and "very quick" in body)
time.sleep(3.2)
status, _, body = fetch("/contact", dict(good, email="nope", message="short"))
check("mistakes are explained and the text is kept", status == 422 and "name@example.com" in body and "at least 20" in body and 'value="Test &quot;b&quot;' in body)
check("a line break cannot enter an email header", fetch("/contact", dict(good, email="a@example.com\r\nBcc: x@example.com"))[0] == 422)
check("a forged token is refused", fetch("/contact", dict(good, token="1.abc"))[0] == 422)
status, headers, _ = fetch("/contact", good)
check("a good enquiry is accepted", status == 303 and re.search(r"ref=E-\w{8}$", headers["Location"]), (status, headers.get("Location")))
check("the thank-you page shows the reference", headers["Location"][-10:] in fetch(urllib.parse.urlsplit(headers["Location"]).path + "?" + urllib.parse.urlsplit(headers["Location"]).query)[2])
status, _, body = fetch("/contact", dict(good, website="http://spam.example"))
check("the spam trap answers politely", status == 200 and "Thank you" in body)

# The live board
web = urllib.request.build_opener(urllib.request.HTTPCookieProcessor(http.cookiejar.CookieJar()))
_, headers, body = fetch("/demo", opener=web)
csrf = re.search(r'fluxion-csrf["\']? content=["\']?(\w+)', body).group(1)
act = lambda **params: fetch("/action/board/step?" + urllib.parse.urlencode(params), b"{}", {"X-CSRF-Token": csrf, "Content-Type": "application/json"}, web)
counts = lambda: [int(n) for n in re.findall(r"<dd>(\d+)</dd>", fetch("/demo", opener=web)[2])][:4]
check("the board starts part-way through the day", counts() == [2, 2, 1, 0], counts())
act(job=1, head=5)
check("work can be moved along", counts() == [1, 3, 1, 0], counts())
act(job=1, head=5)
check("a stale click changes nothing", counts() == [1, 3, 1, 0], counts())
act(tx=1)
check("the board can look back", counts() == [5, 0, 0, 0], counts())
act(op="reset")
check("the board can start again", counts() == [2, 2, 1, 0], counts())
check("an action needs its token", fetch("/action/board/step?job=1&head=5", b"{}", {"Content-Type": "application/json"}, web)[0] == 403)

print(f"\n{failures} failure(s)")
sys.exit(bool(failures))
