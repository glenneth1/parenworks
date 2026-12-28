# Paren.Works website

The company site, in Common Lisp on [Fluxion](https://fluxion.paren.works/) and
[Kairos](https://kairos.paren.works/).

```sh
./deps.sh     # fetch the tested revisions of Fluxion and Kairos into deps/
./serve       # http://127.0.0.1:5312
PAREN_ENQUIRY_LIMIT=50 ./serve      # then, in another terminal:
tests/check.py
```

| File | Holds |
|---|---|
| `content/projects.lisp` | The projects listed on the site |
| `src/pages.lisp` | The wording of every page |
| `src/layout.lisp` | Header, footer, contact details and the availability line (`*available*`) |
| `src/board.lisp` | The live demonstration |
| `src/enquiries.lisp` | The contact form: checks, storage, email and erasure |
| `src/routes.lisp` | Addresses, redirects and security headers |
| `static/site.css` | Design tokens and styles |
| `brand/` | Scripts that draw the logo and artwork. Run `brand/build.sh` after changes |

Enquiries are stored in Kairos under `PAREN_SITE_DATA` (default `data/`), then emailed if
`PAREN_SMTP_FILE` names a file with the mailbox user and password on two lines. They are erased
after 12 months. To erase one sooner, add its reference or email address as a line in
`forget.txt` in the same folder. It is done within a minute.

Only `/demo` starts a session. Every other page works without cookies or JavaScript.

## Community and support

[Join the conversation](https://web.libera.chat/#paren.works) in **#paren.works on Libera.Chat**.
We build our software in the open. Come and talk to us about Common Lisp, Emacs,
our projects, or something you're building yourself. No installation required.
For private enquiries, please use the [contact form](https://paren.works/contact).

## Project pages

`/projects` groups the project register into `platforms`, `tools` and `next`.
A `next` project is not released, and links to its own website if it has no `:page`.
Set `:shown-on` in `content/projects.lisp` to choose where each entry appears.
Use `home` for a homepage highlight, `business` or `publishing` for a feature
on `/work`, `software` for a short listing on `/work`,
and `open-source` for the licence and repository index. Platforms also
appear as illustrated case studies on `/work`.

For a tool, set `:page` to `/projects/<id>`, include a public screenshot
in `static/images/` and add a `deftool` entry in `src/pages.lisp`. The
page and sitemap are rendered at startup. The screenshots come from the
projects' public documentation; CLoak uses its synthetic demonstration.

## Deployment

```sh
deploy/setup.sh       # once for each server
deploy/deploy.sh      # build, test beside the live site, then switch
deploy/deploy.sh --rollback
```

The site runs on tfs.is as the unprivileged account `paren-site`, on port 5312 behind Caddy.
`deploy/Caddyfile` holds its Caddy block. Enquiries are in `/var/lib/paren-site`, and the
mailbox login is in `/etc/paren-site/smtp`.
