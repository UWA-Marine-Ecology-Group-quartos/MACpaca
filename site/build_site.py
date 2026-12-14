#!/usr/bin/env python3
"""Build the MACpaca website into _site/.

Reads site/parks.yml, scans quartos/ for rendered Quarto reports (.html),
and writes _site/index.html plus copies of the reports, park photos and
workflow infographic. Only reports that exist become links; reports listed
under `planned:` that don't exist yet are shown as "In preparation".

Run locally from the repo root with:  python site/build_site.py
Requires: pyyaml, pillow
"""
from __future__ import annotations

import datetime as dt
import html
import re
import shutil
import sys
from pathlib import Path
from urllib.parse import quote

import yaml
from PIL import Image

ROOT = Path(__file__).resolve().parent.parent
SITE_SRC = ROOT / "site"
QUARTOS = ROOT / "quartos"
OUT = ROOT / "_site"

REPORT_RE = re.compile(r"Appendix\s+([A-Z]\d*)-(?:q-)?(.+)$", re.IGNORECASE)
OTHER_NETWORK = {"id": "other", "name": "Other sites"}


def esc(text) -> str:
    return html.escape(str(text), quote=True)


def url_path(*parts: str) -> str:
    return "/".join(quote(p) for p in parts)


def prettify(name: str) -> str:
    words = re.sub(r"[-_]+", " ", name).strip()
    return words[:1].upper() + words[1:]


def code_sort_key(report: dict):
    m = re.match(r"([A-Z]*)(\d*)", report["code"].upper())
    letters, num = (m.group(1), m.group(2)) if m else ("", "")
    return (letters == "", letters, int(num) if num else 0, report["title"])


def find_reports(folder: str, suffix: str, titles: dict) -> list[dict]:
    """All .html files directly inside quartos/<folder> (sub-folders are ignored)."""
    path = QUARTOS / folder
    if not path.is_dir():
        return []
    reports = []
    for f in sorted(path.glob("*.html")):
        stem = f.stem
        m = REPORT_RE.search(stem)
        if stem in titles:
            code, title = (m.group(1).upper() if m else ""), titles[stem]
        elif m:
            code, title = m.group(1).upper(), m.group(2).strip()
            title = title[:1].upper() + title[1:]
        else:
            code, title = "", prettify(stem)
        if suffix:
            title = f"{title} {suffix}"
        reports.append({"code": code, "title": title, "href": url_path("quartos", folder, f.name), "ready": True})
    return reports


def park_folders(park: dict) -> list[tuple[str, str]]:
    out = []
    for item in park.get("folders", []):
        if isinstance(item, dict):
            out.append((item["path"], item.get("suffix", "")))
        else:
            out.append((str(item), ""))
    return out


CLIP_RE = re.compile(r"(?P<sample>[A-Za-z0-9]+-[A-Za-z]+-[A-Za-z0-9]+)_(?P<species>.+?)_(?P<depth>\d+(?:[._]\d+)?)m", re.IGNORECASE)


def parse_clip_name(name: str) -> dict:
    """Read sample, species and depth from a Cool Clips file name,
    e.g. GB-BV-005_C__auratus_36_1m.mp4 -> GB-BV-005, C. auratus, 36.1 m."""
    m = CLIP_RE.search(Path(name).name)
    if not m:
        return {}
    species = re.sub(r"^([A-Z])_+", r"\1. ", m.group("species")).replace("_", " ")
    return {"sample": m.group("sample").upper(), "species": species,
            "depth": m.group("depth").replace("_", ".") + " m"}


def clip_output(vid: dict) -> Path:
    """Where process_clips.py writes the web version of a raw clip (relative to the repo root)."""
    raw = Path(str(vid["raw"]))
    info = parse_clip_name(raw.name)
    stem = (vid.get("sample") or info.get("sample")
            or re.sub(r"[^A-Za-z0-9_-]+", "-", raw.stem).strip("-"))
    return Path("images/parks/clips") / f"{stem}.mp4"


def make_thumbnail(src: Path, dest: Path, width: int = 900) -> None:
    dest.parent.mkdir(parents=True, exist_ok=True)
    with Image.open(src) as im:
        im = im.convert("RGB")
        if im.width > width:
            im = im.resize((width, round(im.height * width / im.width)), Image.LANCZOS)
        im.save(dest, "JPEG", quality=80, optimize=True)


def render_card(park: dict, cfg: dict) -> str:
    title = esc(park["name"])
    sub = f'<p class="card-sub">{esc(park["subtitle"])}</p>' if park.get("subtitle") else ""

    img = park.get("image") or {}
    vid = park.get("video") or {}
    if park.get("video_src"):
        poster = f' poster="{park["video_poster"]}"' if park.get("video_poster") else ""
        caption = " · ".join(esc(x) for x in [vid.get("caption"), vid.get("depth"), vid.get("sample")] if x)
        figcaption = f'<figcaption>{caption}</figcaption>' if caption else ""
        subject = vid.get("caption") or ""
        if vid.get("species"):
            subject = f'{subject} ({vid["species"]})' if subject else vid["species"]
        label = esc(" ".join(x for x in [f'BRUV clip from {park["name"]}', f'showing {subject}' if subject else "",
                                         f'(sample {vid["sample"]})' if vid.get("sample") else ""] if x))
        media = (f'<figure class="card-media card-media--video">'
                 f'<video class="clip" muted loop playsinline preload="none"{poster} aria-label="{label}">'
                 f'<source src="{park["video_src"]}" type="video/mp4"></video>'
                 f'<span class="clip-badge" aria-hidden="true">BRUV</span>'
                 f'{figcaption}</figure>')
    elif park.get("thumb"):
        credit_text = f'Photo: {img["credit"]}' if img.get("credit") else "Image: Australian Marine Parks"
        caption = " · ".join(esc(x) for x in [img.get("caption"), credit_text] if x)
        credit = f'<a href="{esc(img["source"])}">{caption}</a>' if img.get("source") else caption
        alt = esc(img.get("caption") or park["name"])
        media = (f'<figure class="card-media"><img src="{park["thumb"]}" alt="{alt}" loading="lazy">'
                 f'<figcaption>{credit}</figcaption></figure>')
    else:
        media = '<div class="card-media card-media--empty" aria-hidden="true"></div>'

    syn = ""
    if park.get("syntheses"):
        groups: dict[str, list[str]] = {}
        for s in park["syntheses"]:
            method, _, site = str(s["label"]).partition(" · ")
            href = f'{esc(cfg["synthesis_url"])}{esc(s["id"])}'
            groups.setdefault(method, []).append(f'<a href="{href}">{esc(site or method)}</a>')
        if all(len(v) == 1 and "·" not in k for k, v in groups.items()) and not any(" · " in str(s["label"]) for s in park["syntheses"]):
            body = '<p class="syn-links">' + '<span class="sep" aria-hidden="true">·</span>'.join(v[0] for v in groups.values()) + '</p>'
        else:
            body = "".join(
                f'<p class="syn-row"><span class="syn-method">{esc(k)}</span><span class="syn-items">'
                + ', '.join(v) + '</span></p>'
                for k, v in groups.items())
        syn = f'<div class="block"><h4 class="label">Data syntheses</h4>{body}</div>'

    rows = []
    for r in park["reports"]:
        code = f'<span class="code">{esc(r["code"])}</span>' if r["code"] else ""
        if r["ready"]:
            rows.append(f'<li><a href="{r["href"]}">{code}{esc(r["title"])}</a></li>')
        else:
            rows.append(f'<li class="todo"><span>{code}{esc(r["title"])}</span><span class="pill">In preparation</span></li>')
    reports = (f'<div class="block"><h4 class="label">Reports</h4><ul class="reports">{"".join(rows)}</ul></div>'
               if rows else "")

    code_link = ""
    if park.get("code"):
        href = f'https://github.com/{cfg["repo"]}/tree/main/{url_path(*park["code"].split("/"))}'
        code_link = (f'<a class="code-link" href="{href}"><svg aria-hidden="true" width="16" height="16" viewBox="0 0 24 24" '
                     'fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round">'
                     '<polyline points="16 18 22 12 16 6"></polyline><polyline points="8 6 2 12 8 18"></polyline></svg>'
                     'Data analysis code</a>')

    return (f'<article class="card">{media}<div class="card-body"><div><h3 class="card-title">{title}</h3>{sub}</div>'
            f'{syn}{reports}{code_link}</div></article>')


def main() -> int:
    cfg = yaml.safe_load((SITE_SRC / "parks.yml").read_text(encoding="utf-8"))
    hidden = set(cfg.get("hidden_folders") or [])
    networks = list(cfg.get("networks") or [])
    parks = list(cfg.get("parks") or [])

    if OUT.exists():
        shutil.rmtree(OUT)
    OUT.mkdir()

    # Reports, matched to parks by folder
    claimed = set()
    for park in parks:
        found = []
        for folder, suffix in park_folders(park):
            claimed.add(folder)
            found += find_reports(folder, suffix, park.get("titles") or {})
        have = {r["code"] for r in found}
        for p in park.get("planned") or []:
            if str(p["code"]).upper() not in have:
                found.append({"code": str(p["code"]).upper(), "title": p["title"], "href": "", "ready": False})
        park["reports"] = sorted(found, key=code_sort_key)

    # Any new quartos/ folder with reports that isn't in parks.yml gets a basic card
    if QUARTOS.is_dir():
        for d in sorted(p for p in QUARTOS.iterdir() if p.is_dir()):
            if d.name in claimed or d.name in hidden:
                continue
            reports = find_reports(d.name, "", {})
            if reports:
                print(f"note: quartos/{d.name} is not in parks.yml - added as a new card", file=sys.stderr)
                parks.append({"name": prettify(d.name), "network": "other", "folders": [d.name],
                              "code": f"r/{d.name}" if (ROOT / "r" / d.name).is_dir() else "",
                              "reports": sorted(reports, key=code_sort_key)})

    # Park photos -> small copies for the cards
    for park in parks:
        img = park.get("image") or {}
        src = ROOT / img["file"] if img.get("file") else None
        if src and src.is_file():
            thumb = Path("assets/parks") / (src.stem + ".jpg")
            if not (OUT / thumb).exists():
                make_thumbnail(src, OUT / thumb)
            park["thumb"] = thumb.as_posix()
        elif src:
            print(f"note: photo {img['file']} not found - showing a placeholder for {park['name']}", file=sys.stderr)

    # Highlight clips (optional): the web versions made by site/process_clips.py
    for park in parks:
        vid = park.get("video") or {}
        if not vid.get("raw"):
            continue
        info = parse_clip_name(vid["raw"])
        for key, value in info.items():
            vid.setdefault(key, value)       # anything set in parks.yml wins over the file name
        src = ROOT / clip_output(vid)
        if src.is_file():
            dest = Path("assets/clips") / src.name
            (OUT / dest).parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(src, OUT / dest)
            park["video_src"] = dest.as_posix()
            poster = src.with_suffix(".jpg")
            if poster.is_file():
                shutil.copy2(poster, OUT / dest.with_suffix(".jpg"))
                park["video_poster"] = dest.with_suffix(".jpg").as_posix()
            elif park.get("thumb"):
                park["video_poster"] = park["thumb"]
        else:
            print(f"note: no processed clip for {park['name']} ({src.relative_to(ROOT).as_posix()}) - "
                  "run site/process_clips.py; showing the photo for now", file=sys.stderr)

    # Group by network, in the order listed in parks.yml
    if any(p.get("network") == "other" for p in parks):
        networks.append(OTHER_NETWORK)
    known = {n["id"] for n in networks}
    for p in parks:
        if p.get("network") not in known:
            p["network"] = "other"
            if OTHER_NETWORK not in networks:
                networks.append(OTHER_NETWORK)
                known.add("other")

    sections, filters = [], ['<button type="button" class="filter" data-net="all" aria-pressed="true">All networks</button>']
    for n in networks:
        members = [p for p in parks if p.get("network") == n["id"]]
        if not members:
            continue
        filters.append(f'<button type="button" class="filter" data-net="{esc(n["id"])}" aria-pressed="false">'
                       f'{esc(n["name"].replace(" Network", ""))}</button>')
        cards = "".join(render_card(p, cfg) for p in members)
        sections.append(f'<section class="network" data-net="{esc(n["id"])}"><h3 class="network-title">{esc(n["name"])}</h3>'
                        f'<div class="grid">{cards}</div></section>')

    report_count = sum(1 for p in parks for r in p["reports"] if r["ready"])

    # Workflow infographic: web-sized copy for the page, original for "full size"
    workflow = ROOT / "workflow.png"
    if workflow.is_file():
        shutil.copy2(workflow, OUT / "workflow.png")
        with Image.open(workflow) as im:
            im = im.convert("RGBA")
            white = Image.new("RGBA", im.size, (255, 255, 255, 255))
            im = Image.alpha_composite(white, im).convert("RGB")  # transparent areas -> white, not black
            im.thumbnail((2000, 2000), Image.LANCZOS)
            (OUT / "assets").mkdir(exist_ok=True)
            im.save(OUT / "assets/workflow.jpg", "JPEG", quality=85, optimize=True)

    page = (SITE_SRC / "template.html").read_text(encoding="utf-8")
    for key, value in {
        "FIELD_MANUALS_URL": esc(cfg["field_manuals_url"]),
        "REPO_URL": f'https://github.com/{cfg["repo"]}',
        "PARK_COUNT": str(len(parks)),
        "REPORT_COUNT": str(report_count),
        "FILTERS": "".join(filters),
        "SECTIONS": "".join(sections),
        "BUILD_DATE": dt.date.today().strftime("%-d %B %Y") if sys.platform != "win32" else dt.date.today().strftime("%d %B %Y"),
    }.items():
        page = page.replace("{{" + key + "}}", value)
    (OUT / "index.html").write_text(page, encoding="utf-8")
    shutil.copy2(SITE_SRC / "style.css", OUT / "style.css")

    # Reports (with their _files/ and figures/ folders) keep the same URLs as before
    if QUARTOS.is_dir():
        shutil.copytree(QUARTOS, OUT / "quartos", ignore=shutil.ignore_patterns("*.qmd", "*.R", "*.rds", ".gitignore"))
    (OUT / ".nojekyll").touch()

    print(f"Built _site/: {len(parks)} parks, {report_count} reports linked")
    return 0


if __name__ == "__main__":
    sys.exit(main())
