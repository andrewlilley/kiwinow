#!/usr/bin/env python3
"""Probe Stats NZ data access from GitHub Actions.

Writes data/probe/:
  links.txt      every CSV/ZIP link on the Stats NZ "CSV files for download" page
  catalog.tsv    for each downloaded economic file: series_reference, period range,
                 n obs, units, subject, group, series titles
  status.txt     HTTP status of key hosts
"""
import csv, io, os, re, sys, urllib.request, zipfile, collections

UA = {"User-Agent": "Mozilla/5.0 (KiwiNow nowcast; github.com/andrewlilley/kiwinow)"}
OUT = "data/probe"
os.makedirs(OUT, exist_ok=True)

def get(url, limit=None):
    req = urllib.request.Request(url, headers=UA)
    with urllib.request.urlopen(req, timeout=120) as r:
        return r.status, r.read() if limit is None else r.read(limit)

status = []
for u in ["https://www.stats.govt.nz/", "https://www.stats.govt.nz/large-datasets/csv-files-for-download/",
          "https://api.data.stats.govt.nz/", "https://infoshare.stats.govt.nz/", "https://www.rbnz.govt.nz/"]:
    try:
        s, _ = get(u, 2000); status.append(f"{u}\t{s}")
    except Exception as e:
        status.append(f"{u}\tERROR {e}")
open(f"{OUT}/status.txt", "w").write("\n".join(status) + "\n")

_, page = get("https://www.stats.govt.nz/large-datasets/csv-files-for-download/")
html = page.decode("utf-8", "replace")
open(f"{OUT}/csv_page.html", "w").write(html)
allhrefs = sorted(set(re.findall(r'href="([^"]+)"', html)))
open(f"{OUT}/all_hrefs.txt", "w").write("\n".join(allhrefs) + "\n")
links = sorted(set(h for h in allhrefs if re.search(r'\.(csv|zip)(\?|$)', h, flags=re.I) or "/assets/" in h.lower()))
links = [l if l.startswith("http") else "https://www.stats.govt.nz" + l for l in links]
open(f"{OUT}/links.txt", "w").write("\n".join(links) + "\n")

KEYS = ["gross-domestic-product", "manufactur", "wholesale", "retail-trade", "building-work",
        "electronic-card", "overseas-merchandise", "business-financial", "employment",
        "labour", "business-price", "balance-of-payments", "agricultur", "dairy", "tourism",
        "accommodation", "card", "trade", "building-consent", "consumers-price", "food-price"]
pick = [l for l in links if any(k in l.lower() for k in KEYS)]

rows = []
def summarise(name, text):
    rd = csv.DictReader(io.StringIO(text))
    if not rd.fieldnames or "Series_reference" not in rd.fieldnames:
        rows.append([name, "NO_SERIES_REFERENCE", ",".join(rd.fieldnames or [])[:300]] + [""] * 6)
        return
    agg = collections.OrderedDict()
    for r in rd:
        k = r["Series_reference"]
        a = agg.setdefault(k, {"min": r["Period"], "max": r["Period"], "n": 0, "r": r})
        a["n"] += 1; a["min"] = min(a["min"], r["Period"]); a["max"] = max(a["max"], r["Period"])
    for k, a in agg.items():
        r = a["r"]
        titles = " | ".join(r.get(f"Series_title_{i}", "") for i in range(1, 6) if r.get(f"Series_title_{i}"))
        rows.append([name, k, a["min"], a["max"], str(a["n"]), r.get("UNITS", ""), r.get("Subject", ""),
                     r.get("Group", ""), titles])

for l in pick:
    name = l.rsplit("/", 1)[-1]
    try:
        _, b = get(l)
    except Exception as e:
        rows.append([name, f"DOWNLOAD_ERROR {e}"] + [""] * 7); continue
    if name.lower().endswith(".zip"):
        try:
            z = zipfile.ZipFile(io.BytesIO(b))
            for m in z.namelist():
                if m.lower().endswith(".csv") and z.getinfo(m).file_size < 400_000_000:
                    summarise(f"{name}::{m}", z.read(m).decode("utf-8-sig", "replace"))
        except Exception as e:
            rows.append([name, f"ZIP_ERROR {e}"] + [""] * 7)
    else:
        summarise(name, b.decode("utf-8-sig", "replace"))

with open(f"{OUT}/catalog.tsv", "w", newline="") as f:
    w = csv.writer(f, delimiter="\t")
    w.writerow(["file", "series_reference", "first", "last", "n", "units", "subject", "group", "titles"])
    w.writerows(rows)
print(f"{len(links)} links, {len(pick)} downloaded, {len(rows)} catalogue rows")
