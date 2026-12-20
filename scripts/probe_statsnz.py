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

# The downloads page is rendered client-side; these addresses were read off it
# (Dec 2026). Release-period segments change each release.
B = "https://www.stats.govt.nz/assets/Uploads/"
pick = [B + x for x in [
  "Gross-domestic-product/Gross-domestic-product-September-2026-quarter/Download-data/gross-domestic-product-september-2026-quarter.csv",
  "Business-financial-data/Business-financial-data-September-2026-quarter/Download-data/business-financial-data-september-2026-quarter.zip",
  "Business-financial-data/Business-financial-data-September-2026-quarter/Download-data/economic-survey-of-manufacturing-september-2026-quarter.zip",
  "Business-financial-data/Business-financial-data-September-2026-quarter/Download-data/wholesale-trade-survey-september-2026-quarter.zip",
  "Retail-trade-survey/Retail-trade-survey-September-2026-quarter/Download-data/retail-trade-survey-september-2026-quarter.zip",
  "Value-of-building-work-put-in-place/Value-of-building-work-put-in-place-September-2026-quarter/Download-data/value-of-building-work-put-in-place-september-2026-quarter.zip",
  "Electronic-card-transactions/Electronic-card-transactions-November-2026/Download-data/electronic-card-transactions-november-2026.zip",
  "Employment-indicators/Employment-indicators-October-2026/Download-data/employment-indicators-october-2026.zip",
  "Labour-market-statistics/Labour-market-statistics-September-2026-quarter/Download-data/labour-market-statistics-september-2026-quarter.zip",
  "International-trade/International-trade-September-2026-quarter/Download-data/international-trade-september-2026-quarter.zip",
  "Balance-of-payments/Balance-of-payments-and-international-investment-position-September-2026-quarter/Download-data/balance-of-payments-and-international-investment-position-september-2026-quarter.zip",
  "Business-price-indexes/Business-price-indexes-September-2026-quarter/Download-data/business-price-indexes-september-2026-quarter.zip",
  "Consumers-price-index/Consumers-price-index-September-2026-quarter/Download-data/consumers-price-index-september-2026-quarter-seasonally-adjusted.csv",
]]
open(f"{OUT}/links.txt", "w").write("\n".join(pick) + "\n")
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
