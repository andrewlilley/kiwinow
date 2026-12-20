#!/usr/bin/env python3
"""Fetch the Stats NZ releases KiwiNow uses and keep only the series it needs.

The Stats NZ "CSV files for download" page is rendered client-side, but the
files themselves sit at predictable addresses:
  /assets/Uploads/<Release>/<Release>-<Period>/Download-data/<slug>-<period>.<ext>
For each source we try the newest plausible reference periods first and take
the first file that downloads. Output, one file per source:
  data/raw/<key>.csv   series_ref, period (YYYY.MM), value
  data/raw/manifest.csv key, period fetched, url, n_series, n_rows
"""
import csv, datetime as dt, fnmatch, io, os, sys, urllib.request, zipfile

UA = {"User-Agent": "Mozilla/5.0 (KiwiNow nowcast; github.com/andrewlilley/kiwinow)"}
B = "https://www.stats.govt.nz/assets/Uploads/"
OUT = "data/raw"
MONTHS = ["January", "February", "March", "April", "May", "June", "July", "August",
          "September", "October", "November", "December"]

# key: (folder, file slug, frequency of the release, extension, series patterns)
SOURCES = {
    "gdp": ("Gross-domestic-product/Gross-domestic-product-{P}", "gross-domestic-product-{p}", "Q", "csv",
            ["SNEQ.SG01RSC00B01", "SNEQ.SG01RSC04B01*", "SNEQ.SG02RSC00B15"]),
    "esm": ("Business-financial-data/Business-financial-data-{P}", "economic-survey-of-manufacturing-{p}", "Q", "zip",
            ["MFGQ.SF*KS"]),
    "wts": ("Business-financial-data/Business-financial-data-{P}", "wholesale-trade-survey-{p}", "Q", "zip",
            ["WTSQ.SF*1CS"]),
    "bfd": ("Business-financial-data/Business-financial-data-{P}", "business-financial-data-{p}", "Q", "zip",
            ["BDCQ.SF1*CS"]),
    "rts": ("Retail-trade-survey/Retail-trade-survey-{P}", "retail-trade-survey-{p}", "Q", "zip",
            ["RTTQ.SF*1KS"]),
    "vbw": ("Value-of-building-work-put-in-place/Value-of-building-work-put-in-place-{P}",
            "value-of-building-work-put-in-place-{p}", "Q", "zip", ["BASQ.SATZ*C2S"]),
    "ect": ("Electronic-card-transactions/Electronic-card-transactions-{P}", "electronic-card-transactions-{p}",
            "M", "zip", ["ECTM.S19S*", "ECTM.S1GS*"]),
    "ei": ("Employment-indicators/Employment-indicators-{P}", "employment-indicators-{p}", "M", "zip",
           ["MEIM.S1?S"]),
    "lms": ("Labour-market-statistics/Labour-market-statistics-{P}", "labour-market-statistics-{p}", "Q", "zip",
            ["QEMQ.SIAZS", "HLFQ.S5IS"]),
}

def periods(freq, n=4):
    """Newest-first candidate reference periods as (Folder-case, slug-case)."""
    today = dt.date.today()
    out = []
    y, m = today.year, today.month
    for _ in range(n * (3 if freq == "Q" else 1) + 3):
        m -= 1
        if m == 0:
            m, y = 12, y - 1
        if freq == "Q" and m % 3 != 0:
            continue
        name = MONTHS[m - 1]
        if freq == "Q":
            out.append((f"{name}-{y}-quarter", f"{name.lower()}-{y}-quarter"))
        else:
            out.append((f"{name}-{y}", f"{name.lower()}-{y}"))
    return out[:n]

def get(url):
    req = urllib.request.Request(url, headers=UA)
    with urllib.request.urlopen(req, timeout=180) as r:
        return r.read()

def rows_from(text, pats):
    rd = csv.DictReader(io.StringIO(text))
    out = []
    for r in rd:
        ref = r.get("Series_reference", "")
        if not any(fnmatch.fnmatchcase(ref, p) for p in pats):
            continue
        v = r.get("Data_value", "").strip()
        if not v:
            continue
        try:
            val = float(v) * 10 ** int(r.get("Magnitude", "0") or 0)
        except ValueError:
            continue
        out.append((ref, r["Period"].strip(), val))
    return out

os.makedirs(OUT, exist_ok=True)
manifest = []
for key, (folder, slug, freq, ext, pats) in SOURCES.items():
    got = None
    for P, p in periods(freq):
        url = B + folder.format(P=P) + "/Download-data/" + slug.format(p=p) + "." + ext
        try:
            b = get(url)
        except Exception:
            continue
        try:
            if ext == "zip":
                z = zipfile.ZipFile(io.BytesIO(b))
                rows = []
                for m in z.namelist():
                    if m.lower().endswith(".csv"):
                        rows += rows_from(z.read(m).decode("utf-8-sig", "replace"), pats)
            else:
                rows = rows_from(b.decode("utf-8-sig", "replace"), pats)
        except Exception as e:
            print(f"WARN {key} {p}: unreadable ({e})"); continue
        if rows:
            got = (p, url, rows); break
    if not got:
        print(f"WARN {key}: no release found; keeping previous file")
        manifest.append((key, "", "", 0, 0)); continue
    p, url, rows = got
    rows = sorted(set(rows))
    with open(f"{OUT}/{key}.csv", "w", newline="") as f:
        w = csv.writer(f); w.writerow(["series_ref", "period", "value"]); w.writerows(rows)
    n_series = len(set(r[0] for r in rows))
    manifest.append((key, p, url, n_series, len(rows)))
    print(f"ok   {key}: {p}, {n_series} series, {len(rows)} rows")

with open(f"{OUT}/manifest.csv", "w", newline="") as f:
    w = csv.writer(f); w.writerow(["key", "period", "url", "n_series", "n_rows"]); w.writerows(manifest)
if all(m[3] == 0 for m in manifest):
    sys.exit("all fetches failed")
