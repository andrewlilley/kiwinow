#!/usr/bin/env python3
"""Convert the RBNZ Kiwi-GDP history (nowcasttable.xlsx, downloaded by hand or by
the weekly laptop task into data/manual/kiwigdp/) into data/raw/kg.csv.

One row per weekly update and data group: series_ref = "<quarter>|<group>",
period = publication date (YYYY-MM-DD), value = contribution in pp. The first
row of each quarter's sheet is the starting point, not a data release, so its
contributions are dropped. The row "nowcast" group holds the headline value.
"""
import csv, datetime as dt, pathlib, sys
import openpyxl

SRC = pathlib.Path(sys.argv[1] if len(sys.argv) > 1 else "data/manual/kiwigdp/nowcasttable.xlsx")
OUT = pathlib.Path("data/raw/kg.csv")

if not SRC.exists():
    print(f"kiwigdp: {SRC} not found; skipping")
    sys.exit(0)

wb = openpyxl.load_workbook(SRC, read_only=True, data_only=True)
rows = []
for ws in wb:
    t = ws.title.strip().upper()
    if len(t) != 6 or not t[:4].isdigit() or t[4] != "Q":
        continue
    it = ws.iter_rows(values_only=True)
    header = [str(h).strip() if h else "" for h in next(it)]
    first = True
    for r in it:
        if not r or not isinstance(r[0], str) or r[1] is None:
            continue
        try:
            d = dt.datetime.strptime(r[0].strip(), "%d-%b-%Y").date()
        except ValueError:
            continue  # the "Unit" row
        rows.append((f"{t}|nowcast", d.isoformat(), float(r[1])))
        if not first:
            for g, v in zip(header[2:], r[2:]):
                if g and v not in (None, ""):
                    rows.append((f"{t}|{g}", d.isoformat(), float(v)))
        first = False

rows.sort(key=lambda x: (x[0], x[1]))
OUT.parent.mkdir(parents=True, exist_ok=True)
with OUT.open("w", newline="") as fh:
    w = csv.writer(fh)
    w.writerow(["series_ref", "period", "value"])
    w.writerows(rows)
print(f"kiwigdp: {len(rows)} rows, latest update {max(r[1] for r in rows)}")
