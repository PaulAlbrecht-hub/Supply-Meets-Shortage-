"""
meinNOW_fresh_scrape.py
-----------------------
Completely fresh full scrape of all meinNow training offers.

Covers:
  - All 18 Bereiche (C 00 through C 34) from taxonomy.csv
  - Both Weiterbildungsziel options:
      ute=false  →  "Ich möchte mein Wissen erweitern"
                    (weiterbildungsart: BERUFLICHE_QUALIFIZIERUNG)
      ute=true   →  "Ich möchte einen neuen Abschluss erwerben"
                    (weiterbildungsart: UMSCHULUNG / TEILQUALIFIZIERUNG /
                     BERUFSABSCHLUSS_NACHHOLEN)
  - All pages per topic (no row-count cap; API hard-limits at page 499)

Output:
  - Per-Bereich CSV files in output_by_bereich_v2/
    named  mein_now_C_XX_<label>.csv
  - Final merged file:  output_by_bereich_v2/meinNow_merged_v2.csv

Resumable:
  - _progress.txt records completed (bereich, thema, ziel) combos
  - On restart, already-written (angebot_id, termin_id) pairs are skipped
"""

import sys
import os
import time
import csv
import datetime as dt
import unicodedata
import re
from collections import OrderedDict

import requests
from requests import RequestException

print("Using:", sys.executable)

# ── Config ────────────────────────────────────────────────────────────────────
BASE = "https://rest.mein-now.de/now-prod/suche/pc/v1/bildungsangebot"
HEAD = {
    "Accept": "application/json",
    "X-API-Key": "infosysbub-nowsuche",
    "User-Agent": "training-research/0.4",
}

BASE_DIR      = os.path.dirname(os.path.abspath(__file__))
TAXONOMY_FILE = os.path.join(BASE_DIR, "taxonomy.csv")
OUTDIR        = os.path.join(BASE_DIR, "output_by_bereich_v2")
PROGRESS_FILE = os.path.join(OUTDIR, "_progress.txt")
MERGED_FILE   = os.path.join(OUTDIR, "meinNow_merged_v2.csv")

# Both Weiterbildungsziel variants (name, extra API params)
ZIEL_VARIANTS = [
    ("wissen",    {"ute": "false", "dac": "false"}),  # Wissen erweitern
    ("abschluss", {"ute": "true",  "dac": "false"}),  # Neuen Abschluss erwerben
]

PARAMS_BASE = {
    "ortsunabhaengig": "false",
    "sort": "std",
}

FIELDNAMES = [
    "such_bereich_code",
    "such_bereich_label",
    "such_thema",
    "such_thema_level",
    "angebot_id",
    "titel",
    "anbieter_name",
    "termin_id",
    "beginn",
    "ende",
    "ort",
    "plz",
    "unterrichtsform",
    "unterrichtszeit",
    "dauer_bez",
    "kosten_bucket",
    "waehrung",
    "bildungsart",
]


# ── Utilities ─────────────────────────────────────────────────────────────────
def normalize_text(value):
    if value is None:
        return ""
    s = unicodedata.normalize("NFKC", str(value)).strip()
    return s.strip('"').strip("'").replace("\u200b", "")


def slugify(value):
    s = normalize_text(value)
    s = re.sub(r"[^A-Za-z0-9._-]+", "_", s)
    return s.strip("_") or "unknown"


def ms_to_date(ms):
    if ms is None:
        return ""
    try:
        return dt.datetime.utcfromtimestamp(ms / 1000).date().isoformat()
    except (OSError, ValueError, OverflowError):
        return ""


def first_nonnull(*vals):
    for v in vals:
        if v not in (None, ""):
            return v
    return ""


def get_with_retry(url, headers, params, tries=3, base_pause=1.0):
    for i in range(tries):
        try:
            r = requests.get(url, headers=headers, params=params, timeout=30)
            r.raise_for_status()
            return r
        except RequestException as e:
            if i == tries - 1:
                raise
            wait = base_pause * (2 ** i)
            print(f"    [RETRY] {i + 1}/{tries - 1} after {wait:.0f}s: {e}")
            time.sleep(wait)


# ── Taxonomy ──────────────────────────────────────────────────────────────────
def load_taxonomy_groups(path):
    """
    Returns OrderedDict:
      bereich_code → {bereich_label, topics: [{topic, level}, …]}
    Topic priority: spez_label > schwerpunkt_label > bereich_label
    """
    groups = OrderedDict()
    with open(path, "r", encoding="utf-8-sig", newline="") as f:
        reader = csv.DictReader(f, delimiter=";")
        for row in reader:
            b_code  = normalize_text(row.get("bereich_code"))
            b_label = normalize_text(row.get("bereich_label"))
            sw_label = normalize_text(row.get("schwerpunkt_label"))
            sp_label = normalize_text(row.get("spez_label"))

            if not b_code:
                continue
            if b_code not in groups:
                groups[b_code] = {
                    "bereich_label": b_label,
                    "topics": [],
                    "_seen": set(),
                }

            if sp_label:
                topic, level = sp_label, "spez_label"
            elif sw_label:
                topic, level = sw_label, "schwerpunkt_label"
            elif b_label:
                topic, level = b_label, "bereich_label"
            else:
                continue

            key = topic.casefold()
            if key not in groups[b_code]["_seen"]:
                groups[b_code]["topics"].append({"topic": topic, "level": level})
                groups[b_code]["_seen"].add(key)

    for g in groups.values():
        g.pop("_seen", None)
    return groups


# ── Progress tracking ─────────────────────────────────────────────────────────
def load_done_combos(progress_file):
    """Load set of 'bereich|||thema|||ziel' keys already completed."""
    done = set()
    if os.path.exists(progress_file):
        with open(progress_file, "r", encoding="utf-8") as f:
            for line in f:
                line = line.strip()
                if line:
                    done.add(line)
    return done


def mark_done(progress_file, bereich_code, thema, ziel_name):
    key = f"{bereich_code}|||{thema}|||{ziel_name}"
    with open(progress_file, "a", encoding="utf-8") as f:
        f.write(key + "\n")
    return key


def combo_key(bereich_code, thema, ziel_name):
    return f"{bereich_code}|||{thema}|||{ziel_name}"


def load_existing_keys(outfile):
    """Return set of (angebot_id, termin_id) tuples already in the CSV."""
    keys = set()
    if os.path.exists(outfile) and os.path.getsize(outfile) > 0:
        with open(outfile, "r", encoding="utf-8-sig", newline="") as f:
            reader = csv.DictReader(f, delimiter=";")
            for row in reader:
                k = (str(row.get("angebot_id", "")), str(row.get("termin_id", "")))
                keys.add(k)
    return keys


# ── Main scraping loop ────────────────────────────────────────────────────────
os.makedirs(OUTDIR, exist_ok=True)

groups = load_taxonomy_groups(TAXONOMY_FILE)
total_topics = sum(len(g["topics"]) for g in groups.values())
total_combos = total_topics * len(ZIEL_VARIANTS)
print(f"Taxonomy: {len(groups)} Bereiche, {total_topics} topics -> "
      f"{total_combos} (topic x ziel) combos to scrape.")

done_combos = load_done_combos(PROGRESS_FILE)
print(f"Already completed: {len(done_combos)} combos. Remaining: "
      f"{total_combos - len(done_combos)}.")

grand_total = 0

for bereich_code, b_data in groups.items():
    bereich_label = b_data["bereich_label"]
    topics_all    = b_data["topics"]

    outfile = os.path.join(
        OUTDIR,
        f"mein_now_{slugify(bereich_code)}_{slugify(bereich_label)[:60]}.csv",
    )

    # Load existing (angebot_id, termin_id) pairs for deduplication on resume
    existing_keys = load_existing_keys(outfile)
    write_header  = (not os.path.exists(outfile)) or os.path.getsize(outfile) == 0

    # Count how many combos for this bereich are already done
    bereich_done = sum(
        1 for t in topics_all
        for zn, _ in ZIEL_VARIANTS
        if combo_key(bereich_code, t["topic"], zn) in done_combos
    )
    bereich_total_combos = len(topics_all) * len(ZIEL_VARIANTS)

    print("-" * 80)
    print(f"Bereich: {bereich_code} | {bereich_label}")
    print(f"Topics: {len(topics_all)} | combos done: {bereich_done}/{bereich_total_combos}")
    print(f"Output:  {outfile}")

    if bereich_done == bereich_total_combos:
        print("  → All combos done, skipping.")
        continue

    bereich_new = 0

    with open(outfile, "a", newline="", encoding="utf-8-sig") as out_f:
        writer = csv.DictWriter(
            out_f,
            fieldnames=FIELDNAMES,
            delimiter=";",
            quotechar='"',
            quoting=csv.QUOTE_MINIMAL,
        )
        if write_header:
            writer.writeheader()

        for item in topics_all:
            thema       = item["topic"]
            thema_level = item["level"]

            for ziel_name, ziel_params in ZIEL_VARIANTS:
                ck = combo_key(bereich_code, thema, ziel_name)
                if ck in done_combos:
                    continue

                print(f"  [{bereich_code}] [{ziel_name}] [{thema_level}] {thema} …",
                      flush=True)

                page      = 0
                topic_new = 0

                while True:
                    params = {**PARAMS_BASE, **ziel_params, "page": page, "sw": thema}
                    try:
                        response = get_with_retry(BASE, HEAD, params,
                                                  tries=3, base_pause=1.0)
                    except RequestException as e:
                        print(f"    [ERROR] page={page}: {e}. Skipping remaining pages.")
                        break

                    data_json = response.json()
                    time.sleep(0.25)  # gentle throttle

                    angebote = (
                        (data_json.get("_embedded") or {})
                        .get("bildungsangebotDTOList") or []
                    )
                    if not angebote:
                        break

                    for angebot in angebote:
                        angebot_id    = angebot.get("id")
                        titel         = angebot.get("titel")
                        anbieter      = angebot.get("bildungsanbieter") or {}
                        anbieter_name = anbieter.get("name")
                        bildungsart   = first_nonnull(
                            angebot.get("weiterbildungsart"),
                            angebot.get("bildungsart"),
                        )

                        for termin in (angebot.get("termine") or []):
                            k = (str(angebot_id), str(termin.get("id")))
                            if k in existing_keys:
                                continue
                            existing_keys.add(k)

                            adr = termin.get("adresse") or {}
                            writer.writerow({
                                "such_bereich_code":  bereich_code,
                                "such_bereich_label": bereich_label,
                                "such_thema":         thema,
                                "such_thema_level":   thema_level,
                                "angebot_id":         angebot_id,
                                "titel":              titel,
                                "anbieter_name":      anbieter_name,
                                "termin_id":          termin.get("id"),
                                "beginn":             ms_to_date(termin.get("beginn")),
                                "ende":               ms_to_date(termin.get("ende")),
                                "ort":                adr.get("ort"),
                                "plz":                adr.get("plz"),
                                "unterrichtsform":    (termin.get("unterrichtsform") or {}).get("bezeichnung"),
                                "unterrichtszeit":    (termin.get("unterrichtszeit") or {}).get("bezeichnung"),
                                "dauer_bez":          (termin.get("dauer") or {}).get("bezeichnung"),
                                "kosten_bucket":      termin.get("kostenWert"),
                                "waehrung":           termin.get("kostenWaehrung"),
                                "bildungsart":        bildungsart,
                            })
                            topic_new += 1

                    print(f"    page={page} → {len(angebote)} offers, "
                          f"{topic_new} new rows so far", flush=True)
                    page += 1

                # Mark this (topic, ziel) combination as done
                mark_done(PROGRESS_FILE, bereich_code, thema, ziel_name)
                done_combos.add(ck)
                bereich_new   += topic_new
                grand_total   += topic_new
                time.sleep(0.5)  # pause between (topic, ziel) combos

    print(f"  → {bereich_new:,} new rows written for {bereich_code}")

print("=" * 80)
print(f"Scraping complete. Grand total new rows: {grand_total:,}")
print(f"Per-Bereich CSVs written to: {OUTDIR}")


# ── Merge all per-Bereich CSVs into one merged file ───────────────────────────
print(f"\nMerging per-Bereich CSVs → {MERGED_FILE} …")
merged_count = 0
writer = None

with open(MERGED_FILE, "w", newline="", encoding="utf-8-sig") as out_f:
    for fname in sorted(os.listdir(OUTDIR)):
        if not (fname.startswith("mein_now_") and fname.endswith(".csv")):
            continue
        fpath = os.path.join(OUTDIR, fname)
        with open(fpath, "r", encoding="utf-8-sig", newline="") as in_f:
            reader = csv.DictReader(in_f, delimiter=";")
            if writer is None:
                writer = csv.DictWriter(
                    out_f,
                    fieldnames=reader.fieldnames,
                    delimiter=";",
                    quotechar='"',
                    quoting=csv.QUOTE_MINIMAL,
                    extrasaction="ignore",
                )
                writer.writeheader()
            for row in reader:
                writer.writerow(row)
                merged_count += 1
        print(f"  Merged: {fname}  ({merged_count:,} rows total so far)")

print(f"\nTotal merged rows: {merged_count:,}")
print(f"DONE! Merged file: {MERGED_FILE}")
