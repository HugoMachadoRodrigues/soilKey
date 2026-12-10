#!/usr/bin/env python3
"""Build the WRB edition correspondence tables shipped in
inst/extdata/wrb_correspondence/ (soilKey 0.9.501).

Input: the step tables of one pair of consecutive editions each
(rsg_<a>_<b>.csv, qual_<a>_<b>.csv for 1998->2006, 2006->2007, 2007->2014,
2014->2015 and 2015->2022), as made from the WRB texts on 2026-12-09, kept in a
work folder outside the repository (the texts themselves are not shipped).

Decisions by Hugo Rodrigues, 2026-12-09 (DECISOES.md of the work folder,
items 1 to 9, all recommendations accepted), applied here:
  item 3  removed qualifiers get no invented equivalent; 1998 Dystric/Eutric
          are not resolved without data
  item 4  Ombric/Rheic of 1998 read with the 2006 meaning, flagged
  item 5  misprint readings
  item 6  a qualifier whose own text is unchanged but whose diagnostic changed
          is same_name_changed_criteria, with a note naming the diagnostic
  item 2  a default target for every split; Albeluvisols -> Retisols
  item 8  inferred targets kept as candidates and marked
The originals are kept in <work>/originais_2026-12-09/ and never edited; the
cleaned step tables overwrite <work>/*.csv and go to the package.

Usage: python3 -I wrb_correspondence_build.py WORKDIR OUTDIR
"""
import csv
import os
import re
import shutil
import sys

STEPS = [("1998", "2006"), ("2006", "2007"), ("2007", "2014"),
         ("2014", "2015"), ("2015", "2022")]
SOURCES = ["1998", "2006", "2007", "2014", "2015"]
COLS = ["from_name", "from_code", "to_name", "to_code", "relation",
        "condition", "from_page", "to_page", "note"]
IDENTITY = ("same", "same_name_changed_criteria")
REL_LETTER = {"same": "S", "same_name_changed_criteria": "C", "renamed": "R",
              "split": "X", "merged": "M", "moved_part": "P",
              "removed": "D", "unresolved": "U"}
DECISIONS = "Hugo, 2026-12-09"


def read(path):
    with open(path, newline="", encoding="utf-8") as f:
        return [dict(r) for r in csv.DictReader(f)]


def write(path, rows, cols):
    with open(path, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=cols, quoting=csv.QUOTE_MINIMAL,
                           lineterminator="\n", extrasaction="ignore")
        w.writeheader()
        for r in rows:
            w.writerow({c: r.get(c, "") for c in cols})


def ascii_check(rows, where):
    for r in rows:
        for k, v in r.items():
            if isinstance(v, str) and any(ord(ch) > 127 for ch in v):
                bad = "".join(ch for ch in v if ord(ch) > 127)
                raise SystemExit(f"non-ASCII in {where}: {k}={v!r} ({bad!r})")


def add_note(r, txt):
    r["note"] = (r["note"].rstrip() + (" " if r["note"].strip() else "") + txt).strip()


def find(rows, frm, to=None):
    out = [r for r in rows if r["from_name"] == frm and (to is None or r["to_name"] == to)]
    if not out:
        raise SystemExit(f"row not found: {frm} -> {to}")
    return out


# ---------------------------------------------------------------- item 6 ----
# Diagnostics each qualifier is built on (by name) and the diagnostics that
# changed in each step (from the diag_<a>_<b>.md lists of the work folder).
QUAL_DIAG = {
    "albic": "Albic Hyperalbic Glossalbic Entic Neocambic Claric",
    "andic properties": "Andic Aluandic Silandic Thaptandic Thaptoandic Thaptaluandic "
                        "Thaptoaluandic Thaptosilandic Protoandic Infraandic",
    "anthraquic horizon": "Anthraquic Hydragric Hyperhydragric",
    "anthric horizon or properties": "Anthric Anthromollic Anthroumbric",
    "argic horizon": "Luvic Lixic Acric Alic Hyperalic Cutanic Profondic Lamellic Nudiargic "
                     "Totilamellic Argisodic",
    "abrupt textural change": "Abruptic Geoabruptic",
    "calcic horizon": "Calcic Hypercalcic Orthicalcic",
    "cambic horizon": "Cambic Brunic Neocambic",
    "chernic horizon": "Chernic Voronic Tonguichernic",
    "cryic horizon": "Cryic",
    "duric horizon": "Duric Hyperduric Endoduric",
    "petroduric horizon": "Petroduric",
    "ferralic horizon": "Ferralic Xanthic",
    "ferralic (sideralic) properties": "Hyperferralic Hypoferralic Sideralic Hypersideralic",
    "ferric horizon": "Ferric Hyperferric",
    "folic horizon": "Folic Thaptofolic",
    "fragic horizon": "Fragic",
    "fulvic horizon": "Fulvic",
    "gypsic horizon": "Gypsic Hypergypsic Hypogypsic",
    "petrocalcic horizon": "Petrocalcic",
    "petrogypsic horizon": "Petrogypsic",
    "histic horizon": "Histic Thaptohistic Fibrihistic Saprihistic Ombric Rheic",
    "hortic horizon": "Hortic",
    "irragric horizon": "Irragric",
    "plaggic horizon": "Plaggic",
    "terric horizon": "Terric",
    "pretic horizon": "Pretic",
    "melanic horizon": "Melanic",
    "mollic horizon": "Mollic Pachic Molliglossic Tonguimollic Somerimollic Greyic Greyzemic Mollihumic",
    "umbric horizon": "Umbric Pachic Umbriglossic Tonguiumbric Someriumbric Umbrihumic",
    "natric horizon": "Natric Hypernatric Nudinatric",
    "nitic horizon": "Nitic",
    "plinthic horizon": "Plinthic Epiplinthic",
    "petroplinthic horizon": "Petroplinthic Fractiplinthic Plinthofractic",
    "pisoplinthic horizon": "Pisoplinthic",
    "salic horizon": "Salic Episalic Endosalic Hypersalic Protosalic",
    "spodic horizon": "Spodic Carbic Rustic Ortsteinic Hyperspodic Protospodic Infraspodic",
    "thionic (sulfuric) horizon": "Thionic Hyperthionic Orthothionic Orthithionic Hypothionic",
    "vertic horizon": "Vertic",
    "vertic properties (protovertic horizon)": "Protovertic",
    "vitric properties": "Vitric Thaptovitric",
    "yermic horizon or properties": "Yermic Nudiyermic",
    "takyric horizon or properties": "Takyric",
    "sombric horizon": "Sombric",
    "aridic properties": "Aridic Protoaridic",
    "geric properties": "Geric",
    "gleyic properties": "Gleyic Epigleyic Endogleyic Oxygleyic Reductigleyic Relictigleyic",
    "stagnic properties": "Stagnic Epistagnic Endostagnic Protostagnic Relictistagnic",
    "continuous rock": "Leptic Epileptic Endoleptic Lithic Nudilithic",
    "lithological discontinuity": "Ruptic Raptic",
    "secondary carbonates (protocalcic properties)": "Protocalcic Pisocalcic Hypocalcic",
    "fluvic material": "Fluvic Endofluvic Orthofluvic Akrofluvic",
    "sulfidic material": "Protothionic Sulfidic Hypersulfidic Hyposulfidic",
    "tephric material": "Tephric Prototephric",
    "calcaric material": "Calcaric",
    "gypsiric material": "Gypsiric",
    "dolomitic material": "Dolomitic",
    "colluvic material": "Colluvic",
    "technic hard material": "Ekranic Technolithic Technoleptic",
    "albeluvic tonguing / retic properties": "Retic Glossic",
    "limnic material": "Limnic",
    "ornithogenic material": "Ornithic",
}
DIAG_OF = {}
for d, names in QUAL_DIAG.items():
    for n in names.split():
        DIAG_OF.setdefault(n, []).append(d)

CHANGED = {
    ("1998", "2006"): """andic properties|anthraquic horizon|hortic horizon|irragric horizon|plaggic horizon|
        terric horizon|argic horizon|calcic horizon|cambic horizon|cryic horizon|duric horizon|
        ferralic horizon|ferric horizon|folic horizon|fragic horizon|fulvic horizon|gypsic horizon|
        histic horizon|melanic horizon|mollic horizon|umbric horizon|natric horizon|nitic horizon|
        petrocalcic horizon|petroduric horizon|petrogypsic horizon|petroplinthic horizon|
        plinthic horizon|salic horizon|spodic horizon|thionic (sulfuric) horizon|vertic horizon|
        vitric properties|abrupt textural change|aridic properties|continuous rock|
        ferralic (sideralic) properties|geric properties|gleyic properties|stagnic properties|
        secondary carbonates (protocalcic properties)|fluvic material|sulfidic material|tephric material""",
    ("2006", "2007"): """cambic horizon|ferric horizon|plinthic horizon|fragic horizon|mollic horizon|
        umbric horizon|plaggic horizon|salic horizon|spodic horizon|gleyic properties|
        stagnic properties|vitric properties|sulfidic material|tephric material""",
    ("2007", "2014"): """albic|anthric horizon or properties|takyric horizon or properties|
        yermic horizon or properties|chernic horizon|vertic properties (protovertic horizon)|
        argic horizon|natric horizon|mollic horizon|umbric horizon|cambic horizon|
        abrupt textural change|albeluvic tonguing / retic properties|gleyic properties|
        stagnic properties|secondary carbonates (protocalcic properties)|
        ferralic (sideralic) properties|technic hard material|sulfidic material|colluvic material""",
    ("2014", "2015"): """anthraquic horizon|argic horizon|natric horizon|chernic horizon|mollic horizon|
        umbric horizon|vertic horizon|vertic properties (protovertic horizon)|plaggic horizon|
        pretic horizon|sombric horizon|spodic horizon|hortic horizon|irragric horizon|ferric horizon|
        plinthic horizon|petroplinthic horizon|gleyic properties|anthric horizon or properties|
        aridic properties|calcaric material|gypsiric material|albic|sulfidic material""",
    ("2015", "2022"): """argic horizon|natric horizon|abrupt textural change|
        albeluvic tonguing / retic properties|anthraquic horizon|calcic horizon|gypsic horizon|
        cambic horizon|chernic horizon|mollic horizon|umbric horizon|duric horizon|
        petroduric horizon|ferralic horizon|ferric horizon|fragic horizon|hortic horizon|
        irragric horizon|nitic horizon|petrocalcic horizon|petrogypsic horizon|
        petroplinthic horizon|pisoplinthic horizon|plaggic horizon|plinthic horizon|pretic horizon|
        salic horizon|sombric horizon|spodic horizon|terric horizon|thionic (sulfuric) horizon|
        cryic horizon|continuous rock|gleyic properties|stagnic properties|
        lithological discontinuity|secondary carbonates (protocalcic properties)|
        ferralic (sideralic) properties|takyric horizon or properties|yermic horizon or properties|
        calcaric material|dolomitic material|fluvic material|sulfidic material|limnic material|
        ornithogenic material|albic""",
}
CHANGED = {k: set(x.strip() for x in v.split("|")) for k, v in CHANGED.items()}
for k, v in CHANGED.items():
    unknown = v - set(QUAL_DIAG)
    if unknown:
        raise SystemExit(f"unknown diagnostic keys {unknown} in {k}")


def is_specifier(r):
    n = r["from_name"] or r["to_name"]
    c = r["from_code"] or r["to_code"]
    return n.endswith("-") or c.startswith("..") or n in SPEC_1998


SPEC_1998 = {"Bathi", "Orthi", "Epi", "Endo", "Cumuli", "Hyper", "Hypo", "Para", "Proto", "Thapto"}


def spec_name(n):
    return n[:-1] if n.endswith("-") else n


# ---------------------------------------------------------- cleaning ----
def clean(work):
    orig = os.path.join(work, "originais_2026-12-09")
    os.makedirs(orig, exist_ok=True)
    tables = {}
    for a, b in STEPS:
        for kind in ("rsg", "qual"):
            fn = f"{kind}_{a}_{b}.csv"
            src = os.path.join(orig, fn)
            if not os.path.exists(src):          # first run: back up the original
                shutil.copy2(os.path.join(work, fn), src)
            rows = read(src)
            for r in rows:
                r["inferred"] = ""
                r["flag"] = ""
            tables[(kind, a, b)] = rows
    log = []

    def L(step, txt):
        log.append(f"{step}: {txt}")

    # ---- item 5: misprints and duplicates --------------------------------
    rs = tables[("rsg", "1998", "2006")]
    seen, keep = set(), []
    for r in rs:                                   # exact duplicate of a row
        k = (r["from_name"], r["to_name"], r["condition"][:60])
        k2 = (r["from_name"], r["to_name"])
        if k2 == ("Albeluvisols", "Gleysols") and k2 in seen:
            L("rsg 1998-2006", "duplicate Albeluvisols -> Gleysols row dropped (item 5)")
            continue
        seen.add(k2)
        keep.append(r)
    tables[("rsg", "1998", "2006")] = keep
    # item 2 example (DECISOES): a calcareous 1998 Leptosol without rock may
    # become Phaeozem, Kastanozem, Calcisol or Regosol: the table had one row per
    # target only for Phaeozems and Regosols.
    lp = find(keep, "Leptosols", "Phaeozems")[0]
    for tn, tc, cond, pg in (
            ("Kastanozems", "KS", "as above, with a mollic horizon and secondary carbonates or a calcic "
             "horizon within 50 cm below it -> Kastanozems (Rendzic)", "72"),
            ("Calcisols", "CL", "as above, with a calcic horizon starting within 100 cm and no mollic "
             "horizon -> Calcisols", "73")):
        nr = dict(lp, to_name=tn, to_code=tc, condition=cond, to_page=pg,
                  note="Inferred from comparing the two keys; no change list in either text states it. "
                       "Row added for the targets the Leptosols -> Regosols row names (DECISOES item 2).")
        keep.insert(keep.index(lp) + 1, nr)
        L("rsg 1998-2006", f"row Leptosols -> {tn} added (DECISOES item 2 example)")

    q98 = tables[("qual", "1998", "2006")]
    r = find(q98, "Aricic")[0]
    r["flag"] = "misprint_read"
    add_note(r, f"Read as Aric ({DECISIONS}, item 5).")
    r = find(q98, "Hypogyspic")[0]
    r["flag"] = "misprint_read"
    add_note(r, f"Read as Hypogypsic ({DECISIONS}, item 5).")
    for r in find(q98, "Thaptic"):
        r["flag"] = "misprint_read"
        add_note(r, f"Read as Thaptandic or Thaptovitric ({DECISIONS}, item 5).")
    r = find(q98, "Petroferric")[0]
    r.update(relation="renamed", condition="", flag="misprint_read")
    r["note"] = ("'Petroferric' appears in the 1998 Planosols list without definition; read as the 1998 "
                 f"Petroplinthic ({DECISIONS}, item 5). The petroplinthic horizon was redefined in 2006.")
    L("qual 1998-2006", "Petroferric read as Petroplinthic (renamed), item 5")
    for nm in ("Hypoduric", "Endoduric"):
        r = find(q98, nm)[0]
        r.update(to_name="", to_code="", to_page="", relation="unresolved", condition="",
                 flag="undefined_name")
        r["note"] = (f"'{nm}' is printed in a 1998 list (Table 4) without a 1998 definition; not resolved "
                     f"({DECISIONS}, item 5). Nearest 2006 names: Duric"
                     + (", Endoduric." if nm == "Endoduric" else "."))
        L("qual 1998-2006", f"{nm} -> unresolved (item 5)")
    for r in q98:
        if r["note"].find("Ortihiplinthic") >= 0:
            r["flag"] = r["flag"] or "misprint_read"
    r = find(q98, "Lixic")[0]
    add_note(r, f"The 2006 'CEC 24 or more' is read as 'less than 24' ({DECISIONS}, item 5).")

    q06 = tables[("qual", "2006", "2007")]
    r = find(q06, "Lixic")[0]
    r.update(relation="same", flag="misprint_read")
    r["note"] = ("The 2006 text prints CEC 24 cmolc/kg clay 'or more'; read as 'less than 24' as in the "
                 f"Lixisols key and the 2007 text ({DECISIONS}, item 5), so the qualifier is unchanged.")
    L("qual 2006-2007", "Lixic same (2006 misprint read as < 24), item 5")
    r = find(q06, "Laxic")[0]
    r["flag"] = "misprint_read"
    r["note"] = ("Bulk density threshold raised from 0.8 to 0.9 kg/dm3; the 2007 text prints '0.89' "
                 f"(old and new value together), read as 0.9 ({DECISIONS}, item 5).")
    q15 = tables[("qual", "2015", "2022")]
    r = find(q15, "Hypergypsic")[0]
    r["flag"] = "misprint_read"
    add_note(r, f"Code jg kept ({DECISIONS}, item 5).")
    for r in q15:
        if r["to_name"] == "Pelocrustic":
            r["to_code"] = "pq"
            r["flag"] = "misprint_read"
            add_note(r, f"Code pq kept ({DECISIONS}, item 5).")
    q1415 = tables[("qual", "2014", "2015")]
    for nm in ("Calcifractic", "Oligoeutric"):
        r = find(q1415, nm)[0]
        r["flag"] = "misprint_read"
        add_note(r, f"The 2015 misspelling is read as {nm} ({DECISIONS}, item 5).")
    # 2007 duplicate qualifiers in the RSG lists (Stagnic in Anthrosols etc.):
    # nothing to drop in these tables, the lists are read once (item 5).

    # ---- item 8: targets the ISIS measurement of 2026-12-09 found missing -----
    # The 2022 Plinthosols take any plinthic, pisoplinthic or petroplinthic
    # horizon starting <= 100 cm (2015: <= 50 cm, or plinthic <= 100 cm under a
    # stagnic layer; the Plinthosols row of the table): the groups keyed after
    # the Plinthosols lose such soils, not only the Cambisols. ISIS: 2006
    # (Pisoplinthic, Plinthic) Acrisols named Plinthosols by ISRIC in 2022.
    r22 = tables[("rsg", "2015", "2022")]
    names = {r["from_code"]: r["from_name"] for r in r22 if r["from_code"]}
    tpl = find(r22, "Cambisols", "Plinthosols")[0]
    pos = r22.index(tpl) + 1
    for code in "NT FR CH KS PH UM DU GY CL RT AC LX AL LV AR FL RG".split():
        frm = names[code]
        own = find(r22, frm, frm)[0]
        nr = dict(tpl, from_name=frm, from_code=code, from_page=own["from_page"],
                  condition="plinthic, pisoplinthic or petroplinthic horizon starting > 50 and <= 100 cm "
                            "(a plinthic one without a stagnic layer above it) -> Plinthosols",
                  note="Read from the widened 2022 Plinthosol test (Plinthosols row), not stated by the "
                       "text. Added after the ISIS measurement of 2026-12-09: 2006 Pisoplinthic and "
                       "Plinthic Acrisols named Plinthosols in ISRIC's 2022 labels.",
                  flag="inferred_from_isis")
        r22.insert(pos, nr)
        pos += 1
    L("rsg 2015-2022", "rows <group> -> Plinthosols added for 17 groups keyed after the Plinthosols "
                       "(ISIS measurement, item 8)")
    fr = find(r22, "Ferralsols", "Ferralsols")[0]
    pos = r22.index(fr) + 1
    for tn, tc, cond in (("Acrisols", "AC", "low-activity clay, base status below 50 percent"),
                         ("Lixisols", "LX", "low-activity clay, base status 50 percent or more"),
                         ("Alisols", "AL", "high-activity clay, base status below 50 percent"),
                         ("Luvisols", "LV", "high-activity clay, base status 50 percent or more")):
        own = find(r22, tn, tn)[0]
        r22.insert(pos, dict(fr, to_name=tn, to_code=tc, relation="moved_part", to_page=own["to_page"],
                             condition="argic horizon starting at or above the upper limit of the ferralic "
                                       "horizon that met the 2015 exception only through geric properties "
                                       f"(ECEC 1.5 cmolc/kg clay or less) and has delta pH below 0 -> {tn} "
                                       f"({cond})",
                             note="Not stated by the text: the 2022 argic exception uses delta pH >= 0 "
                                  "instead of geric properties (Ferralsols row). Added after the ISIS "
                                  "measurement of 2026-12-09: 1998 and 2006 Ferralsols named Acrisols by "
                                  "ISRIC in 2022.",
                             flag="inferred_from_isis"))
        pos += 1
    L("rsg 2015-2022", "rows Ferralsols -> Acrisols/Lixisols/Alisols/Luvisols added (ISIS measurement, item 8)")

    # ---- follow-up 1 (Hugo, 2026-12-09): Stagnic Albeluvisols -------------------
    st = find(tables[("rsg", "2007", "2014")], "Albeluvisols", "Stagnosols")[0]
    add_note(st, "Stagnic in a 2006/2007 name does not decide this split: the default stays Retisols "
                 "(Hugo, 2026-12-09; ISIS: ISRIC named all 3 Stagnic Albeluvisols Retisols in 2022). "
                 "The DECISOES item 2 example is withdrawn.")
    L("rsg 2007-2014", "Albeluvisols -> Stagnosols: Stagnic no longer resolves the split (follow-up 1)")

    # ---- item 4: Ombric and Rheic of 1998 ----------------------------------
    for nm in ("Ombric", "Rheic"):
        r = find(q98, nm)[0]
        r.update(relation="same", flag="meaning_read_as_2006")
        add_note(r, "The 1998 definitions of Ombric and Rheic look swapped; read with the 2006 meaning, "
                    f"which all later editions keep ({DECISIONS}, item 4).")
        L("qual 1998-2006", f"{nm} read with the 2006 meaning, item 4")

    # ---- item 3: 1998 Dystric/Eutric not resolved without data ----------------
    for nm, other in (("Dystric", "Eutric"), ("Eutric", "Dystric")):
        r = find(q98, nm)[0]
        r["flag"] = "unresolved_without_data"
        add_note(r, "1998 tests some part of 20-100 cm, 2006 the major part: not resolved without data "
                    f"({DECISIONS}, item 3).")
        oc = "eu" if other == "Eutric" else "dy"
        nr = dict(r, to_name=other, to_code=oc, relation="moved_part",
                  condition=f"the 2006 major-part test gives {other} -> {other}",
                  flag="unresolved_without_data",
                  note=f"Possible 2006 reading of a 1998 {nm} soil; which one needs the base saturation by "
                       f"depth ({DECISIONS}, item 3).")
        q98.insert(q98.index(r) + 1, nr)
        L("qual 1998-2006", f"{nm}: {other} added as candidate, unresolved without data (item 3)")
    for (kind, a, b), rows in tables.items():
        if kind != "qual":
            continue
        for r in rows:
            if r["relation"] == "removed":
                r["flag"] = r["flag"] or "no_equivalent"
                if r["from_name"] == "Solodic":
                    add_note(r, f"Not translated to Columnic ({DECISIONS}, item 3).")

    # ---- item 6: same text, changed diagnostic -------------------------------
    n6 = 0
    for (kind, a, b), rows in tables.items():
        if kind != "qual":
            continue
        ch = CHANGED[(a, b)]
        for r in rows:
            if r["relation"] != "same" or is_specifier(r):
                continue
            diags = [d for d in DIAG_OF.get(r["from_name"], []) if d in ch]
            if not diags:
                continue
            r["relation"] = "same_name_changed_criteria"
            add_note(r, f"Qualifier text unchanged; the {' and the '.join(diags)} changed in {b} "
                        f"(diag_{a}_{b}.md); the name may cover different soils ({DECISIONS}, item 6).")
            n6 += 1
            L(f"qual {a}-{b}", f"{r['from_name']}: same -> same_name_changed_criteria ({', '.join(diags)})")

    # ---- inferred column -------------------------------------------------------
    for (kind, a, b), rows in tables.items():
        for r in rows:
            txt = (r["note"] + " " + r["condition"]).lower()
            r["inferred"] = "TRUE" if (r["relation"] not in IDENTITY + ("new",)
                                       and "inferred" in txt) else "FALSE"
            # v0.9.501 (Hugo, 2026-12-09, corr follow-up 3): rows added after the
            # ISIS check are told apart from targets inferred from the texts
            r["inferred_from_isis"] = "TRUE" if r.get("flag") == "inferred_from_isis" else "FALSE"

    for (kind, a, b), rows in tables.items():
        ascii_check(rows, f"{kind}_{a}_{b}")
        write(os.path.join(work, f"{kind}_{a}_{b}.csv"), rows, COLS + ["inferred", "inferred_from_isis", "flag"])
    with open(os.path.join(work, "CLEANING_LOG.txt"), "w") as f:
        f.write(f"Cleaning of the step tables, {DECISIONS} (DECISOES.md items 2-6).\n")
        f.write(f"Item 6 changes: {n6}\n")
        f.write("\n".join(log) + "\n")
    return tables, log


# ---------------------------------------------------------- composition ----
def vocab(tables, kind, ed):
    """Names of edition ed: from-names of its outgoing step, to-names of the incoming."""
    names = {}
    for (k, a, b), rows in tables.items():
        if k != kind:
            continue
        nm = (lambda r, n: spec_name(n) if (kind == "qual" and is_specifier(r)) else n)
        if a == ed:
            for r in rows:
                if r["from_name"]:
                    names.setdefault(nm(r, r["from_name"]), set()).add(r["from_code"])
        if b == ed:
            for r in rows:
                if r["to_name"]:
                    names.setdefault(nm(r, r["to_name"]), set()).add(r["to_code"])
    return names


def default_row(rows, name):
    """The default among the rows of one name: same name, then a row the text
    marks as the default, then renamed, then the first (DECISOES item 2)."""
    for r in rows:
        if r["to_name"] == name and r["relation"] in IDENTITY:
            return r
    for r in rows:
        if "default" in r["condition"].lower():
            return r
    for r in rows:
        if r["relation"] in ("renamed", "merged", "same", "same_name_changed_criteria"):
            return r
    return rows[0]


FREE_SPEC_NEW = {"Amphi", "Ano", "Bathy", "Endo", "Epi", "Kato", "Panto", "Poly", "Supra", "Thapto"}


def step_rows(tables, kind, a, b):
    rows = tables[(kind, a, b)]
    by = {}
    for r in rows:
        if r["from_name"]:
            key = spec_name(r["from_name"]) if (kind == "qual" and is_specifier(r)) else r["from_name"]
            by.setdefault(key, []).append(r)
    return by


def expand(tables, kind, name, a, b, cache={}):
    """One step for one name: list of (to_name, row-like dict, is_default)."""
    by = step_rows(tables, kind, a, b)
    if kind == "qual" and name in ("Hyper", "Hypo", "Ortho", "Proto") and name not in by \
            and a in ("2014", "2015"):
        r = {"from_name": name, "to_name": "", "to_code": "", "relation": "removed", "condition": "",
             "from_page": "", "to_page": "", "inferred": "FALSE", "flag": "no_free_specifier",
             "note": f"{name}- is no free specifier after 2014; it survives only in the subqualifiers "
                     "defined in the qualifier chapter"}
        return [("", r, True)]
    if name in by:
        rows = by[name]
        d = default_row(rows, name)
        return [(spec_name(r["to_name"]) if kind == "qual" and is_specifier(r) else r["to_name"],
                 r, r is d) for r in rows]
    if kind != "qual":
        raise SystemExit(f"RSG {name} has no row in {a}->{b}")
    # specifier + qualifier (e.g. Endogleyic when the step lists Endo- and Gleyic)
    specs = sorted([s for s, rs in by.items() if any(is_specifier(r) for r in rs)]
                   + ["Hyper", "Hypo", "Ortho", "Proto"], key=len, reverse=True)
    for s in specs:
        if name.lower().startswith(s.lower()) and len(name) > len(s) + 2:
            base = name[len(s)].upper() + name[len(s) + 1:]
            if base not in by:
                continue
            sres = expand(tables, kind, s, a, b) if s in by else [(s, None, True)]
            out = []
            to_vocab = vocab(tables, "qual", b)
            for (tn, tr, tdef) in expand(tables, kind, base, a, b):
                for (sn, sr, sdef) in sres:
                    note = ""
                    if not tn:
                        comp = ""
                    elif not sn:
                        comp = tn
                        note = f"specifier {s}- dropped in {b}"
                    else:
                        comp = sn + tn.lower()
                        if comp not in to_vocab and sn not in FREE_SPEC_NEW and b in ("2014", "2015", "2022"):
                            note = f"{sn}- is no free specifier in {b}; {comp} is not a {b} name, written {tn}"
                            comp = tn
                    rr = dict(tr)
                    rr["from_name"] = name
                    rr["to_name"] = comp
                    rr["to_code"] = tr["to_code"] if comp == tn else ""
                    if sr is not None and sr["relation"] not in IDENTITY:
                        rr["note"] = (rr.get("note", "") + f" Specifier: {sr['note']}").strip()
                    if note:
                        rr["note"] = (rr.get("note", "") + " " + note + ".").strip()
                        rr["relation"] = rr["relation"] if rr["relation"] not in ("same",) else "same_name_changed_criteria"
                    rr["decomposed"] = f"{s}+{base}"
                    out.append((comp, rr, tdef and sdef))
            return out
    return None


def compose(tables, kind, ed, name):
    """All paths from (ed, name) to 2022."""
    idx = [i for i, (a, b) in enumerate(STEPS) if a == ed][0]
    paths = [(name, [], True)]
    for (a, b) in STEPS[idx:]:
        new = []
        for (cur, rows, isdef) in paths:
            if cur == "":
                new.append((cur, rows, isdef))
                continue
            ex = expand(tables, kind, cur, a, b)
            if ex is None:
                r = {"from_name": cur, "to_name": "", "relation": "unresolved", "condition": "",
                     "from_page": "", "to_page": "", "note": f"{cur} not found in the {a} list",
                     "inferred": "FALSE", "inferred_from_isis": "FALSE", "flag": "not_found"}
                new.append(("", rows + [(a, b, r)], isdef))
                continue
            for (tn, r, d) in ex:
                new.append((tn, rows + [(a, b, r)], isdef and d))
        paths = new
    return paths


def summarise(ed, name, code, paths, kind):
    out = {}
    for (tn, rows, isdef) in paths:
        rels = [r["relation"] for (_, _, r) in rows]
        nonid = sum(1 for x in rels if x not in IDENTITY)
        inferred = any(r.get("inferred") == "TRUE" for (_, _, r) in rows)
        from_isis = any(r.get("inferred_from_isis") == "TRUE" for (_, _, r) in rows)
        flags = sorted(set(r.get("flag", "") for (_, _, r) in rows if r.get("flag")))
        unresolved = (tn == "" or any(r["relation"] == "unresolved" for (_, _, r) in rows)
                      or "unresolved_without_data" in flags)
        conds, changed = [], []
        for (a, b, r) in rows:
            if r["relation"] not in IDENTITY:
                c = r["condition"] or r["relation"].replace("_", " ")
                conds.append(f"{a}>{b}: {c}")
            elif r["relation"] == "same_name_changed_criteria":
                changed.append(f"{a}>{b}")
        pages = [f"{rows[0][0]} p{rows[0][2].get('from_page') or '?'}"] + \
                [f"{b} p{r.get('to_page') or '-'}" for (a, b, r) in rows]
        rank = (0 if isdef else 1, 1 if (inferred or from_isis) else 0, nonid)
        rec = dict(from_edition=ed, from_name=name, from_code=code, to_name=tn,
                   to_code=next((r.get("to_code", "") for (_, _, r) in rows[::-1]), ""),
                   is_default="TRUE" if isdef else "FALSE",
                   path=">".join(REL_LETTER.get(x, "?") for x in rels),
                   inferred="TRUE" if inferred else "FALSE",
                   inferred_from_isis="TRUE" if from_isis else "FALSE",
                   unresolved="TRUE" if unresolved else "FALSE",
                   flags=";".join(flags),
                   conditions=" | ".join(conds),
                   changed_criteria=", ".join(changed),
                   pages=" > ".join(pages), n_paths=1, _rank=rank)
        if tn in out:
            out[tn]["n_paths"] += 1
            if rank < out[tn]["_rank"]:
                rec["n_paths"] = out[tn]["n_paths"]
                out[tn] = rec
        else:
            out[tn] = rec
    recs = sorted(out.values(), key=lambda x: (x["_rank"], x["to_name"]))
    # the default is the target of the all-default path; if a split sends the
    # default path to "no 2022 name", that empty target is the default
    if not any(x["is_default"] == "TRUE" for x in recs):
        recs[0]["is_default"] = "TRUE"
    n = len(recs)
    for x in recs:
        x["n_candidates"] = n
        x["ambiguous"] = "TRUE" if n > 1 else "FALSE"
    return recs


DIRECT_COLS = ["from_edition", "from_name", "from_code", "to_name", "to_code", "is_default",
               "n_candidates", "ambiguous", "inferred", "inferred_from_isis", "unresolved", "flags", "path",
               "conditions", "changed_criteria", "pages", "n_paths"]


def build_direct(tables):
    rsg, qual = [], []
    for ed in SOURCES:
        for kind, sink in (("rsg", rsg), ("qual", qual)):
            vv = vocab(tables, kind, ed)
            for name in sorted(vv):
                codes = sorted(c for c in vv[name] if c)
                code = codes[0] if codes else ""
                paths = compose(tables, kind, ed, name)
                recs = summarise(ed, name, code, paths, kind)
                if kind == "qual":
                    isspec = name in SPEC_1998 or any(
                        is_specifier(r) and spec_name(r["from_name"]) == name
                        for (k, a, b), rows in tables.items() if k == "qual" and a == ed for r in rows)
                    for x in recs:
                        x["kind"] = "specifier" if isspec else "qualifier"
                        x["from_codes"] = ";".join(codes)
                sink.extend(recs)
    return rsg, qual


# Readings of the full name (DECISOES item 2): a qualifier of the old name
# that points to one of the 2022 candidates of its RSG.
RESOLVERS = [
    # edition, old RSG codes, qualifier(s) (all required, '+'), 2022 target, basis
    ("1998", "PH AL AC LV LX UM CM RG", "Stagnic", "ST",
     "1998 Stagnic = stagnic properties within 50 cm; the 2006 Stagnosols take the former Epistagnic "
     "subunits (2006 p15); rsg_1998_2006 rows to Stagnosols"),
    ("1998", "PH AL AC LV LX UM CM RG", "Epistagnic", "ST", "as Stagnic"),
    # v0.9.501 (Hugo, 2026-12-09, corr follow-up 1): no Stagnic resolver for the
    # Albeluvisols. ISIS: ISRIC named all 3 Stagnic Albeluvisols Retisols in
    # 2022, so the default stays Retisols and Stagnosols stay a candidate.
    ("1998 2006 2007", "AB", "Abruptic+Stagnic", "PL",
     "abrupt textural change and stagnic properties: the 2014 Planosol test (rsg_2007_2014 split row); "
     "Planosols key before Stagnosols"),
    ("1998", "LV AC LX AL AB PZ PL FR PT CM", "Epigleyic", "GL",
     "gleyic properties within 50 cm with a horizon 1998 Gleysols excluded -> 2006 Gleysols "
     "(rsg_1998_2006 rows)"),
    ("2006 2007", "AB", "Epigleyic", "GL", "gleyic layer within 50 cm: rsg_2007_2014 split row to Gleysols"),
    ("1998 2006 2007", "AB", "Umbric", "UM", "umbric horizon: rsg_2007_2014 split row to Umbrisols"),
    ("1998 2006 2007", "AB", "Mollic", "UM", "mollic horizon: rsg_2007_2014 split row to Umbrisols"),
    ("2006 2007", "AL AC LV LX DU GY CL", "Umbric", "UM",
     "umbric or mollic horizon -> Umbrisols, keyed before these groups in 2014 (rsg_2007_2014 rows)"),
    ("2006 2007", "AL AC LV LX DU GY CL", "Mollic", "UM", "as Umbric"),
    ("2006 2007", "CM", "Hortic", "UM", "hortic horizon moved from Cambisols to Umbrisols in 2014 "
                                         "(rsg_2007_2014 row)"),
    ("2014 2015", "LP", "Technolithic", "TC",
     "technic hard material within 25 cm: 2015 Technolithic/Technoleptic Leptosols -> 2022 Technosols "
     "(rsg_2015_2022 row)"),
    ("2014 2015", "LP", "Technoleptic", "TC", "as Technolithic"),
    ("1998 2006 2007 2014 2015", "NT FR PL ST CH KS PH UM DU GY CL AB RT AC LX AL LV CM AR FL RG",
     "Plinthic", "PT",
     "plinthic horizon starting within 100 cm: the 2022 Plinthosols take any such horizon "
     "(rsg_2015_2022 rows, inferred_from_isis for all groups but the Cambisols); Plinthosols key "
     "before the other candidates, and the old group stays a candidate"),
    ("1998 2006 2007 2014 2015", "NT FR PL ST CH KS PH UM DU GY CL AB RT AC LX AL LV CM AR FL RG",
     "Pisoplinthic", "PT", "as Plinthic"),
    ("1998 2006 2007 2014 2015", "NT FR PL ST CH KS PH UM DU GY CL AB RT AC LX AL LV CM AR FL RG",
     "Petroplinthic", "PT", "as Plinthic"),
    ("2015", "CL GY CH", "Lithic", "LP",
     "continuous rock within 10 cm meets the Leptosol test, which no longer excludes calcic, gypsic or "
     "chernic horizons in 2022 (rsg_2015_2022 rows)"),
    ("2015", "CL GY CH", "Hyperskeletic", "LP", "as Lithic (less than 20 percent fine earth to 75 cm)"),
]

ALIASES = [
    # edition, alias as printed, name read, basis
    ("1998", "Aricic", "Aric", "printed in the 1998 Leptosols list (Table 4); item 5"),
    ("1998", "Hypogyspic", "Hypogypsic", "printed in the 1998 Gypsisols list; item 5"),
    ("1998", "Ortihiplinthic", "Orthiplinthic", "1998 misprint in the definitions; item 5"),
    ("1998", "Petroferric", "Petroplinthic", "printed in the 1998 Planosols list; item 5"),
    ("2015", "Oligeoeutric", "Oligoeutric", "2015 misspelling; item 5"),
    ("2015", "Calcifractc", "Calcifractic", "2015 Annex 3 misspelling (p197); item 5"),
    ("2014", "Calcifractc", "Calcifractic", "as 2015"),
    ("1998", "Silic", "Silandic", "1998 list name; the 1998 definitions use Silandic"),
]


def codes_table(tables):
    """Qualifier and RSG codes per edition, with every name a code was given."""
    out = []
    for ed in SOURCES + ["2022"]:
        for kind in ("rsg", "qual"):
            vv = vocab(tables, kind, ed)
            by = {}
            for name, codes in vv.items():
                for c in codes:
                    if c and not c.startswith(".."):
                        by.setdefault(c, set()).add(name)
            for c in sorted(by):
                names = sorted(by[c])
                out.append(dict(edition=ed, level="rsg" if kind == "rsg" else "qualifier", code=c,
                                names=";".join(names), unique="TRUE" if len(names) == 1 else "FALSE"))
    # codes the tables give only in notes (2007 conflicts, DECISOES item 1)
    extra = [("2007", "ng", "Nudiargic"), ("2007", "sow", "Hyposodic"), ("2007", "ha", "Hyperalbic")]
    for ed, c, n in extra:
        hit = [x for x in out if x["edition"] == ed and x["level"] == "qualifier" and x["code"] == c]
        if hit:
            names = sorted(set(hit[0]["names"].split(";")) | {n})
            hit[0].update(names=";".join(names), unique="TRUE" if len(names) == 1 else "FALSE")
        else:
            out.append(dict(edition=ed, level="qualifier", code=c, names=n, unique="TRUE"))
    return out


def main():
    work, outdir = sys.argv[1], sys.argv[2]
    os.makedirs(outdir, exist_ok=True)
    tables, log = clean(work)
    rsg, qual = build_direct(tables)
    steps_cols = ["step"] + COLS + ["inferred", "inferred_from_isis", "flag"]
    for kind, fn in (("rsg", "steps_rsg.csv"), ("qual", "steps_qualifier.csv")):
        rows = []
        for (k, a, b), rr in tables.items():
            if k == kind:
                for r in rr:
                    rows.append(dict(r, step=f"{a}-{b}"))
        write(os.path.join(outdir, fn), rows, steps_cols)
    write(os.path.join(outdir, "direct_rsg.csv"), rsg, DIRECT_COLS)
    write(os.path.join(outdir, "direct_qualifier.csv"), qual,
          DIRECT_COLS[:3] + ["from_codes", "kind"] + DIRECT_COLS[3:])
    write(os.path.join(outdir, "resolvers.csv"),
          [dict(edition=e, from_codes=f, qualifiers=q, to_code=t, basis=b) for (e, f, q, t, b) in RESOLVERS],
          ["edition", "from_codes", "qualifiers", "to_code", "basis"])
    write(os.path.join(outdir, "aliases.csv"),
          [dict(edition=e, alias=a, name=n, basis=b) for (e, a, n, b) in ALIASES],
          ["edition", "alias", "name", "basis"])
    write(os.path.join(outdir, "codes.csv"), codes_table(tables),
          ["edition", "level", "code", "names", "unique"])
    for fn in os.listdir(outdir):
        if fn.endswith(".csv"):
            ascii_check(read(os.path.join(outdir, fn)), fn)
    # summary
    import collections
    print("direct_rsg rows", len(rsg), "direct_qualifier rows", len(qual))
    for ed in SOURCES:
        rr = [x for x in rsg if x["from_edition"] == ed]
        names = set(x["from_name"] for x in rr)
        amb = set(x["from_name"] for x in rr if x["ambiguous"] == "TRUE")
        print(ed, "RSG", len(names), "ambiguous", len(amb),
              "default inferred", sum(1 for x in rr if x["is_default"] == "TRUE" and x["inferred"] == "TRUE"))
        qq = [x for x in qual if x["from_edition"] == ed]
        qn = set(x["from_name"] for x in qq)
        print("   qual", len(qn), "ambiguous", len(set(x["from_name"] for x in qq if x["ambiguous"] == "TRUE")),
              "unresolved default", sum(1 for x in qq if x["is_default"] == "TRUE" and x["unresolved"] == "TRUE"))


if __name__ == "__main__":
    main()
