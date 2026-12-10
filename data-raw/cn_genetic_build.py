# Build inst/extdata/cn_genetic/ from the code table of GB/T 17296-2009
# (soilKey 0.9.507).
#
# v0.9.507 (Hugo, 2026-12-09, cn_genetic items 3, 5, 6, 7, 9, 12): the
# standard is read from its PDF text layer (pdftotext -raw, NFKC); the code
# table (Table 1, pp. 2-112) was parsed to codes.csv with the glyph checks of
# glyph_check.txt (the parsing notes are kept outside the repository, in
# ~/soilKey-work/novos_sistemas/leituras/cn_genetic/). This script takes that
# table and the text layer of Annex A (pp. 113-123) and writes:
#   gbt17296_2009.csv               the six levels, 4207 rows
#   gbt17296_2000_to_2009.csv       Annex A, Tables A.1 to A.12
#   greatgroup_correspondence.csv   60 great groups, WRB 2022 / CST 2001
#                                   candidates empty until a source is in hand
#
# Usage: python3 data-raw/cn_genetic_build.py CODES_CSV RAW_TXT OUT_DIR

import csv
import re
import sys
import unicodedata

codes_csv, raw_txt, out_dir = sys.argv[1:4]

# --------------------------------------------------------------------------
# English names (item 6, option b). The standard gives none. Orders,
# suborders and great groups: working translations as used in the English
# literature on the Second National Soil Survey; to be replaced by those of
# a published source (Shi et al. 2010; Krasilnikov et al. 2009) when in hand.
# Subgroups: composed from the modifier and the great group.
# --------------------------------------------------------------------------
EN = {
    "A": "Ferralitic soils", "B": "Leached soils", "C": "Semi-leached soils",
    "D": "Calcic-layer soils", "E": "Arid soils", "F": "Desert soils",
    "G": "Primitive soils", "H": "Semi-hydromorphic soils",
    "J": "Hydromorphic soils", "K": "Saline and sodic soils",
    "L": "Anthropogenic soils", "M": "Alpine soils",
    "A1": "Humid-hot ferralitic soils", "A2": "Humid-warm ferralitic soils",
    "B1": "Humid-warm leached soils", "B2": "Humid warm-temperate leached soils",
    "B3": "Humid-temperate leached soils", "B4": "Humid cold-temperate leached soils",
    "C1": "Semi-humid hot semi-leached soils",
    "C2": "Semi-humid warm-temperate semi-leached soils",
    "C3": "Semi-humid temperate semi-leached soils",
    "D1": "Semi-humid temperate calcic-layer soils",
    "D2": "Semi-arid temperate calcic-layer soils",
    "D3": "Semi-arid warm-temperate calcic-layer soils",
    "E1": "Arid temperate arid soils", "E2": "Arid warm-temperate arid soils",
    "F1": "Arid temperate desert soils", "F2": "Arid warm-temperate desert soils",
    "G1": "Earthy primitive soils", "G2": "Stony primitive soils",
    "H1": "Dark semi-hydromorphic soils", "H2": "Light semi-hydromorphic soils",
    "J1": "Mineral hydromorphic soils", "J2": "Organic hydromorphic soils",
    "K1": "Saline soils", "K2": "Sodic soils",
    "L1": "Anthropogenic hydromorphic soils", "L2": "Irrigated-cultivated soils",
    "M1": "Humid frigid alpine soils", "M2": "Semi-humid frigid alpine soils",
    "M3": "Arid frigid alpine soils", "M4": "Frigid-frozen alpine soils",
    "A11": "Latosols", "A12": "Lateritic red earths", "A13": "Red earths",
    "A21": "Yellow earths", "B11": "Yellow-brown earths",
    "B12": "Yellow-cinnamon soils", "B21": "Brown earths",
    "B31": "Dark brown earths", "B32": "Bleached Baijiang soils",
    "B41": "Brown coniferous forest soils", "B42": "Podzolic soils",
    "C11": "Dry red soils", "C21": "Cinnamon soils", "C31": "Grey-cinnamon soils",
    "C32": "Black soils", "C33": "Grey forest soils", "D11": "Chernozems",
    "D21": "Chestnut soils", "D31": "Chestnut-cinnamon soils",
    "D32": "Dark loessial soils", "E11": "Brown calcic soils",
    "E21": "Sierozems", "F11": "Grey desert soils",
    "F12": "Grey-brown desert soils", "F21": "Brown desert soils",
    "G11": "Loessial soils", "G12": "Red clay soils", "G13": "New alluvial soils",
    "G14": "Takyr soils", "G15": "Aeolian sandy soils", "G21": "Limestone soils",
    "G22": "Volcanic soils", "G23": "Purple soils",
    "G24": "Phospho-calcic soils", "G25": "Skeletal soils", "G26": "Lithosols",
    "H11": "Meadow soils", "H21": "Fluvo-aquic soils",
    "H22": "Shajiang black soils", "H23": "Forest-shrub meadow soils",
    "H24": "Mountain meadow soils", "J11": "Bog soils", "J21": "Peat soils",
    "K11": "Meadow solonchaks", "K12": "Coastal solonchaks",
    "K13": "Acid sulphate soils", "K14": "Desert solonchaks",
    "K15": "Frigid plateau solonchaks", "K20": "Solonetzes",
    "L11": "Paddy soils", "L21": "Irrigation-silted soils",
    "L22": "Irrigated desert soils", "M11": "Felty soils",
    "M12": "Dark felty soils", "M21": "Frigid calcic soils",
    "M22": "Cold calcic soils", "M23": "Cold brown calcic soils",
    "M31": "Frigid desert soils", "M32": "Cold desert soils",
    "M41": "Frigid frozen soils",
}

# Subgroup modifiers: the words in front of the great-group name.
MOD = {
    "典型": "Typic", "黄色": "Yellow", "暗": "Dark", "淡": "Light",
    "漂洗": "Bleached", "表潜": "Surface-gleyed", "粘盘": "Claypan",
    "白浆化": "Albic", "潮": "Aquic", "草甸": "Meadow", "潜育": "Gleyed",
    "灰化": "Podzolized", "石灰性": "Calcareous", "淋溶": "Leached",
    "盐化": "Salinized", "碱化": "Alkalized", "粘化": "Argillic",
    "积钙": "Calcium-accumulated", "复盐基": "Base-resaturated",
    "钙质": "Calcaric", "石膏": "Gypsic", "石膏盐盘": "Gypsic salt-pan",
    "灌耕": "Irrigated-cultivated", "荒漠": "Desert", "草原": "Steppe",
    "滨海": "Coastal", "红色": "Red", "黑色": "Black", "棕色": "Brown",
    "基性岩": "Basic-rock", "酸性": "Acid", "中性": "Neutral",
    "硬盘": "Hardpan", "盐渍": "Saline", "硅质岩": "Siliceous-rock",
    "含盐": "Salt-bearing", "脱潮": "Dehydrated aquic", "湿": "Wet",
    "灌淤": "Irrigation-silted", "腐泥": "Mucky", "泥炭": "Peaty",
    "低位": "Low-moor", "中位": "Mid-moor", "高位": "High-moor",
    "结壳": "Crusted", "沼泽": "Swampy", "残余": "Residual",
    "表锈": "Surface-rusty", "灰": "Grey", "薄": "Thin", "棕": "Brown",
    "淋淀": "Leached-illuvial", "潴育": "Waterloggogenic",
    "淹育": "Submergenic", "渗育": "Percogenic", "脱潜": "Degleyed",
    "咸酸": "Acid sulphate", "龟裂": "Takyric",
}

# Item 9: misprint and glyphs (pages printed).
MISPRINT = {"A1221499": ("其他硅质黄色赤红壤",
                         "printed without 其他 (p. 6); read as the catch-all of family A12214")}
UNCERTAIN = {"A1351414": "first glyph unmapped in the text layer; the image shows a fish radical "
                         "(鳑), Vision OCR gives 螃; uncertain until a second source"}
SHAN = "墡"  # the glyph the text layer leaves unmapped ("?"), read from the page images


def printed(pdf_page):
    return str(int(pdf_page) - 4)


def code_level(code):
    return {1: "order", 2: "suborder", 3: "great_group", 4: "subgroup",
            6: "family", 8: "species"}[len(code)]


def parent_of(code):
    return {1: "", 2: code[:1], 3: code[:2], 4: code[:3], 6: code[:4], 8: code[:6]}[len(code)]


def padded(code):
    n = len(code)
    if n in (3, 4):
        return code[-1] == "0"
    if n in (6, 8):
        return code[-2:] == "00"
    return False


rows = list(csv.DictReader(open(codes_csv, encoding="utf-8")))
out = []
for r in rows:
    code, name = r["code"], r["name_zh"]
    flags, notes = [], []
    gc = r["glyph_check"].strip()
    if "?" in name:
        name = name.replace("?", SHAN)
        flags.append("glyph_corrected")
        notes.append("a glyph unmapped in the text layer read from the page image as %s" % SHAN)
    if gc:
        if code in UNCERTAIN:
            flags.append("uncertain")
            notes.append(UNCERTAIN[code])
        else:
            flags.append("glyph_corrected")
            g = gc.replace("觩", "塿").replace("?", SHAN)
            notes.append(g.replace("corrected from page image", "corrected from the page image")
                         .replace("Vision OCR", "read from the page image (Vision OCR)"))
    if code in MISPRINT:
        name = MISPRINT[code][0]
        flags.append("misprint")
        notes.append(MISPRINT[code][1])
    if padded(code):
        flags.append("not_subdivided")
    if len(code) == 8 and code.endswith("99"):
        flags.append("other_99")
    out.append(dict(code=code, level=r["level"], parent_code=parent_of(code), name_zh=name,
                    remark_zh=r["note_zh"].replace("\n", " "), page=printed(r["pdf_page"]),
                    flags=flags, notes=notes))

# The G1101212 glyph (墹, 土 + 间) is confirmed by Annex A Table A.12, whose
# 2000 name is 土间绵砂土 (p. 121).
for o in out:
    if o["code"] == "G1101212":
        o["notes"].append("Annex A Table A.12 gives the 2000 name 土间绵砂土 (p. 121), which supports 墹")

# duplicate code (C2131122, p. 30) and cross-level homonyms (item 5)
from collections import Counter, defaultdict
cc = Counter(o["code"] for o in out)
for o in out:
    if cc[o["code"]] > 1:
        o["flags"].append("duplicate_code")
        o["notes"].append("code printed twice in the standard (p. %s)" % o["page"])
byname = defaultdict(set)
for o in out:
    if "not_subdivided" not in o["flags"]:
        byname[o["name_zh"]].add(o["code"])
for o in out:
    if "not_subdivided" not in o["flags"] and len(byname[o["name_zh"]]) > 1:
        others = sorted(byname[o["name_zh"]] - {o["code"]})
        o["flags"].append("homonym")
        o["notes"].append("same name at %s" % ", ".join(others))

# English names
PROPER = ("Latosols", "Chernozems", "Sierozems", "Lithosols", "Solonetzes", "Baijiang", "Takyr",
          "Shajiang")


def low(x):
    w = x.split()
    return " ".join(t if t in PROPER else t.lower() for t in w)


name_of = {o["code"]: o["name_zh"] for o in out}
for o in out:
    c = o["code"]
    o["name_en"], o["name_en_source"] = "", ""
    if c in EN:
        o["name_en"], o["name_en_source"] = EN[c], "working"
    elif o["level"] == "subgroup":
        gg = c[:3]
        ggn, gge = name_of[gg], EN.get(gg, "")
        nm = o["name_zh"]
        if padded(c) and nm == ggn:
            o["name_en"], o["name_en_source"] = gge, "composed"
        elif nm.endswith(ggn) and nm[:-len(ggn)] in MOD:
            o["name_en"] = MOD[nm[:-len(ggn)]] + " " + low(gge)
            o["name_en_source"] = "composed"
        elif nm == ggn + "性土":
            o["name_en"] = "Weakly developed " + low(gge)
            o["name_en_source"] = "composed"

cols = ["code", "level", "parent_code", "name_zh", "name_en", "name_en_source", "page",
        "not_subdivided", "other_99", "duplicate_code", "homonym", "glyph_corrected",
        "misprint", "uncertain", "remark_zh", "note"]
with open("%s/gbt17296_2009.csv" % out_dir, "w", encoding="utf-8", newline="") as f:
    w = csv.writer(f, lineterminator="\n")
    w.writerow(cols)
    for o in out:
        fl = o["flags"]
        w.writerow([o["code"], o["level"], o["parent_code"], o["name_zh"], o["name_en"],
                    o["name_en_source"], o["page"]] +
                   ["TRUE" if k in fl else "FALSE" for k in
                    ("not_subdivided", "other_99", "duplicate_code", "homonym",
                     "glyph_corrected", "misprint", "uncertain")] +
                   [o["remark_zh"], "; ".join(o["notes"])])

# --------------------------------------------------------------------------
# Annex A (pp. 113-123)
# --------------------------------------------------------------------------
lines = open(raw_txt, encoding="utf-8").read().split("\n")
start = next(i for i, l in enumerate(lines) if "资料性附录" in l and i > 1000)
end = next(i for i, l in enumerate(lines) if i > start and "附 录 犅" in l)
CHANGE = {1: "new_in_2009", 2: "new_in_2009", 3: "new_in_2009", 4: "deleted_in_2009",
          5: "deleted_in_2009", 6: "code_cancelled", 7: "code_cancelled",
          8: "moved_great_group", 9: "moved_subgroup", 10: "moved_family",
          11: "renamed", 12: "renamed"}
LEVEL = {1: "subgroup", 2: "family", 3: "species", 4: "family", 5: "species",
         6: "family", 7: "species", 8: "species", 9: "species", 10: "species",
         11: "family", 12: "species"}
CODE = r"([A-M](?: \d)+)"


def fix(name):
    return name.replace("觩", "塿").replace("?", SHAN)


def cod(s):
    return s.replace(" ", "")


page, table, ann = 112, None, []
for l in lines[start - 3:end]:
    raw = l
    l = unicodedata.normalize("NFKC", l).strip()
    m = re.match(r"^(\d) (\d) (\d)$", l)
    if m:  # the page number, printed reversed at the foot of the page
        page = int(m.group(3) + m.group(2) + m.group(1)) + 1
        continue
    m = re.search(r"表 犃\. ?(\d(?: \d)?)", l)
    if m:
        table = int(m.group(1).replace(" ", ""))
        continue
    if table is None or l.startswith("序号") or l.startswith("代码") or l.startswith("土种代码") \
            or l.startswith("土属代码") or l.startswith("G B"):
        continue
    if table in (1, 2, 3, 4, 5, 6, 7):
        m = re.match(r"^[\d ]+? " + CODE + r" (\S+)(?: (.*))?$", l)
        if not m:
            continue
        c, nm, rem = cod(m.group(1)), fix(m.group(2)), (m.group(3) or "")
        rec = dict(table="A.%d" % table, change=CHANGE[table], level=LEVEL[table],
                   code_2000="", name_2000="", code_2009="", name_2009="", remark="", page=page)
        if table <= 3:
            rec.update(code_2009=c, name_2009=nm)
            if table == 3:
                rec["remark"] = "province: " + rem if rem else ""
        else:
            rec.update(code_2000=c, name_2000=nm)
            mm = re.match(r"^与 " + CODE + r"重复$", rem.strip())
            if mm:
                rec["remark"] = "duplicate of %s" % cod(mm.group(1))
            elif table in (6, 7):
                rec["remark"] = "code cancelled: the class is subdivided in 2009"
        ann.append(rec)
    elif table in (8, 9, 10):
        m = re.match(r"^(?:([\d ]+) )?(?:(土类|亚类|土属|土种) )?" + CODE + r" (\S+) " + CODE + r" (\S+)$", l)
        if not m or not m.group(1):
            continue
        ann.append(dict(table="A.%d" % table, change=CHANGE[table], level="species",
                        code_2000=cod(m.group(3)), name_2000=fix(m.group(4)),
                        code_2009=cod(m.group(5)), name_2009=fix(m.group(6)), remark="", page=page))
    elif table in (11, 12):
        m = re.match(r"^" + CODE + r" (\S+) (\S+)$", l)
        if not m:
            continue
        c = cod(m.group(1))
        ann.append(dict(table="A.%d" % table, change=CHANGE[table], level=LEVEL[table],
                        code_2000=c, name_2000=fix(m.group(3)), code_2009=c,
                        name_2009=fix(m.group(2)), remark="", page=page))

# 2009 names as the 2009 table has them (glyphs lost in the Annex text layer)
names09 = defaultdict(list)
for o in out:
    names09[o["code"]].append(o["name_zh"])
for a in ann:
    c = a["code_2009"]
    if c and c in names09 and a["name_2009"] not in names09[c]:
        if len(names09[c]) == 1:
            a["remark"] = "; ".join(x for x in [a["remark"], "2009 name as Table 1 prints it (Annex A text layer: %s)" % a["name_2009"]] if x)
            a["name_2009"] = names09[c][0]
        else:
            a["remark"] = "; ".join(x for x in [a["remark"], "Table 1 has %s under this code" % " / ".join(names09[c])] if x)

cols = ["table", "change", "level", "code_2000", "name_2000", "code_2009", "name_2009", "remark", "page"]
with open("%s/gbt17296_2000_to_2009.csv" % out_dir, "w", encoding="utf-8", newline="") as f:
    w = csv.writer(f, lineterminator="\n")
    w.writerow(cols)
    for a in ann:
        w.writerow([a[k] for k in cols])

# --------------------------------------------------------------------------
# Great-group correspondence (items 2, 4): rows for the 60 great groups, the
# candidate columns empty until a published source is in hand.
# --------------------------------------------------------------------------
cols = ["code", "name_zh", "name_en", "wrb2022_candidates", "wrb2022_default",
        "cst2001_candidates", "cst2001_default", "basis", "source"]
with open("%s/greatgroup_correspondence.csv" % out_dir, "w", encoding="utf-8", newline="") as f:
    w = csv.writer(f, lineterminator="\n")
    w.writerow(cols)
    for o in out:
        if o["level"] == "great_group":
            w.writerow([o["code"], o["name_zh"], o["name_en"], "", "", "", "", "", "none yet"])

from collections import Counter as C2
print(len(out), "rows;", C2(a["table"] for a in ann))

# --------------------------------------------------------------------------
# Spelling variants (item 8, option a): an explicit list, every use flagged.
#   char  a traditional character and its simplified form (only characters
#         that occur in the names of the 2009 table);
#   name  a whole name written otherwise.
# --------------------------------------------------------------------------
TRAD = ("黃黄 紅红 質质 鈣钙 鹽盐 鹼碱 磚砖 鐵铁 鋁铝 濕湿 熱热 溫温 乾干 凍冻 層层 積积 "
        "潛潜 脫脱 塗涂 淺浅 滲渗 漬渍 鏽锈 銹锈 漿浆 綿绵 壚垆 澱淀 衝冲 沖冲 雜杂 類类 "
        "針针 葉叶 氈毡 風风 龜龟 礫砾 鎂镁 蘇苏 腳脚 頭头 鴨鸭 雞鸡 馬马 鱔鳝 烏乌 爛烂 "
        "鹵卤 黏粘 輕轻 細细 鬆松 緊紧 結结 殼壳 盤盘 膠胶 糞粪 窪洼 兩两 鹹咸 墾垦 魚鱼 "
        "蘆芦 龍龙 鳳凤 東东 陽阳 縣县 華华 雲云 寧宁 陝陕 漢汉 錦锦 嶺岭 長长 豐丰 楊杨 "
        "劉刘 鎮镇 橋桥 雙双 網网 紋纹 帶带 園园 臺台 壩坝 溝沟 灘滩 濱滨 澤泽 復复 殘残 "
        "動动 蝕蚀 鋅锌 汙污 銅铜 礦矿 機机 實实 剝剥 純纯 灣湾 島岛 廟庙 塊块 鹼碱").split()
allchars = set("".join(o["name_zh"] for o in out))
NAMES = [
    ("石灰土", "石灰(岩)土", "the great group G21 written without (岩) (sheet item 8)"),
    ("石灰岩土", "石灰(岩)土", "the great group G21 written without brackets (sheet item 8)"),
]
with open("%s/variants.csv" % out_dir, "w", encoding="utf-8", newline="") as f:
    w = csv.writer(f, lineterminator="\n")
    w.writerow(["kind", "written", "read_as", "basis"])
    for p in dict.fromkeys(TRAD):
        if p[1] in allchars and p[0] != p[1]:
            w.writerow(["char", p[0], p[1], "traditional character"])
    # measured on the Guangxi soil-species database (Tier 2 of labels.md,
    # 2026-12-09): 沙 written for the 砂 of the standard, and family names
    # with the word 土属 ("family") after them
    w.writerow(["char_alt", "沙", "砂", "沙 written for 砂 (Guangxi soil-species database, measured 2026-12-09)"])
    w.writerow(["suffix", "土属", "", "the word 土属 (family) after a family name (Guangxi soil-species database, measured 2026-12-09)"])
    w.writerow(["name", "硅质粗骨土", "硅质岩粗骨土", "the subgroup G254 written without 岩 (Guangxi soil-species database, measured 2026-12-09)"])
    for a, b, basis in NAMES:
        w.writerow(["name", a, b, basis])

# --------------------------------------------------------------------------
# Hints from the subgroup name (item 2): a word of the subgroup name and the
# property it names, with the WRB 2022 qualifier that would show it. Never a
# correspondence: flagged "inferred from the name".
# --------------------------------------------------------------------------
HINTS = [
    ("盐化", "salinity", "Salic"), ("盐渍", "salinity", "Salic"),
    ("含盐", "salinity", "Salic"), ("碱化", "sodicity", "Sodic"),
    ("潜育", "gleying (reducing conditions)", "Gleyic"),
    ("表潜", "surface gleying (stagnant water)", "Stagnic"),
    ("石灰性", "carbonates", "Calcaric"), ("钙质", "carbonates", "Calcaric"),
    ("白浆", "bleached horizon", "Albic"), ("漂洗", "bleached horizon", "Albic"),
    ("灰化", "podzolization", "Spodic"), ("粘盘", "clay pan", "Abruptic"),
    ("石膏", "gypsum", "Gypsic"), ("泥炭", "peat", "Histic"),
    ("咸酸", "acid sulphate", "Thionic"), ("酸性硫酸盐", "acid sulphate", "Thionic"),
    ("水稻土", "paddy use", "Hydragric"), ("灌淤", "irrigation deposits", "Irragric"),
    ("灌耕", "irrigated cultivation", "Irragric"), ("淋溶", "leached carbonates", ""),
    ("草甸", "groundwater influence", ""),
]
with open("%s/name_hints.csv" % out_dir, "w", encoding="utf-8", newline="") as f:
    w = csv.writer(f, lineterminator="\n")
    w.writerow(["word", "property", "wrb2022_qualifier"])
    for h in HINTS:
        w.writerow(h)

# --------------------------------------------------------------------------
# Second Survey names -> GB/T 17296-2009 (v0.9.507, Hugo, 2026-12-09,
# addendum): the aliases of Tables 1 to 5 of the Third National Soil
# Survey's norm for calibrating soil-type names (第三次全国土壤普查土壤类型名称
# 校准技术规范（修订版）, in 第三次全国土壤普查技术规程规范, pp. 27-30), which
# the norm itself calls partial examples. targets: GB names, ";" between the
# candidates of a conditional alias (no default); empty: assigned by profile.
# Names that are themselves GB names (冲积土, 塿土, the three 石灰土 subgroups,
# 盐土, 盐碱土, 灰化土, the ××性土 subgroups) are left to the GB table; 灰化土 is
# noted in the README.
# --------------------------------------------------------------------------
ALIASES = [
    # table, page, old name, old level, targets, conditional, condition
    (1, 27, "黏磐黄棕壤", "subgroup", "黄褐土", False, "on Xiashu loess, B base saturation over 80 %; subgroup 粘盘黄褐土 (B122)"),
    (1, 27, "粘磐黄棕壤", "subgroup", "黄褐土", False, "as 黏磐黄棕壤"),
    (1, 27, "侵蚀型红壤", "subgroup", "红壤性土;石质土;粗骨土", True, "A-(B)-C: the ××性土 subgroup; A-R with topsoil under 10 cm: 石质土; gravel over 50 %: 粗骨土"),
    (1, 27, "粗骨性红壤", "subgroup", "红壤性土;石质土;粗骨土", True, "as 侵蚀型红壤"),
    (1, 27, "粗骨性黄壤", "subgroup", "黄壤性土;石质土;粗骨土", True, "as 侵蚀型红壤"),
    (1, 27, "河淤土", "subgroup", "冲积土", False, "Heilongjiang: great group 新积土, subgroup 冲积土"),
    (1, 27, "层状草甸土", "subgroup", "冲积土", False, "Heilongjiang: great group 新积土, subgroup 冲积土"),
    (1, 27, "泛滥地草甸土", "subgroup", "冲积土", False, "Heilongjiang: great group 新积土, subgroup 冲积土"),
    (1, 27, "生草草甸土", "subgroup", "冲积土", False, "Heilongjiang: great group 新积土, subgroup 冲积土"),
    (2, 28, "基性岩土", "great_group", "基性岩火山灰土", False, "Jiangsu: subgroup of 火山灰土"),
    (2, 28, "山地棕壤", "great_group", "棕壤", False, "subgroup from the profile (典型棕壤, 棕壤性土 ...)"),
    (2, 28, "山地黄棕壤", "great_group", "黄棕壤", False, "subgroup from the profile"),
    (2, 28, "山地褐土", "great_group", "褐土", False, "subgroup from the profile"),
    (3, 28, "岩性土", "great_group", "紫色土;石灰(岩)土", True, "on purple rocks: 紫色土; on limestone: 石灰(岩)土"),
    (3, 28, "菜园土", "great_group", "", True, "the parent soil, from the profile and the surrounding soils (潮土, 红壤 ...)"),
    (3, 28, "红土", "great_group", "红粘土", False, "Shaanxi, Gansu: Tertiary red clay under eroded loess"),
    (3, 28, "黄土", "great_group", "黄绵土", False, "Shaanxi, Inner Mongolia: loess without marked development"),
    (4, 29, "灰棕壤", "great_group", "暗棕壤", False, ""),
    (4, 29, "山地灰化土", "great_group", "暗棕壤", False, ""),
    (4, 29, "山地生草灰化土", "great_group", "暗棕壤", False, ""),
    (4, 29, "棕色森林土", "great_group", "暗棕壤", False, ""),
    (4, 29, "暗棕色森林土", "great_group", "暗棕壤", False, ""),
    (4, 29, "浅色草甸土", "great_group", "潮土", False, "Shanxi, Hebei, Liaoning"),
    (4, 29, "高山草甸土", "great_group", "草毡土", False, ""),
    (4, 29, "亚高山草甸土", "great_group", "黑毡土", False, ""),
    (4, 29, "高山草原土", "great_group", "寒钙土", False, ""),
    (4, 29, "亚高山草原土", "great_group", "冷钙土", False, ""),
    (5, 29, "草甸土型水稻土", "subgroup", "水稻土", False, "subgroup by water regime, from the profile"),
    (5, 29, "黑土型水稻土", "subgroup", "水稻土", False, "subgroup by water regime, from the profile"),
    (5, 29, "白浆土型水稻土", "subgroup", "水稻土", False, "subgroup by water regime, from the profile"),
    (5, 29, "红壤性水稻土", "subgroup", "水稻土", False, "subgroup by water regime, from the profile"),
    (5, 29, "紫色土型水稻土", "subgroup", "水稻土", False, "subgroup by water regime, from the profile"),
    (5, 29, "冲积性水稻土", "subgroup", "水稻土", False, "subgroup by water regime, from the profile"),
    (5, 29, "黄壤性水稻土", "subgroup", "水稻土", False, "subgroup by water regime, from the profile"),
    (5, 29, "石灰土性水稻土", "subgroup", "水稻土", False, "subgroup by water regime, from the profile"),
    (5, 29, "幼年水稻土", "subgroup", "水稻土", False, "subgroup by water regime, from the profile"),
    (5, 30, "生草棕壤", "subgroup", "典型棕壤", False, ""),
    (5, 30, "草甸棕壤", "subgroup", "潮棕壤", False, ""),
    (5, 30, "草甸褐土", "subgroup", "潮褐土", False, ""),
    (5, 30, "褐土化潮土", "subgroup", "脱潮土", False, ""),
    (5, 30, "褐潮土", "subgroup", "脱潮土", False, ""),
    (5, 30, "淡褐土", "subgroup", "石灰性褐土", False, "calcareous throughout (Shanxi)"),
    (5, 30, "碳酸盐褐土", "subgroup", "石灰性褐土", False, "calcareous throughout (Shanxi)"),
    (5, 30, "沼泽化潮土", "subgroup", "湿潮土", False, ""),
    (5, 30, "黄潮土", "subgroup", "典型潮土", False, "loessial alluvium"),
    (5, 30, "准灰棕壤", "subgroup", "暗棕壤性土", False, ""),
    (5, 30, "脱沼泽草甸土", "subgroup", "潜育草甸土", False, ""),
    (5, 30, "灰草甸土", "subgroup", "石灰性草甸土", False, ""),
    (5, 30, "灰色草甸土", "subgroup", "石灰性草甸土", False, ""),
]
upper = {}
for o in out:
    if o["level"] in ("great_group", "subgroup") and "not_subdivided" not in o["flags"]:
        upper.setdefault(o["name_zh"], o["code"])
with open("%s/second_survey_aliases.csv" % out_dir, "w", encoding="utf-8", newline="") as f:
    w = csv.writer(f, lineterminator="\n")
    w.writerow(["alias", "alias_level", "target_names", "target_codes", "conditional",
                "condition", "table", "page"])
    for tb, pg, a, lv, tg, cond, note in ALIASES:
        assert a not in name_of.values(), a
        names = [x for x in tg.split(";") if x]
        codes = [upper[x] for x in names]
        w.writerow([a, lv, ";".join(names), ";".join(codes), "TRUE" if cond else "FALSE",
                    note, str(tb), str(pg)])
print(len(ALIASES), "aliases")
