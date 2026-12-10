# Genetic soil classification of China: code table of GB/T 17296-2009 (soilKey 0.9.507)

These tables hold the code table of the Chinese national standard

> GB/T 17296-2009, 中国土壤分类与代码 (Classification and codes for Chinese
> soil). Standardization Administration of the People's Republic of China
> (SAC) and General Administration of Quality Supervision, Inspection and
> Quarantine (AQSIQ), Beijing. Issued 2009-05-06, in force 2009-11-01.
> Replaces GB/T 17296-2000.

The standard fixes the names and codes of the six levels of the genetic
classification of China (土纲 order, 亚纲 suborder, 土类 great group, 亚类
subgroup, 土属 family, 土种 soil species) for soil survey, statistics and the
exchange of soil information (scope, p. 1). It defines no class: it has no
diagnostic horizon, property, threshold or key. soilKey therefore has no key
for it; `translate_cn_genetic_label()` reads its codes and names. The tables
record facts only (codes, names, pages, the province of first identification
given in the remarks column, the meaning of the family prefixes given there);
no text of the standard is copied. The whole table is shipped because the
standard's declared use is exactly that of a coding table in information
systems (decision of Hugo Rodrigues, 2026-12-09, item 12).

Files are comma separated, UTF-8, with a header row. Logical columns are
`TRUE` / `FALSE`. Pages are the printed page numbers of the standard (PDF page
= printed + 4). Built by `data-raw/cn_genetic_build.py` from the text layer
of the standard (`pdftotext -raw`, NFKC), checked glyph by glyph against an
OCR of the page images.

## gbt17296_2009.csv (Table 1, pp. 2-112; 4207 rows)

| Column | Content |
|---|---|
| `code` | the code: a letter A to M (no I), then 1, 1, 1, 2 and 2 digits for suborder, great group, subgroup, family, species |
| `level` | order, suborder, great_group, subgroup, family, species |
| `parent_code` | the code of the class above |
| `name_zh` | the Chinese name as the standard prints it (corrected as below) |
| `name_en` | English name (none in the standard; see below) |
| `name_en_source` | `working` (orders, suborders, great groups) or `composed` (subgroups) |
| `page` | printed page |
| `not_subdivided` | the code is padded with 0: the class keeps its parent's name (3.3.1) |
| `other_99` | a species code ending in 99, the "other ..." catch-all of its family (3.3.3) |
| `duplicate_code` | C2131122, printed twice on p. 30 for two species |
| `homonym` | the name is used at another level with another code (11 names; the reading sheet counted 13: one of its cases, 硅质黄色赤红壤, is the misprint A1221499, read as its catch-all, and the zero-padded copies of classes not subdivided are not homonyms) |
| `glyph_corrected` | the name was corrected from the page image (see below) |
| `misprint` | A1221499, printed without 其他 (p. 6), read as 其他硅质黄色赤红壤 |
| `uncertain` | A1351414 鳑皮土: first glyph read from the image, uncertain |
| `remark_zh` | the remarks column (province of first identification, or what a family prefix means) |
| `note` | soilKey's note on the row |

Glyph corrections (item 9): the embedded font maps a few rare characters
wrongly in the text layer. The page images give 塿 (not 觩) in the subgroup
C215 and its families and species, 菴 in B2111428, 滃 in L1142213, 湴 in
L1142218, and 墡 for a glyph the text layer leaves unmapped in 20 names.
Two species lost their first glyph in the text layer (C3141111 墡灰黑土;
G1101212 墹绵砂土, confirmed by its 2000 name 土间绵砂土 in Annex A Table
A.12). A1351414 鳑皮土 stays uncertain: the image shows a fish radical, an OCR
reads 螃, and the index of the standard uses the same font.

English names (item 6): the standard has none. The 102 names of orders,
suborders and great groups are working translations as used in the English
literature on the Second National Soil Survey, to be replaced by those of a
published source (Shi et al. 2010; Krasilnikov et al. 2009) when one is in
hand. 203 of the 229 subgroups are composed from their modifier and the
great group (典型 Typic, 盐化 Salinized, 潜育 Gleyed, ... 性土 Weakly developed);
the other 26 are not a modifier plus the great-group name and have none:
they get no hand translation until a published source gives one (decision
of 2026-12-09, follow-up a).
Families and soil species are local vernacular names and keep the Chinese.

## gbt17296_2000_to_2009.csv (Annex A, pp. 113-123; 370 rows)

| Column | Content |
|---|---|
| `table` | A.1 to A.12 |
| `change` | `new_in_2009` (A.1-A.3), `deleted_in_2009` (A.4, A.5), `code_cancelled` (A.6, A.7: the class is subdivided in 2009), `moved_great_group` (A.8), `moved_subgroup` (A.9), `moved_family` (A.10), `renamed` (A.11, A.12) |
| `level` | subgroup, family or species |
| `code_2000`, `name_2000` | the class in GB/T 17296-2000 |
| `code_2009`, `name_2009` | the class in GB/T 17296-2009 |
| `remark` | duplicate code named by Table A.5; differences with Table 1 |
| `page` | printed page |

Counts as Annex A states them: 2 subgroups, 64 families and 130 species new;
7 families and 2 species deleted; 13 family and 18 species codes cancelled;
2 species moved to another great group, 12 to another subgroup, 18 to another
family; 4 families and 98 species renamed.

## greatgroup_correspondence.csv (60 rows)

One row per great group, with the columns `wrb2022_candidates`,
`wrb2022_default`, `cst2001_candidates`, `cst2001_default`, `basis`
(`published`, `inferred` or `measured`) and `source`. The candidate columns
are **empty** and `source` is `none yet`: the standard has no correlation
annex, the CST 2001 book correlates its own orders only, and the published
sources (Shi et al. 2010, Geoderma 155: 344-350, for WRB; a cross-reference
table for CST) are not in hand. No candidate is guessed (decision of
2026-12-09, item 4).

## variants.csv

The explicit list of spelling variants (item 8): `char` (traditional
characters of the characters used in the table), `char_alt` (沙 for 砂),
`suffix` (the word 土属 after a family name), `name` (a whole name written
otherwise). A label read through one is flagged `variant`.

## name_hints.csv

Words of a subgroup name and the property they name, with the WRB 2022
qualifier that would show it (item 2). A hint is inferred from the name; it
is not a correspondence.

## second_survey_aliases.csv (49 rows)

Old names of the Second National Soil Survey (county soil maps and soil
monographs) and the GB/T 17296-2009 names they stand for, from Tables 1 to 5
of the Third National Soil Survey's norm for calibrating soil-type names:

> 第三次全国土壤普查土壤类型名称校准技术规范（修订版） (Technical specification
> for the calibration of soil type names of the Third National Soil Survey,
> revised edition). In: 第三次全国土壤普查技术规程规范, pp. 24-65 (Tables 1-5,
> pp. 27-30). 2023.

The norm calls these tables partial examples (部分样例), so the list is not
complete. Columns: `alias` (the old name as the norm prints it; 黏磐黄棕壤 also
written with 粘), `alias_level` (its level in the old classification),
`target_names` and `target_codes` (the GB class, ";" between the candidates
of a conditional alias), `conditional` (the target depends on the profile or
the region: no default), `condition` (the norm's condition, paraphrased),
`table`, `page`. 菜园土 has no target: the norm assigns it to its parent soil
from the profile. Old names that are themselves GB names are left to the GB
table: 冲积土, 塿土, the 黑色, 红色 and 棕色石灰土, 盐土 (suborder K1), 盐碱土
(order K), the ××性土 subgroups, and 灰化土, which the norm reads as 暗棕壤 in
the north-east but which is the great group B42 of the standard. 河淤土 is
both a Second Survey name (Table 1: 冲积土) and the 2000 name of the paddy
species L1111114: both are returned.

**The Third Survey's own classification.** The Third National Soil Survey
(from 2022) maps with its provisional system, 第三次全国土壤普查暂行土壤分类系统
（试行）, which the norm quotes only in excerpts and which is not in hand. Its
orders, suborders, great groups and subgroups are those of GB/T 17296-2009
(12, 30, 60 and 229; norm 2.1.1, 4.2.1, 4.3.1); its families and soil species
may include names that are not in the GB table, and such a label is reported
as not in GB/T 17296-2009, not as an error. A county subgroup the norm could
not match keeps its old name, a new subgroup carrying the old name in
brackets (4.3.1).

**Counts.** The norm (5.1, p. 30) says the standard publishes 638 families
and 3244 soil species; Table 1 as printed and parsed here has 639 families
(41 of them zero-padded copies of classes not subdivided) and 3237 soil
species (629 of them "其他" catch-alls; C2131122 printed twice). The
difference is the norm's way of counting; the reader follows the table as
printed.

## Finding on a dataset (not on the standard)

The Guangxi soil-species database (Science Data Bank,
doi:10.11922/sciencedb.385; not shipped), measured on 2026-12-09, gives its
own GB/T 17296-2009 subgroup codes. Three disagree with the standard: 滨海潮滩盐土
is coded K122 (the standard: K123; K122 is 滨海沼泽盐土), 积钙红粘土 G123 (the
standard: G122), and 石灰性潮土, a provincial subgroup not in the standard,
H217 (H217 is 灌淤潮土). The reader follows the standard; a dataset's codes
are checked against it, not taken as a second source.
