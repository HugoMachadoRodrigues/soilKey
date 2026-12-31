# Changelog

## soilKey 0.9.530

- [`classify_sibcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs.md):
  a clay activity exactly on a printed limit (8, 17, 20, 27 or 40
  cmolc/kg of clay) is read as on it, as 0.9.529 did for the textural
  ratio. A CEC of 18.9 cmolc/kg with 70 % clay is an activity of 27,
  high; it was read as low, because the quotient is stored just
  below 27. This holds for the argila de atividade alta and baixa, the
  caráter luvissólico, the latossólico of the Cambissolos and the
  activity classes of the family. The B latossólico already read its 17
  this way. No name of the 2381 profiles of the FEBR changes.

## soilKey 0.9.529

- [`classify_sibcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs.md):
  the B/A textural ratio exactly on a printed limit (1.4, 1.5, 1.7, 1.8)
  is read as on it, as 0.9.528 did for the French and Czech keys. 30.6 %
  clay over 18 % is a ratio of 1.7, not over 1.7, so it does not
  identify a B textural by itself, and a B nítico may have a ratio of
  1.5. The same holds for the 20 percentage points of the mudança
  textural abrupta. No name of the 2381 profiles of the FEBR changes.

- `make_ka5_example("MO")` and `make_id_ktn2014_example("andosol")`: the
  clay, silt and sand of every layer add up to 100 % (they gave 120 %
  and 105 %). The sand closes the sum; the names are unchanged.

## soilKey 0.9.528

- [`classify_rp2008()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_rp2008.md),
  [`classify_cpcs1967()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cpcs1967.md)
  and
  [`classify_cz_tksp()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cz_tksp.md):
  a clay ratio or increase exactly on a printed limit no longer falls on
  the wrong side of it because of the binary form of decimals. 16.9 %
  clay over 13 % is an index of 1.3, a néoluvisol (it was
  `[non rattaché]`); 23.1 % over 16.5 % is 1.4, not above it, so the
  CPCS no longer calls the soil leached; 23.4 % over 18 % is the 1.3 of
  the Czech Bt. The limits themselves are unchanged: 1.29 does not reach
  1.3.

- [`make_za1991_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_za1991_example.md):
  the clay, silt and sand of every layer add up to 100 %. In 41 of the
  74 soil forms (and in `"undecided"` and `"truncated"`) a layer set its
  clay and kept 60 % sand. The sand now closes the sum; the clay, which
  the key reads, is unchanged, and so are the names.

- `site$designation_system`: the Austrian (`"OeBS 2011"` and its
  aliases) and Polish (`"pl_sgp6"` and its aliases) notations are read
  as notations of today, as the documentation says, and `validate()` no
  longer calls them unknown. The A2 of a declared Polish profile with a
  Bpl is no longer read as an E. The Slovak and Hungarian keys now treat
  a profile that declares one of the two as they treat the other
  national notations (KA5, TKSP): its letters are not read as those of
  the FAO Guidelines, so their names can change for such profiles.

- [`classify_sk_mksp()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sk_mksp.md):
  the warning with the WRB 2022 groups names both steps of the
  correspondence. Saksa and Fulajtar (2017) propose WRB 2015 names; the
  step to WRB 2022 is soilKey’s.

## soilKey 0.9.527

- [`load_febr_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_febr_pedons.md)
  reads the quoted word `"NULL"`, which the FEBR export writes where a
  text is missing, as a missing value. It was kept as text, so a horizon
  without letters was named `"NULL"`.

- [`load_kssl_pedons_with_nasis()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_kssl_pedons_with_nasis.md)
  no longer warns once for every horizon whose clay films or
  slickensides have no percentage in NASIS. The amount it gives
  (“common”) is unchanged.

- [`classify_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md),
  Ultisols: a fragipan known only from the surveyor’s record in NASIS,
  with no rupture resistance, had no layer of its own, and the base
  saturation was read as if the pan were infinitely deep, with a
  warning. The pan is now the B, E and C layers with the suffix x, and
  the base saturation is read 75 cm below its top. With no such layer
  the test is undecided.

- `make_oebs2011_example("sapropel")` records the smell of sulfide in
  its first layer, where the key reads it, and not at the site. Its name
  is unchanged.

## soilKey 0.9.526

- NEWS no longer reports results measured on New Zealand’s National
  Soils Database (NSD): the agreement figures and profile counts of
  [`benchmark_nsd()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_nsd.md)
  in the entries of 0.9.317, 0.9.318, 0.9.319, 0.9.395, 0.9.495 and
  0.9.499 are removed (Hugo, 2026-12-20). Manaaki Whenua - Landcare
  Research does not permit results derived from the NSD, licensed CC
  BY-ND 4.0, to be shared.
  [`read_nsd_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_nsd_pedons.md),
  [`benchmark_nsd()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_nsd.md)
  and
  [`nsd_citation()`](https://hugomachadorodrigues.github.io/soilKey/reference/nsd_citation.md)
  are unchanged; the package ships no NSD data.

## soilKey 0.9.525

- The Title in DESCRIPTION and in
  [`?soilKey`](https://hugomachadorodrigues.github.io/soilKey/reference/soilKey-package.md)
  names WRB 2022, USDA, ‘SiBCS’ and 23 other systems, as the Description
  counts twenty-six; it still said 20 others, the count before the
  Czech, Indonesian and Slovak keys. The Description is wrapped again.

- The 31 `inst/extdata/*_canonical.rds` files are left out of the source
  tarball (`.Rbuildignore`). Each holds a whole `PedonRecord` with its
  methods, 70 kB compressed for 4 kB of data, and together they took the
  tarball past 10 MB. They are old snapshots of the profiles that the
  exported `make_*_canonical()` functions build, and stay in the
  repository for `run_canonical_benchmark()`. The one test that read a
  file builds the profile instead.

- The example of
  [`translate_ussr1977_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_ussr1977_label.md)
  writes its Russian labels word by word, so no line of the Rd file is
  wider than 100 characters.

## soilKey 0.9.524

- [`make_ferralsol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_ferralsol_canonical.md)
  records the lower boundary of its horizons: diffuse and smooth, as in
  a Latossolo, the base of the Bw2 not seen. The names in WRB, USDA, the
  FAO legends and the SiBCS do not change. In the South African key of
  1991 the Lusiki form leaves the list of candidates, which it entered
  only because the transition was not recorded; the name stays undecided
  between Inanda and Sweetwater.

## soilKey 0.9.523

- The Provisional list of the WRB card in
  [`report()`](https://hugomachadorodrigues.github.io/soilKey/reference/report.md)
  names each undecided reference soil group and the attributes it
  lacked. A WRB trace has no level, so the lookup by level found nothing
  and the card showed only the raw code (0.9.522).

- The site column `reference_ussr1977`, which
  [`translate_ussr1977_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_ussr1977_label.md)
  reads when it is given a pedon (0.9.514), is now listed in
  [`site_attribute_spec()`](https://hugomachadorodrigues.github.io/soilKey/reference/site_attribute_spec.md)
  and `inst/ATTRIBUTES.md`. Until now a pedon that carried it was told
  the column is not recognised, and the test that every site property
  the code reads is documented failed.

## soilKey 0.9.522

Six fixes decided by Hugo on 2026-12-16, five to the provisional Slovak
MKSP key
([`classify_sk_mksp()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sk_mksp.md),
0.9.521) and one to the WRB 2022 result. The readings are in
`inst/rules/sk_mksp/readings.yaml`; the tests in
`tests/testthat/test-v09522-sk_mksp.R`.

- Hortizem: a measured value beats the Ako letter. An Ako whose recorded
  data fail the full hortic test (worm holes measured at 5 %, for
  example) is no longer a Hortizem by its letter. Where the hortic
  measurements are not recorded, the Ako still decides, with a note.
- The note “a Bv over 15 cm on carbonate rock is a Kambizem” (audit D4)
  is given only where the substrate is carbonate or carbonate-silicate
  rock.
- Alluvial layering is not evidence of a Bv: where the fluvial origin of
  the site is recorded, or the row or the row below has a fluvial
  `layer_origin` or `rock_origin`, the sign “more clay than the row
  below” does not count. A Fluvizem with its designations stripped now
  reaches the Fluvizem (provisional) instead of the Kambizem.
- The Regozem takes only an ochric A (Ao), as in MKSP 2000, or an Au up
  to 30 cm: an A that is an Am by the key’s colour, humus and saturation
  criteria is not an Ao at any thickness, so a dark, base-saturated A of
  10 cm or less no longer passes. With the colour or saturation of the A
  not recorded, the Regozem is undecided.
- A mollic A (Am) of 11 to 29 cm on loose sediments or over a luvic B,
  which got no type, is now left undecided between the neighbouring
  types, named in `$ambiguities` and in a note: Cernozem and Regozem on
  loose sediments; Cernozem and Hnedozem (or Luvizem, with an E above
  the Bt) over a luvic B. Generalised: any Am thinner than 30 cm that no
  type takes (a dark, base-saturated A of 10 cm or less on sand
  included, or one over a Bv, with the Kambizem as a candidate) is
  undecided between the neighbours.
- WRB 2022:
  [`classify_wrb2022()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_wrb2022.md)
  now lists the reference soil groups left undecided before the assigned
  one in `$provisional_because` (“rsgs:TC”, …), as the hierarchical,
  USDA and FAO keys do. Since 0.9.474 such a result was graded C at most
  and warned, but `$provisional_because` stayed empty, so the WRB name
  of the Technozem example, Haplic Phaeozem (Hypertechnic) past
  undecided Technosols, was not flagged provisional. The WRB card of the
  HTML and PDF reports now shows these groups under “Provisional”, as a
  USDA card does since 0.9.495.

## soilKey 0.9.521

- New system `sk_mksp` (aliases `mksp`, `mksp2014`, `slovak`,
  `slovakia`, `sk`; order 26 in the registry, experimental):
  [`classify_sk_mksp()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sk_mksp.md)
  keys a pedon to the 24 soil types of the Morphogenetic Soil
  Classification System of Slovakia in its edition in force (MKSP 2014,
  Societas pedologica slovaca), and gives the group (one of 14) that
  holds the type. The 2014 book is not in hand: as Hugo decided on
  2026-12-15 (all 30 items of the reading sheet), the key uses the class
  names of 2014, as Saksa and Fulajtar (2017) list them, with the
  criteria of the first edition (Saly et al. 2000). Every result is
  provisional, with evidence grade C at most, and its warnings carry the
  readings it rests on. Subtypes and varieties are not keyed. This
  supersedes, for the key, item 1 of the readings of 0.9.508; the label
  reader
  [`translate_sk_mksp_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_sk_mksp_label.md)
  is unchanged, and the key now reports through it the WRB 2022 groups
  proposed for the type it assigns.
- The types are tested in soilKey’s precedence (item 4): Technozem,
  Antrozem, Hortizem, Kultizem, Organozem, Slanisko, Slanec, Smonica,
  Ciernica, Andozem, Podzol, Pseudoglej, Litozem, Ranker, Umbrizem,
  Glej, Cernozem, Luvizem, Hnedozem, Rendzina, Pararendzina, Kambizem,
  Fluvizem, Regozem. The group is derived from the type (item 2) and
  added to the result as a level of its own. A profile that fits no type
  gets none (item 6).
- The three types new in 2014 have no criterion in hand and are read by
  stand-ins (items 7-9): Umbrizem by an umbric Au over 30 cm, Hortizem
  by the hortic horizon of WRB 2022 (or a Kultizem with a garden use
  recorded), Technozem by the Technosols of WRB 2022 or a technogenic
  transported material. They have no printed code; soilKey codes them
  UZ, HZ and TZ.
- The horizons of MKSP 2000 are read from data first and from the
  designation where data are missing (`R/diagnostics-sk_mksp.R`): Am, Au
  and Ao by thickness, humus, colour and base saturation; Gr and Gro by
  chroma, hue and reduced share; Bt by clay films or the clay increase;
  Bs, Bv, Bg, El by their comparisons; peat and humolit by combustible
  matter; the substrate class from the MKSP substrate codes. The
  chemical limits of the Bt and Bg fail only when measured, and the S
  and Bn horizons count as absent when nothing suggests salts or sodium
  (item 22, an exception to the general rule). The MKSP notation is read
  when declared (`site$designation_system` “mksp”, “mksp2000”,
  “mksp2014”, “sk_mksp”, “sk” or “slovak”) or recognised by an MKSP-only
  sign (item 30).
- Readings: `inst/rules/sk_mksp/readings.yaml` (the label reader’s ten,
  the 30 items of the key and soilKey’s own readings); rules in
  `inst/rules/sk_mksp/key.yaml` and `notation.yaml`.
- [`make_sk_mksp_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_sk_mksp_example.md)
  gives one example per type (all 14 groups); each keys to its type with
  evidence grade C.
- Registration: NAMESPACE, `_pkgdown.yml`, translations, the examples of
  the app, the `designation_system` values of the site schema and the
  shared notation reader.
- Audit fixes and decisions D1-D7 (Hugo, 2026-12-16), after three audits
  of the key. A calcareous C gives the rock class only when its
  consolidation is known (an R row, or a C with 50 % or more coarse
  fragments); otherwise rock or sediment stays undecided, so a Cernozem
  with no parent material is no longer a Pararendzina (D1). The Hortizem
  is tested only on a garden use or an Ako, and then with all the hortic
  criteria of WRB 2022 (colour, base saturation, animal pores); P
  recorded alone no longer makes a Hortizem (D2). Free Fe makes a Bs
  only with free Al measured and a sign of acidity or accumulation (D3).
  An A over a decarbonated Bv on carbonate rock is a Kambizem (D4).
  Coarse fragments not recorded leave the Ranker undecided (D5). The Gro
  needs a grey matrix and recorded oxidation features, with no gley hue
  (D6).
- Rows with no top depth keep their recorded order in the Slovak key and
  in the Czech key
  ([`classify_cz_tksp()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cz_tksp.md)),
  instead of being moved to the bottom of the profile (D7); every Czech
  example keys as before.
- Other fixes: substrate codes in `parent_material` are read only in
  parentheses or as the whole value (“limestone at 40 cm” is no
  Technozem); depths not recorded leave types undecided; litter and sod
  are not peat; the Organozem under an Akp is reachable; Slovak “slien”,
  “sedimentary” and “sandy” are read right; declared notations of the
  FAO family have their letters read; separate Bv rows are not added up;
  glaciofluvial and terrace deposits are not fluvial.

## soilKey 0.9.520

- [`translate_ussr1977_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_ussr1977_label.md):
  a subtype of 1977 that the table of chapter 6 of the Field Guide of
  2008 writes short inside its type is now found: the table’s name has
  the subtype’s words less some words of the type (“sobstvenno dernovye
  kislye” for the proper acid sod alluvial soils), or a compound written
  as one adjective (“lugovatye” for the meadowish chernozemic soils,
  which now read to \[CI01\] “mostly”, as the table’s note says). Seven
  subtypes, alluvial and meadowish, had read to no type of 2008; labels
  of types and groups read as before.
- [`translate_ussr1977_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_ussr1977_label.md):
  a label with a use word (“osvoennye”, “okul’turennye”, “pakhotnye”)
  also takes the rows of the table that name the unit in that use form
  (“podzolistye osvoennye”, “dernovye kislye (pakhotnye varianty)”);
  they are added to the rows of the unit, with `correspondence_level`
  ending in “and its use form” and a note. The reclaimed sod-podzolic
  soils now include \[CA17\], \[CB15\] and \[CD10\].

## soilKey 0.9.519

- `id_ktn2014`: a cambic B made of layers with no designation is now
  undecided rather than sure. The key then falls back to the stand-in
  for the cambic B accepted for the FAO 1974 legend (no B letter, no
  cambic B), so the Umbrisol example with its designations removed keys
  to Umbrisol at grade C instead of Kambisol. The FAO 1974 and 1988
  readers are unchanged.
- `make_cz_tksp_example("luvizem")`: the C horizon has no clay films (it
  had “few”, which made it read as a second Bt). The class is still
  Luvizem.

## soilKey 0.9.518

- New system `id_ktn2014` (aliases `id_ktn`, `ktn2014`, `ktn`,
  `indonesia`, `indonesian`; order 25 in the registry, experimental):
  [`classify_id_ktn2014()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_id_ktn2014.md)
  keys a pedon through the Indonesian national soil classification,
  Klasifikasi Tanah Nasional, as published in its 2014 edition (Subardja
  et al. 2014, Petunjuk Teknis Klasifikasi Tanah Nasional, Edisi-1,
  BBSDLP Bogor). Hugo decided on 2026-12-14 to implement the 2014
  edition now rather than wait for the second edition of 2016 (sheet
  item 0); the key, its help page and its registry entry say so.
- It decides the 20 Jenis Tanah of the key of Lampiran 2 (pp. 26-36) in
  their printed order (Organosol, Litosol, Umbrisol, Renzina, Aluvial,
  Regosol, Grumusol, Arenosol, Andosol, Latosol, Molisol, Kambisol,
  Gleisol, Nitosol, Podsolik, Mediteran, Planosol, Podsol, Oksisol,
  Lateritik), then the 113 Macam Tanah under 17 of them (116 names with
  the Litosol, Umbrisol and Renzina, which have none), coded with the
  symbols of Lampiran 3.
  [`make_id_ktn2014_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_id_ktn2014_example.md)
  gives one example per Jenis; each keys to its Jenis and a Macam with
  evidence grade A.
- The key of 2014 copies the FAO-Unesco Legend of 1974, so its criteria
  are read with soilKey’s FAO 1974 readers and Hugo’s readings of that
  legend, with the national numbers (`R/diagnostics-id_ktn2014.R`):
  - 50 cm of H horizon for the Organosol (item 12), rock within 20 cm
    for the Litosol (item 11);
  - B horizons 25 cm or more thick; the oxic B 30 cm, read with the CEC
    of the clay by NH4OAc and without the NH4Cl retention of 1974 (item
    14);
  - a bulk density below 0.90 for the Andosol material (item 17);
  - a base saturation of 35 % between Podsolik and Mediteran (item 4);
  - the Latosol and the Molisol of the national key: clay 40 % (Molisol
    60 %, item 5) in every layer of the B within 125 cm, friable
    granular or subangular blocky structure, homogeneous colour, diffuse
    internal boundaries, deep (items 5, 18);
  - an organic-carbon stock of 12 kg per m2 to 1 m for the Humik units,
    no pedotransfer (item 20);
  - the CEC of the clay by NH4OAc for the Oksik, Ortoksik and Kandik
    units and the Nitosol exclusion (items 14, 19, 25). The readings
    decided on 2026-12-09 and 2026-12-14 are in
    `inst/rules/id_ktn2014/readings.yaml` (items 0-32, and 33-42 for the
    implementation’s own readings).
- After three audits of the first implementation (2026-12-14):
  - a peat whose bottom is open, or that reaches the end of the
    description with no rock under it, leaves the Organosol undecided
    (grade C) instead of keying the soil elsewhere at grade A;
  - a profile with no designations leaves the B undecided, so the
    Latosol and the Molisol are undecided rather than “not classified”
    at grade A; a B layer with an open bottom weighs to 125 cm;
  - the Andosol Melanik is undecided where a missing colour could pass;
  - the vertic properties are read as printed on p. 10 by a national
    predicate: cracks wider than 1 cm to a depth of 50 cm from the soil
    surface, with no B horizon asked (an A-Cg Gleisol can be Gleisol
    Vertik), wherever the key names them;
  - the vitric route of the Andosol material asks more than 60 % (L2
    p. 28);
  - Gleisol Fluvik reads the recorded stratification or the irregular
    organic carbon, no longer the flooding frequency of the site.
- Recommendations of the audits that Hugo accepted on 2026-12-14 (items
  23, 36, 39 and 43-46 of `readings.yaml`):
  - the mollic, umbric and ochric A follow the national numbers of p. 9
    (`dark_a_idktn()`): a dark A of 18 cm or more with no solum rule,
    organic carbon 2.5 % (umbric: above 2.5 %) or 0.6 points above the
    C, base saturation 50 % or more (umbric: below 50 %);
  - plinthite is iron concretions and gravel above 5 % by volume (p. 10,
    `plinthite_idktn()`) in the Latosol, Molisol and Nitosol exclusions
    and the four Plintik units;
  - Nitosol: weatherable minerals that were not measured count as below
    10 %, at grade C, unless the profile shows signs of little-weathered
    material;
  - Gleisol Hidrik asks permanent saturation (a field observation,
    absent when not recorded) and an unripe soil (the n value, else a
    bulk density of 0.6 or less);
  - the Gleisol allows the sulfuric horizon, so Gleisol Tionik is
    reachable by its sulfuric route;
  - an albic E on the argillic B excludes the Podsolik and the Mediteran
    only under the Planosol’s conditions;
  - the Andosol Melanik keeps its carbon condition at 25-100 cm as
    printed.
- Where the name stops (items 10, 31): the key has no residual Jenis, so
  a soil no Jenis takes is “\[Not classified in the KTN 2014
  (Edisi-1)\]”; an undecided Macam keyed before the one that passed
  leaves the name at the Jenis; an undecided Jenis keyed before the one
  that passed leaves the name undecided between them, grade C at most. A
  decision resting on a reader of another system standing in for an
  undecided FAO 1974 criterion (USDA or WRB horizons, WRB andic
  properties) or on the rubbed fibre caps the grade at C.
- Registered in the app (examples per Jenis), the translations (English
  and Portuguese) and the pkgdown reference.
- Effect: the 20 examples key to their Jenis and a Macam with grade A
  (the Oksisol example, whose dark A of 20 cm is umbric by p. 9, is
  Oksisol Humik). On the 52 Indonesian ISIS reference profiles held
  locally (labels of 1981 or older): 2 have no horizons; 28 key to a
  Jenis (12 to a Macam), 19 stop undecided between Jenis (12 of them
  because an earlier Jenis is undecided before one that passed), 3 are
  not classified. Of the 22 profiles whose label is a 2014 Macam name,
  16 key to a Jenis and 11 of those agree with the label; 5 stop
  undecided (the label among the candidates in 2) and 1 is not
  classified; 10 key to a Macam, 3 of them the label’s. The 3 Jenis-only
  labels and the 6 labels of 1961 (read as Podsolik) are mostly
  undecided. Median time 0.1 to 0.5 s per profile.
- Czech TKSP (found while writing the book chapter): slickensides or
  cracks recorded as none prevail over an As or ss letter, so a profile
  written As with no vertic features recorded is no longer a Smonice
  (item 18 (c)); the Luvizem clay ratio of 1.8 is compared with a small
  tolerance, so 25.2 / 14 passes.

## soilKey 0.9.517

- New system `cz_tksp` (aliases `tksp`, `tksp2011`, `czech`, `czechia`,
  `cz`; order 24 in the registry, experimental):
  [`classify_cz_tksp()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cz_tksp.md)
  keys a pedon to the 15 reference classes and 26 soil types of the
  Czech Taxonomic Soil Classification System (Němeček et al. 2011).
  Subtypes, varieties and phases are not keyed (cz_tksp item 2).
- Built from the 2020 ČZU teaching texts (Zádorová and Penížek, Základy
  půdní klasifikace I and II; Penížek and Zádorová 2021, Klasifikace
  půd: cvičebnice I) and the 2001 web list, since the 2011 book was not
  in hand (item 1 (b), Hugo’s decision of 2026-12-09, confirmed
  2026-12-14). Every result is graded C at most and carries a warning
  saying so; Andozem and Slanec follow the 2001 definitions (item 3).
  The key is to be revised when the book arrives.
- The texts give no key: the types are tested in an explicit precedence,
  from Organozem to Regozem (item 4 (b)), and there is no residual class
  (item 6). Depths are counted from the mineral surface, organic layers
  above it negative (item 8), and a horizon counts when it reaches below
  25 cm (item 7 (c)). Readings of the decision sheet (items 1-26) and of
  the implementation (R1-R9) are in `inst/rules/cz_tksp/readings.yaml`.
- Horizons are read from data first and from the designation where the
  data are missing (item 18 (c)): Bv, Bt, Bm, G, Bhs, Bs, Bvs, Ep and
  the Ac have data tests. The TKSP horizon notation
  (`R/designation-cz.R`, `inst/rules/cz_tksp/notation.yaml`) is read
  when `site$designation_system` declares it (`tksp`, `tksp2011`, `cz`,
  `czech`) or a designation carries a sign only it writes (Ev, El, Ep,
  Bvs, Bth, Btd, Aza, Gro and others); a profile with signs of another
  notation as well is mixed; never from the country (item 26).
- [`make_cz_tksp_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cz_tksp_example.md)
  gives one example per type (26); each keys to its type. The 10
  profiles of the CV I exercise book, with their answer key, are in the
  tests: 9 of 10 agree with the designations of the key and 9 of 10 from
  the data alone; profile 4 (Luvizem in the key) keys to Hnědozem, since
  its clay ratio of 1.53 is below the 1.8 that ZP I gives for the
  Luvizem.
- The Shiny app lists the Czech examples; `designation_system` accepts
  `tksp`, `tksp2011`, `cz` and `czech`.
- Audit fixes (2026-12-14): a depth not recorded no longer stops the key
  (the criteria that need it are undecided); a dark A on hard rock or
  rock debris keys to the Leptosoly (melanic Rendzina and Ranker), not
  to the Černosoly; a Gr is read from its letter or from a
  reductimorphic colour alone; an organic layer with no clay recorded is
  read by its master (O, T, L, F, H) or the 12 % line, and the zero of
  depths is the first row that is not organic; an E above 25 cm is not a
  class criterion; Šedozem needs a dark A over the Bth; humus rising
  with depth counts only after a fall; a TKSP-only letter in mixed
  notation leaves the horizon undecided; Bj is a TKSP code. The TKSP
  declarations (`tksp`, `tksp2011`, `cz`, `czech`) are one list, read by
  the shared notation reader as a notation of its own, so the WRB
  Technosol test reads them as it did in 0.9.516; an unknown value lets
  the designations decide.
- Decisions by Hugo (2026-12-14): “nad 30 cm”, “nad 50 cm” and “over 3
  %” are strictly greater (Ac and As over 30 cm, peat over 50 cm, a clay
  increase of over 3 points in light soils); the Vertisoly need cracks
  and slickensides together inside the dark As (Smonice), so a Černozem
  with weaker vertic features stays a Černozem; only a marbled Bm
  starting within 50 cm excludes the Glejsoly; a colluvial Aza over 50
  cm is a Koluvizem, and a counted Az blocks the Regozem.

## soilKey 0.9.516

- Credit: the README and the documentation of
  [`canonical_reference()`](https://hugomachadorodrigues.github.io/soilKey/reference/canonical_reference.md),
  [`kst13_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/kst13_canonical.md)
  and
  [`wrb2022_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/wrb2022_canonical.md)
  now name Andrew Brown and Dylan Beaudette (USDA-NRCS) as the authors
  of the `SoilTaxonomy` package, whose parsed criteria of the *Keys to
  Soil Taxonomy* and WRB 2022 soilKey reads, and cite it. The README no
  longer describes that package as lookup tables only.

## soilKey 0.9.515

Differences between the package and the editions found while writing the
book’s equations (review of 9 December 2026), as decided on 14 December.
Most had already been settled in 0.9.499; these are the remaining ones.

- Canadian system: the Rego subgroups count only the B horizons the
  edition names. Rego Gleysols need no Bg or Btjg; Rego Chernozems need
  no Bm, Btj or Bt. Before, any B horizon kept a profile out of Rego.
  For example, Ah/Bk/Cca is now Rego Dark Brown Chernozem, not Orthic.
- SiBCS B latossolico: rock structure not recorded is still read as
  under 5 %, and the notes now say so and name the layers (p. 59).
- [`harmonize_to_gsm()`](https://hugomachadorodrigues.github.io/soilKey/reference/harmonize_to_gsm.md),
  categorical mode: a slice gets a class only when horizons with a value
  cover more than half of the depth the profile reaches in it; otherwise
  `NA`. Among the recorded parts the class is the thickness-weighted
  mode, as before.
- Spectra: predictions by models passed in now say so in their
  provenance notes (“user model trained on OSSL ICRAF-ISRIC/pretrained”,
  or “user model/pretrained”). The documentation says plainly that the
  95 % interval is the prediction plus or minus 1.96 RMSE_CV, the same
  width for every horizon.
- Spectra: the synthetic fallback no longer fails with “supplied seed is
  not a valid integer” when the hashed seed is near the integer limit.
- Comments only: the USDA Mollisol base-saturation zone (already the
  Keys’ rule, p. 70) and the FAO 1974 oxic B CEC limit (already \<= 16,
  p. 27).

## soilKey 0.9.514

A reader of names of the Soviet soil classification of 1977 (roadmap
item 16; Hugo’s decisions of 2026-12-14).

### Soviet soil classification of 1977: `translate_ussr1977_label()`

- New
  [`translate_ussr1977_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_ussr1977_label.md)
  reads a name of the classification of the USSR of 1977 (Egorov et al.,
  *Klassifikatsiya i diagnostika pochv SSSR*, Kolos, 1977) to its type
  and genetic subtype, with the page of the book, and gives the types of
  the Russian classification of 2008 that correspond to it. The 1977
  system is not in force, so it has no key: its names are read, as
  [`translate_sk_mksp_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_sk_mksp_label.md)
  reads the Slovak ones.
- The classes are in `inst/rules/ussr1977/classes.yaml`: the 72 types
  and 185 genetic subtypes of the book, the thermal facies and use
  words, the terms of appendices 1-10 and the other names the book
  prints, read from the book with the slips of its text layer corrected
  from the page images. Names and pages only; no text of the book is
  shipped.
- The types of 2008 come from the correlation of chapter 6 of the Field
  Guide of 2008 (`correlation_1977.yaml`, 0.9.347), read the other way
  round: the rows that name the subtype, else its lower units (the
  solonetz are named by subtype and species), else the type; for a type,
  the rows of the type and of its subtypes; for a group (the solonetz,
  the alluvial soils), those of its types, narrowed by the words that
  follow.
- A name that is not of 1977 but is a type of 2004/2008 (podzols,
  podburs, palevye soils of the 1988 map legend) is read as that type,
  status `read_2008` (decision D1). A type of 1977 that the table of
  2008 does not name (the sierozems, takyrs, zheltozems, krasnozems and
  the irrigated soils of Central Asia, the Caucasus and the subtropics)
  is read with no type of 2008 (D2). No WRB name is given until a
  published correlation is in hand (D5).
- The synonyms the book prints (burozemy for the brown forest soils,
  p. 62) are read, flagged `synonym_book`; a name written with or
  without a hyphen where the book writes it otherwise is flagged
  `spelling_variant`; the floodplain soils of later maps (poimennye) are
  read as the alluvial soils of 1977, soilKey’s reading, flagged
  `synonym_soilkey` (D6).
- On the 862 profiles of the Unified State Register of Soil Resources of
  Russia (EGRPR), whose names follow the legend of the 1988 soil map of
  the RSFSR, 532 names are read as names of 1977 (527 of them with a
  type of 2008), 121 as types of 2008, and 209 are not read (names of
  the 1988 legend that are neither: volcanic, brown taiga, taiga, tundra
  and arctic soils). The data are not shipped; only these totals. \#
  soilKey 0.9.513

Two USDA names on the Polish examples (item 12 of the national audits,
decided on 2026-12-11).

- `eutric_inceptisol_usda()` (Eutrudepts, KST 13th ed., item KFF): a
  layer between 25 and 75 cm with free carbonates (`caco3_pct` above 0
  or a recorded effervescence) and no `bs_pct` is read as
  base-saturated, since the NH4OAc base saturation of a calcareous layer
  is 100 %. The reading is an inference: it is listed in `$warnings` and
  caps the evidence grade at C. A measured base saturation always wins.
  Up to 0.9.512 the calcareous chernozem of
  `make_sgp6_example("czarnoziemne")` (8 to 18 % CaCO3 from 45 cm) keyed
  out as “Fluventic Humic Dystrudepts”; it is now “Fluventic
  Eutrudepts”.
- The Plinthic subgroups (`sg_incept_plinthite_usda()`, Plinthic
  Quartzipsamments and Petraquepts) read the suffix v as plinthite only
  in the FAO and USDA notations, or when nothing is declared. In a
  notation that writes v for something else (Polish SGP6 rusty Bv,
  German KA5 and KA6 and Austrian OeBS verbraunt Bv, Romanian SRTS
  cambic Bv, Canadian vertic v) no plinthite is read from it, and in a
  declared notation soilKey does not know the test is left undecided, as
  `plinthite_fao88()` already does. The rusty sand of
  `make_sgp6_example("rdzawe")` was a “Plinthic Quartzipsamment” with no
  plinthite; it is now “Typic Quartzipsamments”.

## soilKey 0.9.512

The decisions of 2026-12-11 on the audits of the Austrian, Polish,
Cuban, Irish, Dutch and Romanian keys, and two WRB 2022 readings (Brunic
and the Technosols without clay).

### Austrian soil classification (OeBS 2011, `oebs2011`): decisions of 2026-12-11 (items 1-4, 16, 17)

- A terrestrial soil with a deep P or a G without groundwater is
  classified (item 1; Heft 79 pp. 69-70, 72, 80; readings D12-D14). The
  terrestrial tests (`ai_only_oebs()`, `ac_profile_oebs()`,
  `bv_only_oebs()`) refused any E, G, P or S anywhere in the profile, so
  a Braunerde with a P from 60 cm, or with a Go from 50 cm and a Gr from
  90 cm, came out with no name. They now set aside a P or S beginning at
  50 cm or deeper of the mineral soil, and every G when no Gr or Go,r
  begins within 80 cm; those horizons give the qualifier pseudovergleyt
  or vergleyt. A depth or a groundwater gate left undecided leaves the
  test undecided.
- Peat is also read from the organic matter measured (item 2; 79 pp.
  15-16, 87; D7, D10). A layer with 35 % OM or more counts toward the 30
  cm of peat whatever its letter (forest layers L, F, H, M excepted), so
  an Ag of 40 cm with 36 % OM over a Gr is a peat soil, not a Brauner
  Gley. Every exit past couplet 2\* now carries the failed couplet 2
  under `none_of`, as the earlier exits did, so a peat soil whose
  Hochmoor and Niedermoor stay undecided is reported undecided between
  them rather than named a Gley by elimination. No example changes with
  this.
- The humus forms are three-valued (item 3; 79 pp. 22, 37-39, 44). An F
  (or L, H) left undecided, such as an undeclared F read as “T/F”,
  leaves the Moder, Tangel, Pech and Fels-Auflagehumus subtypes
  undecided instead of failing them.
- The key has 72 exits, not 71 (item 4): one per path to a type, so the
  46 types take 72 exits, 17 types having two or three paths; no two
  exits share a path. `readings.yaml` and `system.yaml` corrected (the
  NEWS entry of 0.9.503 also says 71).
- A salt content or an EC of the saturation extract measured at or under
  its limit, with the other not measured, decides that a layer is not
  saline (item 16; 79 pp. 84-86); the result says so in its warnings. A
  Gley with only 0.05 % salts measured is now grade A (was C).
- The undeclared (KA5) route keeps two letters (item 17; 79 pp. 16, 63).
  1.  An A written with the plough sign (Ap, A1p) stays an Ap, so the
      undeclared Kultur-Rohboden is a Kultur-Rohboden again, not a
      Pararendzina. (b) A P written where the KA5 recogniser reads its
      Pelosol horizon is undecided between that Pelosol (a B) and the
      OeBS perched-water P, with a warning; the undeclared
      Haftnaesse-Pseudogley is now undecided between the
      Haftnaesse-Pseudogley and the Braunerde instead of a Braunerde.
      Option (c), a clay rise in a relict horizon, was not taken: the
      undeclared Kalkbraunlehm and Kalkrotlehm still reach the
      Parabraunerde.
- Effect, measured on the 46 examples of
  [`make_oebs2011_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_oebs2011_example.md):
  declared, 46 of 46 keep their type, grades unchanged (40 A, 6 C).
  Undeclared, own type 15 -\> 16, another type 4 -\> 2, undecided 27 -\>
  28, no name 0 -\> 0, grades unchanged (3 A, 43 C). Names that change,
  all undeclared: Kultur-Rohboden (Pararendzina -\> Carbonathaltiger
  Kultur-Rohboden), Haftnaesse-Pseudogley (Braunerde -\> undecided
  between Haftnaesse-Pseudogley and Braunerde), and the candidate lists
  of the Stagnogley, Nassgley and Anmoor (Grobmaterial- and
  Feinmaterial-Rohboden added, since their G now leaves the raw-soil
  test undecided where the groundwater gate is undecided).

### National keys: Cuba, Ireland, the Netherlands, Romania (Hugo, 2026-12-11)

- Cuba (`cu2015`, item 8): without designations, a row of single-grain
  structure or of loamy sand or coarser (the sandy limit of p. 35) is no
  longer taken as a possible B. A main horizon that would pass there
  (siálico, fersiálico and the others, pp. 20-22) is left undecided,
  with a note. A quartz sand without designations was a Pardo Sialítico
  through the colour stand-in. It is now an Arenosol (“AR háplico, sin
  carbonatos y éutrico”, grade C). A Rendzina-like profile without
  designations whose AC is blocky and clayey is still read as a Pardo,
  because its rows are neither single grain nor sandy.
- Cuba (items 20 and 21, confirmed, no code change): a ferralitic B at
  7.5YR 3/6 has no colour class of p. 32, so it is not ferralítico and
  the profile gets no agrupamiento. An FRR with a húmico desaturado A is
  FRR háplico, because that adjective is not in the FRR vocabulary
  (p. 15). Both are now noted in `readings.yaml` (items 3 and 9).
- Ireland (`ie_sis2014`, item 9): a horizon with less than 15 cm within
  80 cm is not stagnic by its thickness alone (p. 30), also when the
  location of its mottles is not recorded. Example: a Luvisol whose Bt
  (40-50 cm) has 10 % mottles was “Luvisol” (subgroup undecided) and is
  now “Typical Luvisols”.
- Ireland (item 10): in a designated profile with no B horizon (a
  transitional AB or A/B counts as one), “no Fe and Al accumulation” no
  longer carries the item 12 grade cap, because there is nothing to
  measure. The Rendzina with the rock at 31 cm is still “Humic Brown
  Earths”, now with grade A instead of C.
- The Netherlands (`nlsc1989`, item 23, no change in behaviour): the A
  “dunner dan 50 cm” of hydromorphic criteria (e) and (f) (1989, p. 80)
  is the complement of the dikke A (more than 50 cm, p. 67), that is, an
  A of 50 cm or less. The key uses the same words for that complement:
  “Overige eerdgronden (nl. die met een A dunner dan 50 cm)” (step 9b,
  p. 106), and likewise in steps 2a (p. 101), 23b and 24b. The code
  already read it so. The readings and the code comment now say it, and
  the paraphrase “A \< 50” is corrected.
- The Netherlands (item 11):
  - The Bw of a vorstvaaggrond is the horizon the text names (pp. 38,
    159). Its letter stands in for the brown colour (item 18, grade C)
    only when no moist colour of the Bw is recorded. The `vorst` example
    moves from grade C to grade A and no longer warns that its colour
    was not recorded.
  - When the order is undecided, the name drops “or not classified” if
    `moerige_gronden` or `krijt40` is decided FALSE. In that case one of
    the candidate orders must hold, because the vaaggronden are the
    complement among the mineral soils (step 4b, p. 102).
  - Without designations, `missing_data` (`by_class`, `orders:4`) now
    lists `designation`. The eerdlaag is sought in the A horizons, which
    are found from the letters.
- Romania (`ro_srts2012`, item 15):
  - 1.  Reading R14: an Am over an AC of any colour passes the
        Cernisoluri when a Cca starts within 125 cm (200 cm under a
        coarse Am). This is the carbonate window of the Kastanoziom and
        Cernoziom types (p. 82). The Amf path of p. 79 already takes an
        AC of any colour over a Cca. Example: the Cernoziom example with
        its AC at 4/3 had no class and is now “Cernoziom tipic”. The
        same holds when the colour of the AC is not recorded, which was
        undecided before.
  - 2.  Reading R15: under an Ao the Cca no longer closes the
        Protisoluri. An Ao over an AC over a Cca is a Regosol (pp. 59,
        85). The calcaric subtype comes only from carbonates in the A
        (p. 69), and the Regosol list has no calcic subtype. Example:
        the Cernoziom example with its Am at chroma 4, or with OC 0.57
        %, had no class and is now “Regosol eutric”.
  - Both readings are reported in the warnings (“Reading of the key”),
    with no grade cap. An A of unknown kind leaves the Cca undecided for
    the Protisoluri.
- Effect, measured on every example of the four systems, each as given
  and with its designations removed (106 runs):
  - 14 runs change. As given, only the Dutch `vorst` example changes,
    from grade C to grade A, with the same name. Without designations,
    11 Dutch names lose “or not classified” and the Cuban sand changes
    from “Pardo” to “AR háplico, sin carbonatos y éutrico”.
  - Grades: A 70 -\> 71, C 36 -\> 35.
- Effect on the 196 labelled representative profiles of Irish SIS
  Technical Report 9:
  - Great group: decided for 138 profiles before and after, 101 of them
    in agreement. Among the decided great groups, grade A went from 57
    (44 agree) to 64 (47 agree) and grade C from 81 (57 agree) to 74 (54
    agree).
  - Subgroup: decided for 78 -\> 81 profiles, agreeing 36 -\> 38. Among
    profiles with the right great group, 38 of 63 subgroups agree (was
    36 of 60).
  - Overall grades: A 57 -\> 64, C 138 -\> 131.
  - Ten profiles change. Seven keep their name and move from grade C to
    grade A (no B horizon). Three gain a subgroup through the
    thin-horizon rule: Luvisol -\> Typical Luvisols, Brown Earth -\>
    Typical Brown Earths, and Brown Earth -\> Humic Gleyic Brown Earths.

### WRB 2022 and the Polish key: decisions of 2026-12-11 (items 5, 6, 7, 13, 14, 22)

- **WRB Brunic decides criterion 1.b from the sand fractions (item 7).**
  `qual_brunic()` left every sand and loamy sand layer undecided,
  because “no column” said whether it was very fine sand. It now reads
  `sand_pct` and `very_fine_sand_pct`, as WRB 2022 Annex 1, Table 8.40
  (p. 183) defines the subclasses: a sand or loamy sand is very fine
  sand or loamy very fine sand with 50 % or more very fine sand, the
  percentage taken of the whole fine earth, not of the sand. With both
  recorded, 50 % or more meets criterion 1 of the cambic horizon (not
  Brunic), and less fails it in a sand or loamy sand, so the layer can
  be Brunic. Without them the layer stays undecided, and
  `very_fine_sand_pct` and `sand_pct` are listed as missing. The Polish
  rusty example with 8-10 % very fine sand recorded goes from *Eutric
  Arenosol (Ochric)* to *Eutric Brunic Arenosol (Ochric)*, the Brunic
  Arenosol of WRB 2015 (p. 120).
- **WRB Technosols, criterion 1.b, read from the designations when clay
  is missing (item 13).** Without clay, an argic, natric or ferralic
  horizon could not be ruled out in the layers with artefacts, so the
  Technosols were undecided and the key went on. A layer whose
  designation names no B master horizon (Au, C1, 2C, E, R; not AB, BC or
  E/Bt) now cannot be part of an argic, natric, nitic or ferralic
  horizon. Annex 3, Table 10.1 (p. 225) gives clay illuviation and the
  formation of clay minerals and oxides to B horizons and leaves C
  layers without that soil formation. The reading applies only to layers
  with no `clay_pct`, and only in notations that use the FAO and WRB
  master letters (none declared, or a notation of today or of before
  1988); it is not used in the KA5, KA6, Russian, French RP, Serbian,
  South African or an unknown notation. It is named in the notes of
  [`technic_features()`](https://hugomachadorodrigues.github.io/soilKey/reference/technic_features.md)
  and in `evidence$designation_reading`. A Technosol that rests on it
  has a warning and grade C at most.
  [`make_technosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_technosol_canonical.md)
  with no clay goes from *Terric Phaeozem (Humic, Hypertechnic)* to
  *Technosol (Eutric, Humic, Mollic, Terric)*, grade C.
- **Polish key: the citation is the book (item 5).** `system.yaml`
  (`citation`, `citation_short`), `.SGP6_REF` (the trace references) and
  [`?classify_sgp6`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sgp6.md)
  cited “Soil Science Annual 70(3), 1-300”. The 6th edition is a book:
  Polskie Towarzystwo Gleboznawcze and Wydawnictwo Uniwersytetu
  Przyrodniczego we Wroclawiu, Wroclaw - Warszawa 2019, ISBN
  978-83-7717-321-3. The English article, Kabala et al. (2019), Soil
  Science Annual 70(2): 71-97, <doi:10.2478/ssa-2019-0009>, is cited
  apart (`citation_article` in `system.yaml`, and
  [`?classify_sgp6`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sgp6.md)).
- **Polish key: `varieties.yaml` numbers its entries with `"n"` (item
  6).** The field was `no`, which R’s yaml reads as the logical `FALSE`.
  A bare `n` is read as `FALSE` too, so the key is quoted. No code reads
  the field.
- **Polish key: reading 50, path 3b of the spodik with nothing recorded
  (item 14, option a).** The spodik’s path 3b (pp. 32-33) asks for its
  colour and one of four tests: cementation, cracked coatings, Alo + 1/2
  Feo, or ODOE. Where none of the four is recorded, the path is still
  read as not met, but this is now a documented reading
  (`readings.yaml`, item 50). When it decides a spodik test that would
  otherwise be undecided, the gate’s notes in the trace name it, a
  warning says “Read as not met although not recorded”, and the grade is
  B at most. A partial record is tested as it stands. The rusty example
  (*Gleby rdzawe typowe*) goes from grade A to grade B.
- **Polish key: reading 51, a grey Bv where no groundwater is observed
  (item 22).** A note in `readings.yaml`: a Bv of hue 2.5Y and chroma 2
  or less meets the reductimorphic colours of p. 49 and keys to the
  groundwater gley soils (GG, p. 64) even where no groundwater is
  recorded. soilKey follows the text; a surveyor would first look for
  another cause. The behaviour does not change.
- **Effect.** ISIS (974 profiles), WRB 2022: names 0 -\> 0 changed,
  reference soil groups 0 -\> 0, grades 0 -\> 0. No ISIS profile records
  `very_fine_sand_pct` or artefacts, so neither reading is reached. The
  44 canonical profiles keep their WRB names and grades. With `clay_pct`
  erased from all 44, 1 group changes (the Technosol: Phaeozems -\>
  Technosols, grade C). The ten
  [`make_sgp6_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_sgp6_example.md)
  profiles keep their names; grades go from A 10 to A 9 and B 1
  (`rdzawe`). Their WRB names and grades are unchanged.

## soilKey 0.9.511

Two fixes to the Irish peat soils found while writing the Irish chapter
of the book.

- WRB 2022, USDA and the other keys that read a frozen layer from the
  designations no longer read the Irish peat symbols as frozen. In the
  Irish notation (Simo et al. 2014, pp. 20-28) f is the fibrous peat
  (Of, Omf) and the thin iron pan (Bf); Ireland has no permafrost. A
  site that declares the Irish notation (`designation_system` “ie_sis”,
  “irish_sis”, “irish”) or a profile from Ireland (`country` IE, IRL) is
  frozen only where “permafrost” is written
  (`.frozen_designation_pattern()`). Until 0.9.510 the package’s own
  Irish peat examples keyed to “Sapric Cryic Histosol (Hyperdystric)”
  and “Drainic Sapric Cryic Histosol”; they are now “Sapric Histosol
  (Hyperdystric)” and “Drainic Sapric Histosol”.
- Irish SIS 2014: a Minerotrophic Peat Soil with industrial extraction
  has no code in Table 2 (p. 33) and stops at the great group with the
  note of item 28, as `readings.yaml` already said. Until 0.9.510 the
  subgroups of group 02 did not exclude industrial extraction, so such a
  peat keyed to Natural (02.1.0) or Drained (02.7.0) Minerotrophic Peat
  Soils, grade A, with no note.

## soilKey 0.9.510

The Irish Soil Information System classification (Irish SIS 2014) as the
twenty-third system.

### Irish Soil Classification: Irish SIS 2014, `classify_ie_sis2014()` (Hugo, 2026-12-09)

- New system `ie_sis2014` (aliases `ie_sis`, `irish_sis`, `irish`,
  `ireland`; order 23 in the registry, experimental):
  [`classify_ie_sis2014()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_ie_sis2014.md)
  keys a pedon through the Irish Soil Classification of the Irish Soil
  Information System (Simo et al. 2014, EPA STRIVE Final Technical
  Report 10). It decides the 11 Great Soil Groups of the key of Figure 5
  (p. 17) in the order of Table 1 (01 Ombrotrophic Peat to 11 Brown
  Earth), then the 67 subgroups of Table 2 (p. 33), coded great group,
  dominant feature and secondary feature. Soil series are not keyed.
  [`make_ie_sis2014_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_ie_sis2014_example.md)
  gives one example per great group; each keys to its subgroup with
  evidence grade A.
- The thresholds are the Irish ones, in functions of their own
  (`R/diagnostics-ie_sis2014.R`), not the WRB functions:
  - 40 cm of peat (OC \> 20 %) summed within 80 cm for the peat soils
    (item 4, pp. 11, 34);
  - pH below 4.0 in CaCl2 (4.5 in water) in every peat row for the
    ombrotrophic peat (item 5, p. 34);
  - rock, Cr or 80 % coarse fragments starting above 30 cm for the
    shallow soils (item 6, pp. 35-36);
  - 2.0 % CaCO3 for the Rendzina (item 7) and the calcareous feature
    (item 21);
  - a gleyed horizon starting within 40 cm, or alluvium, for the soils
    influenced by water (items 8-10);
  - pyrophosphate Fe + Al for the Bs (item 12, p. 24);
  - an E with moist value above 4 for the Podzol (item 13);
  - a clay increase of 1.2 times (3 points under 15 % clay) for the
    Luvisol (item 14);
  - 7.5 cm of surface peat for the histic feature (item 19, p. 29);
  - the humose line of Annex III, OC 3.5 + 0.05 x clay, for the humic
    feature (item 20, pp. 30, 84). The readings decided on 2026-12-09
    are in `inst/rules/ie_sis2014/readings.yaml` (items 1-31).
- Provisional stand-ins cap the evidence grade at C and are named in a
  warning:
  - oxalate Al + 1/2 Fe, or the designation (Bs, Bh, Bf), in place of
    pyrophosphate (item 12);
  - an O horizon with no organic carbon read as peat (item 4);
  - a floodplain landform in place of the parent material (item 10). A
    feature the code does not carry, a Brown Earth with no Bw, and the
    base saturation of a Luvisol under 35 % are reported as notes (items
    14-16).
- The Irish horizon notation (pp. 20-28; `R/designation-ie.R`,
  `inst/rules/ie_sis2014/notation.yaml`) is read when
  `site$designation_system` declares it (`ie_sis`, `ie_sis2014`,
  `irish_sis`, `irish`). Only then are T (terric), CG and Bf (thin iron
  pan) read as Irish symbols. A letter in brackets, as in Bw(g), is
  never read as the suffix (item 23).
- New site attribute `peat_extraction` (`hand-cut`, `industrial`,
  `none`) for the management features of the peat soils (item 24).
  Before it, the key reads `artificially_drained`, then the words of
  `land_use`.
- The app lists the Irish examples, and accepts an underscore in a
  system id in its fixture and error patterns.
- Revised readings, 2026-12-09, under Hugo’s standing rules (follow the
  text; a field observation not recorded is absent):
  - Gleying (item 9) also follows the colour rules of the Bg horizon
    (p. 23). A horizon is gleyed if it has moist chroma 1 or less; or
    chroma 2 or less with distinct or prominent mottles; or value 5 with
    chroma 3, or value 6 or more with chroma 4 or less, plus common or
    many prominent mottles; or a hue of 5YR or redder with common or
    many distinct or prominent mottles. An ochreous matrix with value
    below 5 stays not gleyed. `mottle_contrast` is now read by the Irish
    key.
  - A contact starting exactly at 30 cm is shallow (item 6). The text
    puts the rock “at or above 30 cm” (p. 35).
  - No CaCO3 and no reaction recorded is read as no effervescence, with
    a note (item 21; also the Rendzina test, item 7).
  - The ombrotrophic test stays on the peat body, the Reference Section
    of 40 to 80 cm (p. 10). A limed or drained surface is not read (item
    5).
- Effect, measured on the 196 labelled representative profiles of Irish
  SIS Final Technical Report 9 (Creamer et al. 2014). The profiles were
  parsed from the report’s site, horizon and laboratory sections, and no
  data are kept in the package.
  - Great group: decided for 138 profiles, of which 101 agree with the
    printed group. For grade A the agreement is 44 of 57; for grade C it
    is 57 of 81.
  - The other 58 profiles stop undecided at the great group. For 34 of
    them the printed group is among the candidates left. The usual
    reason is no record of a slowly permeable layer, the question that
    separates the Surface-water Gleys.
  - Subgroup: decided for 80 profiles, of which 36 agree. For grade A
    the agreement is 15 of 44; for grade C it is 21 of 36. Among the
    profiles with the right great group, 36 of 60 subgroups agree.
  - Most of the undecided subgroups stop at the stagnic feature, because
    the report records no ped-face pattern and no redox location.
  - Before these revisions the great group was decided for 131 profiles
    (92 agreeing) and the subgroup for 39 (16 agreeing).

## soilKey 0.9.509

The Romanian soil taxonomy (SRTS 2012) as the twenty-second system.

### Romanian soil taxonomy: SRTS 2012, `classify_ro_srts2012()` (Hugo, 2026-12-09)

- New system `ro_srts2012` (aliases `srts`, `srts2012`, `romania`,
  `romanian`; order 22 in the registry, experimental):
  [`classify_ro_srts2012()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_ro_srts2012.md)
  keys a pedon to the 12 classes of Table 6.1 (pp. 78-79) and the 29
  types of Tables 6.2.1-6.2.12 (pp. 80-88) of the Sistemul Roman de
  Taxonomie a Solurilor (Florea and Munteanu, coord., 2012; read from
  the pre-editorial version). Orders 18-20 are taken by Poland, Austria
  and the Netherlands and Cuba takes the next free order on its branch,
  so Romania takes 22.
- The subtype is reported as the set of qualifiers of the type’s list
  (Table 5.3, pp. 69-75; 266 slots for the 29 types) that apply, in the
  printed order, with their depth prefixes (proxi-, epi-, endo-, bati-;
  hiposalic, hiponatric, hipostagnic) and “tipic” only when no other
  applies (ro_srts2012 items 2, 23, 24). The SRTS user picks 1 to 3 of
  them; soilKey gives them all, in `res$levels` (level “subtypes”), in
  `res$name` and in `res$qualifiers` (the subtype code, as CZcb-gc, and
  the TRUE / FALSE / NA status of every qualifier of the type). Species,
  family, variant and the quantitative varieties are not given.
- The diagnostics are the SRTS ones (`R/diagnostics-srts.R`): Am, Au,
  Amf, Ame, E (albic, luvic), Bt (argic, with the lamellae and the thin
  Bt), Btna, Bv, spodic and cryptospodic B, Cca, Bzy and z, andic
  (through soilKey’s USDA andic layer status), Gr, Gox, W and w with
  their water source, salic, salinised, natric and alkalised horizons,
  skeletal and calcareous skeletal material, peat, anthropogenic
  material. Organic matter is organic carbon x 1.724; V is read at pH
  8.3 where recorded, else from `bs_pct` with a note; depths are counted
  from the mineral surface (items 5, 6, 27).
- The Romanian horizon notation (`R/designation-srts.R`,
  `inst/rules/ro_srts2012/notation.yaml`) is read when
  `site$designation_system` declares it (`ro_srts2012`, `srts`,
  `srts2012`, `ro`, `romanian`, `romania`) or the designations hold two
  symbols only it writes (Gox, Elv, Bcp, Bpp, Amf, Ame, Btna, Cca, sc,
  ac); never from the country (item 26). A declared SRTS notation is a
  notation of today for the other keys (`.desg_declared_notation()`: no
  A2 = E, B3 = BC or (B) = Bi).
- An undecided class or type does not stop the key: the name is
  provisional (evidence grade C) with the alternatives listed (item 3).
  Readings that take something unrecorded as met are listed in the
  warnings (“Read as met although not recorded: …”). Hard rock within 4
  cm of the surface is ground without soil, with no class (item 9).
- Every reading is in `inst/rules/ro_srts2012/readings.yaml`: the 30
  items of the reading sheet decided by Hugo on 2026-12-09 and 13
  readings of the implementation (R1-R13), all now settled by Hugo’s
  rules (2026-12-09). The Humosiosol needs positive evidence of
  segregable organic matter (an os suffix or a moder or mor humus form);
  with none recorded the type is the Nigrosol, the key’s “other
  Umbrisoluri” (Table 6.2.11, p. 87), with a note. A decision that rests
  on a number the text does not give caps the evidence grade at C, with
  a warning: the andic proxy Al_ox + Fe_ox/2 of 1 % (R6), the artefact
  limits of 20 % and 50 % for anthropogenic material (R4) and the 2 %
  slope of the clinogleic qualifier (R7).
- [`make_ro_srts2012_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_ro_srts2012_example.md)
  gives one example per class (12), written from the definitions; each
  keys to its class and type with evidence grade A.
- Registered in the Pro app examples, the translations (en, pt), the
  site attribute schema (`designation_system`) and `inst/ATTRIBUTES.md`,
  and the pkgdown reference index. The Pro app reads a system id with an
  underscore in its example names
  (`make_ro_srts2012_example:cernisoluri`).
- Effect: a new key, experimental. No other key changes its result; the
  only change outside the new files is that a declared Romanian notation
  is now read as a notation of today by the WRB, SiBCS, FAO-Unesco and
  Chinese diagnostics (before, the value was unknown and the
  designations decided). No labelled Romanian profiles are held locally:
  the key is tested on the 12 examples and on synthetic profiles just
  inside and just outside its decision points
  (`tests/testthat/test-v09509-ro_srts2012.R`).

## soilKey 0.9.508

A reader for the names and codes of the Slovak soil classification (MKSP
2014 and 2000).

### Labels of the Slovak soil classification: `translate_sk_mksp_label()` (Hugo, 2026-12-09)

- New reader
  [`translate_sk_mksp_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_sk_mksp_label.md)
  for the names and codes of the Morphogenetic Soil Classification
  System of Slovakia (MKSP). The edition in force, MKSP 2014 (SPS, 2nd
  revised edition), is not in hand, so there is no key, no `classify_`
  function and no registry entry (item 1). A name gives the class
  (group, type, subtype, mandatory variety) with the WRB names proposed
  for it, flags and notes.
- The classes are those of Saksa & Fulajtar (2017, *Vedecke prace VUPOP*
  39, Table 1, pp. 65-71): 14 groups, 24 types, 141 subtypes, 67
  mandatory varieties, in `inst/extdata/sk_mksp/mksp2014.csv` (item 2;
  README with the sources). Names are matched with or without diacritics
  and whatever the gender ending of the subtype; a subtype written
  before the type is read, flagged `word_order`; Windows-1250 labels
  read as Latin-1 are recoded (item 10).
- Correspondence (items 3, 4, 7): the WRB 2015 names of the same table,
  a published but unofficial correspondence (the official one is in the
  2014 book), one row per alternative with the condition the prose gives
  (pp. 57-64), converted to WRB 2022 with the 0.9.501 edition tables and
  stored (`mksp2014_wrb.csv`, 330 rows: 306 names, 24 classes printed
  “-”, 3 candidates from the prose: Calcisols and Regosols for the
  Fluvizem, Cambisols for the Pararendzina). No default among
  alternatives; the correspondence comes from the deepest level read
  that has a proposal. Misprints “Hyperskeltic” and “Dytric” are read as
  Hyperskeletic and Dystric; Haplic Andosol (Fulvic/Melanic) has no 2022
  reading of its qualifier (flagged).
- Codes (item 5): SF 2017 prints none; codes are read with the MKSP 2000
  list (pp. 33-37, case-sensitive subtype letters) and flagged
  `code_read_as_2000` under the 2014 edition. Umbrizem, Hortizem,
  Technozem and the 37 new subtypes have no code.
- MKSP 2000 labels (item 6; `mksp2000.csv`, 147 rows): names and codes
  of the 2000 edition go to the 2014 class of the same name; the 12
  subtypes the 2014 list no longer has (the rubified ones, Kambizem
  podzolova, three Cernozem subtypes, Antrozem modalna and prekryvna)
  are read to their type (status `subtype_not_in_2014`); the 2000 group
  of anthropic soils gives both 2014 groups (`ambiguous`). Names checked
  against an OCR of the MKSP 2000 page images, whose text layer drops
  s-, z- and t-caron (item 9).
- The group printed “hygromorfnych” in Table 1 is also read as
  “hydromorfnych” (MKSP 2000, SF 2017 p. 63), flagged (item 8).
- With `pedon`, the profile is classified in WRB 2022 and set against
  the candidates; no candidate or no group is “not tested”. Site columns
  `reference_sk_mksp` and `reference_sk_mksp_edition` are read.
- Readings in `inst/rules/sk_mksp/readings.yaml` (10 items); tests in
  `tests/testthat/test-v09508-sk_mksp.R`; build scripts
  `data-raw/sk_mksp_tables.py` and `data-raw/sk_mksp_wrb2022.R`.
- Effect: before, no reader. All 246 classes of 2014 and all 137 type
  and subtype names and codes of 2000 are read back to their class. On
  the 7 Slovak ISIS profiles (local names, not shipped), 3 labels are
  MKSP names and are read (Cernozem, Ciernica, Hnedozemna Cernozem);
  ISRIC’s WRB group is among the candidates for all 3. The other 4 are
  names of the older Czechoslovak classification (illimerizovana poda,
  luzna poda) and are not read.

## soilKey 0.9.507

A reader for the codes and names of the genetic soil classification of
China (GB/T 17296-2009).

### Labels of the genetic soil classification of China: `translate_cn_genetic_label()` (Hugo, 2026-12-09)

- New reader
  [`translate_cn_genetic_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_cn_genetic_label.md)
  for the codes and Chinese names of GB/T 17296-2009 (*Classification
  and codes for Chinese soil*, SAC). The standard defines no class
  (pp. 1-2): it is a code table, not a key, so there is no `classify_`
  function and no registry entry (decision sheet item 1). A code or a
  name gives the class at all six levels (order, suborder, great group,
  subgroup, family, soil species), with the printed page and flags.
- The whole code table is shipped in `inst/extdata/cn_genetic/` (item
  12; README with the citation): 4207 rows (12 orders, 30 suborders, 60
  great groups, 229 subgroups, 639 families, 3237 soil species), Annex A
  as a 2000 -\> 2009 table (370 rows), the 60-row great-group
  correspondence, the variant list and the name hints. Built by
  `data-raw/cn_genetic_build.py`.
- Codes cut at any level are read to that level; a species code after
  the listed ones is a user extension, read to its family; a 99 code is
  the family’s catch-all; a code whose family does not exist is not read
  (item 10). Codes and names of the 2000 edition are read through Annex
  A: moved species get their 2009 code, deleted classes and cancelled
  codes get no target (item 7). A name used at two levels returns every
  candidate, flagged `ambiguous`, unless `level` is given; the code
  C2131122, printed twice (p. 30), returns both species (item 5).
  Spelling variants come only from an explicit list, flagged (item 8):
  traditional characters, the great group G21 without its bracket, and
  three variants measured on the Guangxi soil-species database.
- Corrections of the standard (item 9): A1221499 read as the catch-all
  其他硅质黄色赤红壤 (misprint, p. 6); glyphs recorded as the page
  images show them (塿, 菴, 滃, 湴, and 墡 in 20 names the text layer
  leaves unmapped); 鳑皮土 (A1351414) flagged uncertain.
- English names (item 6): working names for the 102 orders, suborders
  and great groups (to be replaced by a published source) and 203 of the
  229 subgroups composed from modifier and great group; families and
  species stay in Chinese.
- The great-group correspondence to WRB 2022 and CST 2001 has its
  columns but no candidate (`correspondence_source` “none yet”): Shi et
  al. (2010) and a CST cross-reference table are not in hand, and
  nothing is guessed (item 4). The subgroup name gives hints (salinity,
  gleying …), flagged as inferred from the name (item 2). With `pedon`,
  the profile is classified in CST 2001 and WRB 2022; compatibility is
  “not tested” while the correspondence is empty or the result undecided
  (item 3). Site columns `reference_cn_genetic`,
  `reference_cn_genetic_code` and `reference_cn_genetic_edition` are
  read.
- The ISIS China labels: the comments of `R/cst-benchmark.R`,
  `inst/benchmarks/cst2001_isis.R` and
  `inst/rules/cst2001/readings.yaml` now call the first part of the
  label the CSTC 1991 name (the first CST proposal), not a genetic name;
  scores unchanged (item 11).
- Readings in `inst/rules/cn_genetic/readings.yaml`; tests in
  `tests/testthat/test-v09507-cn_genetic.R`.
- Effect (Guangxi soil-species database, ScienceDB
  <doi:10.11922/sciencedb.385>, not shipped): great-group names 15 of 15
  read (codes agree 15 of 15); subgroup names 27 of 28 read (26 exact, 1
  through a variant); family names 21 of 97 read (9 exact, 12 through a
  variant), soil-species names 29 of 273 (18 exact, 11 through a
  variant); the rest are provincial names absent from the national list.
  Before: no reader.
- `R/cst-readers.R`: the values “gsc” and “genetic” of
  `site$designation_system` declare the horizon notation of the Second
  National Soil Survey (P, W, G), which the CST reads as its Chinese
  notation; a comment and a test now say so. No class label is read from
  that column (a genetic label belongs in `reference_cn_genetic`, read
  only by
  [`translate_cn_genetic_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_cn_genetic_label.md)).
  No code change: CST results and the ISIS benchmark unchanged
  (follow-up c).
- Second Survey names:
  [`translate_cn_genetic_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_cn_genetic_label.md)
  reads 49 old county-level names through the aliases of Tables 1 to 5
  of the Third National Soil Survey’s norm for calibrating soil-type
  names (2023, pp. 27-30; partial examples), shipped as
  `second_survey_aliases.csv`: status `"read_alias"`, flag
  `alias_third_survey`, the note naming the table and page; a
  conditional alias gives its candidates without a default. The README
  notes the Third Survey’s provisional system (not in hand) and the
  norm’s counts of 638 families and 3244 soil species against the 639
  and 3237 of the table as printed (addendum of 2026-12-09). With
  `level`, only old names of that level are read as aliases. Effect on
  the Guangxi database: no label gained with the level given; without
  it, one species label (红土) is read as the old great group 红土 -\>
  红粘土, which is not what the provincial name means there (a species
  of 红壤).

## soilKey 0.9.506

The Cuban soil classification (Nueva version de clasificacion genetica
de los suelos de Cuba, 2015) as the twenty-first system.

### Cuban soil classification: Clasificación de los Suelos de Cuba 2015, `classify_cu2015()` (Hugo, 2026-12-09)

- New system `cu2015` (aliases `cu_2015`, `cuba`, `cuban`,
  `clasificacion_cuba`; order 21 in the registry, experimental):
  [`classify_cu2015()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cu2015.md)
  keys a pedon to the 15 agrupamientos and 40 genetic types of Hernández
  Jiménez et al. (2015, Ediciones INCA), then to the 193 subtypes of the
  type tables and of the summary table, and adds the part of the genus
  the data decide: carbonate leaching (carbonatado, medianamente lavado,
  lavado, sin carbonatos) and éutrico or dístrico, for the types whose
  table names them (cu_2015 items 3, 30 and 31). The genera by parent
  material, the species and the variety are not given. Names in Spanish,
  as printed.
  [`make_cu2015_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cu2015_example.md)
  gives one example per agrupamiento (15); each keys to a subtype, and
  to its genus where the type has one, with evidence grade A.
- The text gives no key. The agrupamientos are keyed in an order
  inferred from the precedences the book itself shows (item 1; pages in
  `inst/rules/cu2015/readings.yaml`): Tecnosoles, Antrosoles,
  Histosoles, Halomórficos, Gleysoles, Vertisoles, Fluvisoles, Alíticos,
  Ferríticos, Ferralíticos, Ferrálicos, Fersialíticos, Pardos
  Sialíticos, Húmico Sialíticos, Poco Evolucionados. Types in the
  printed order, the Gleysoles GV, GNF, GH, GFL (item 2). A profile that
  fits no type stops at its agrupamiento, and one whose adjectives are
  not a listed combination stops at its type: no residual class.
- The main B horizons (`R/diagnostics-cu2015.R`) have decisive and
  confirmatory criteria (item 6): the CEC of the clay (CEC x 100 / clay,
  no organic-matter correction; ferralítico under 20, ferrálico 20 to
  30, fersiálico and siálico above 30; item 7), Al saturation on Al +
  bases and pH KCl (alítico, item 8), Fe2O3 (férrico, item 10), free and
  total iron (fersiálico, siálico). Where free iron is not measured, the
  colour of the B stands in for it, and the evidence grade is then C at
  most, with a warning (item 11). The colour classes of p. 32 and their
  readings (rojo, rojo oscuro, rojo amarillento, amarillo, pardo rojizo;
  item 9) are read in the thickest B row carrying the main code.
- Subtypes (`R/cu2015-subtypes.R`, `inst/rules/cu2015/subtypes.yaml`): a
  closed list (item 3); one qualifier of the A by the precedence
  erogénico, agrogénico, hiperhúmico, húmico, with mullido and arénico
  added (item 5); an undecided adjective is completed both ways and the
  subtype is given only when every completion gives the same one.
  Agrogénico and erogénico need a recorded history (an Ap or a cropping
  land use; an erosion degree of Eg2 or more) and are otherwise absent,
  with a warning (item 23); compactado needs the penetration resistance
  (item 24).
- The diagnostic-profile formula of the book (pp. 36-37) is written from
  the data in `trace$perfil_diagnostico` and a warning line (item 4);
  diagnostic codes written in an input designation are never read as
  proof.
- 38 readings in `inst/rules/cu2015/readings.yaml`: the 32 items of the
  reading sheet and 5 readings of the implementation (items 33-37), all
  accepted by Hugo on 2026-12-09, and a finding (item 38): the adjective
  combinations of real profiles the closed list lacks. An EC measured,
  or bounded, below 15 dS/m rules the sálico out whatever the soluble
  salts (item 13). The agrogénico thresholds of 20 mm and 1.40 g/cm3 are
  soilKey’s, flagged; a subtype resting on them is graded C at most
  (item 34).
- Shared files: `NAMESPACE` (two exports), `inst/i18n/translations.yaml`
  (`classify.sys_cu2015`, `classify.edition_cu2015`,
  `classify.level_groupings`, `classify.level_genera`, en and pt),
  `inst/shiny/classify_app_pro/R/utils_ui.R` (the 15 examples in the
  app), `_pkgdown.yml` (a reference section).
- Effect: no existing classification changes;
  [`soilkey_systems()`](https://hugomachadorodrigues.github.io/soilKey/reference/soilkey_systems.md)
  lists one more system, and
  [`classify_all()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_all.md)
  runs it only when asked. On the 22 Cuban profiles of ISIS, 21 reach an
  agrupamiento, 15 a type and 1 a subtype and its genus; 9 have evidence
  grade A and 13 grade C (the Halomórficos or another earlier class
  undecided, or free iron read from the colour in 6). 11 stop at the
  type because their adjectives are a combination the text does not list
  (item 38). No agreement is scored: the profiles carry names of the
  1975 classification and no sourced table to the 2015 names exists
  (item 32).

## soilKey 0.9.505

The Australian Soil Classification: the last decisions of 2026-12-09
(items 15, 16 and 18, and the Eutrophic Kurosols).

### ASC: decisions of 2026-12-09, group 3 (items 15, 16, 18; Kurosols Eutrophic)

- **ESP of very low charge is undecided (item 18).** Where the CEC (the
  effective CEC where that is the denominator) is 3 cmol(+)/kg or less
  and/or exchangeable Na is 0.3 or less, the glossary (ESP, p. 129)
  advises against computing an ESP, as it would be “quite misleading” as
  an indicator of sodicity, and gives no verdict. Such a horizon now has
  no ESP and its sodicity is undecided. Either limit alone is enough, as
  the printed text writes “and/or” (Hugo, 2026-12-09, following the
  printed text). Up to 0.9.499 a horizon was set apart only when both
  limits held, and it was then read as not sodic; a horizon with Na 0.3
  or less and a larger CEC had its ESP computed. This reaches the
  Sodosol order gate, Natric and Magnesic-Natric, the ESP great groups
  of the Sodosols, the Sodic subgroups, the Hydrosols’ Sodosolic great
  group, the hypersodic solum and Episodic subgroups of the Vertosols (a
  low-charge horizon there may hold any ESP, no longer ESP 0). An
  undecided sodic test in a profile with such a horizon carries a note
  in the result and the trace. The denominator is unchanged and is the
  glossary’s: the effective CEC (method 15J1) where the pHw is 5.5 or
  less (“around 5.5 or less”). Four examples of
  [`make_asc3_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_asc3_example.md)
  (dermosols, kandosols, ferrosols, calcarosols) keep their names but go
  from grade A to C: their B horizons have Na 0.3 or less, so their
  sodic subgroups are undecided.
- **No base-status class over the major part of the B2t or B2: the name
  stops (item 16).** The thickness-weighted mean of 0.9.499 (item 14) is
  withdrawn: when the base status of the window spreads over the classes
  and none covers its major part (glossary “Major part”, p. 135),
  Dystrophic, Mesotrophic and Eutrophic all fail, the name stops at the
  suborder (the great group for the Sodosol and Hydrosol subgroups), and
  the engine records the stop (item 8). The text gives no class for it,
  and a level with no suitable class “is not applied”, code ZZ
  (“Operation and nomenclature”, step 5 and the codes, pp. 8-9; Appendix
  1, p. 155). The glossary’s “Weighted average” is a term of its own,
  used only where the text prints it. Item 14 of 0.9.499 is withdrawn by
  this decision (Hugo, 2026-12-09: item 16 prevails over item 14).
- **ESP great groups of the Sodosols read the same way (item 16, audit
  B5 reviewed).** Subnatric, Mesonatric and Hypernatric (and their
  Mottled forms) hold only over the major part of the upper 0.2 m of the
  B2t (p. 101). An upper B2t whose ESP spreads over the classes with
  none over its major part fits none and the name stops at the suborder
  (ZZ, recorded); one left open by a horizon of unknown ESP, or of very
  low charge, is undecided. The thickness-weighted ESP of 0.9.495 (audit
  B5, 2026-12-08) is withdrawn by the same decision (item 16 prevails).
- **Kurosols, Eutrophic: no calcareous clause.** The Kurosol page writes
  “the major part of the B2t horizon is eutrophic” with no clause on
  calcareous B and BC horizons (p. 75), unlike the other orders. The
  Kurosols’ Eutrophic now follows the text
  (`base_status_asc(..., calcareous_clause = FALSE)` in
  `great-groups/kurosols.yaml`); up to 0.9.499 a calcareous or
  unrecorded B or BC could rule it out or leave it undecided.
- **Base-status window (item 15): no change.** The window stays the
  whole B2t (Kurosols p. 75, Chromosols p. 37, Sodosol subgroups p. 102)
  or B2 (Dermosols p. 43, Ferrosols p. 49, Hydrosols p. 64, Kandosols
  p. 69); Appendix 4 (p. 169) puts the cations in the major part of the
  B2 and the ESP in its upper 0.2 m. `inst/rules/asc3/readings.yaml` now
  says so as a reading, not an open question.
- Readings updated in `inst/rules/asc3/readings.yaml` (“Sodic and ESP”,
  “Great groups of the B2t and B2”, “Sodosol great groups”). Tests in
  `tests/testthat/test-v09505-asc.R`; the old tests of item 14, audit B5
  and the low-charge order are updated with a comment naming the item.
- **Effect (release/0.9.499 -\> 0.9.505; NatSoil 9,703 and SALI 5,716
  pedons).** Names: NatSoil 36 change, SALI 18. Orders: NatSoil 11 and
  SALI 4 go from Sodosol to Chromosol (the Sodosols now undecided before
  them, so grade C); of these, the surveyors had Sodosol in 4 NatSoil
  and 3 SALI and Chromosol in 1 NatSoil, so order agreement goes NatSoil
  4,294 -\> 4,291 and SALI 2,168 -\> 2,165. The rest are great groups
  and subgroups: the Kurosols that gain Eutrophic (NatSoil 4, SALI 2),
  the great groups item 14 gave that are withdrawn (NatSoil 5, SALI 1,
  the latter a Mesotrophic Red Ferrosol that agreed with the surveyor),
  the ESP great groups that stop or move. Grades: NatSoil 123 A -\> C
  and 1 C -\> A; SALI 30 A -\> C and 2 C -\> A. Results with a new
  undecided class: NatSoil 540 (first at the order 194, great group 44,
  subgroup 302), SALI 272 (66, 33, 173). Recorded great-group stops:
  NatSoil 61 -\> 62, SALI 67 -\> 69. Book tables, compared / agreement /
  decided / decided agreement: NatSoil order 9,700 / 44.3 % / 1,329 /
  74.4 % -\> 9,700 / 44.2 % / 1,173 / 74.6 %; suborder 3,730 / 76.4 /
  710 / 95.6 -\> 3,727 / 76.3 / 597 / 95.6; great group 2,713 / 33.2 /
  419 / 77.3 -\> 2,710 / 33.1 / 383 / 76.5; subgroup 875 / 33.1 / 20 /
  25.0 -\> 872 / 33.1 / 20 / 25.0. SALI order 5,716 / 37.9 / 1,095 /
  83.9 -\> 5,716 / 37.9 / 1,046 / 84.5; suborder 2,072 / 83.1 / 633 /
  91.8 -\> 2,069 / 83.0 / 598 / 91.5; great group 1,267 / 40.3 / 355 /
  73.0 -\> 1,265 / 40.4 / 330 / 73.9; subgroup 482 / 41.1 / 2 / 100
  unchanged. Order agreement counting the Arenosols: NatSoil 46.1 %
  unchanged, SALI 39.7 -\> 39.6 %. All assertions of the book’s ASC
  chapter hold on these results.

## soilKey 0.9.504

The Dutch soil classification (De Bakker and Schelling, 1989) as the
twentieth system.

### The Dutch soil classification: `classify_nlsc1989()` (Hugo, 2026-12-09)

- New system `nlsc1989` (aliases `nl_bodem`, `nl`, `netherlands`,
  `dutch`): De Bakker and Schelling (1989), *Systeem van
  bodemclassificatie voor Nederland*, 2nd ed., keyed on chapter 6 (steps
  1-63), with each change of the 2024 field handbook (WOt-technical
  report 273, table 2.11) taken or refused as the decision sheet records
  (`inst/rules/nlsc1989/readings.yaml`, items 1-28). Five orders, 13
  suborders, 23 groups and 59 subgroups: the 58 of 1989 and the
  beekvaaggronden of 2024 (5.2.1.2, point code 5h; item 4). The
  krijteerdgronden of 2024 are not keyed (item 3); step 34
  (moerpodzolgronden met een zanddek, 2l), missing in 2024, is kept
  (item 5).
- [`classify_nlsc1989()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_nlsc1989.md)
  returns the Dutch plural names, an English gloss (`levels$name_en`)
  and the point code of the subgroup (`levels$point_code`, e.g. `5p`).
  The last class of each list is the negation of those before, so an
  undecided criterion stops the name (item 27).
  [`make_nlsc1989_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_nlsc1989_example.md)
  gives one profile per order and ten subgroup examples (15 in the app’s
  list);
  [`nlsc1989_correspondence()`](https://hugomachadorodrigues.github.io/soilKey/reference/nlsc1989_correspondence.md)
  gives the documented correspondence of the subgroups with the main
  units of the 1:50 000 map legend (2024 sec. 4.3.1) and the WRB groups
  of table 2.12, never used to classify (item 24).
- Horizon letters as evidence (item 18, a documented exception to the
  general rule, for this system only): when colour is not recorded, a Bh
  or Bs below 20 cm stands for a distinct podzol B, a g for rust, an Eg
  for a grey E and a Bw for a vorstvaaggrond; likewise the ripening of a
  C from its i (item 15), the humus form of the podzol B from its h
  (item 19) and the iron coatings from y and e (item 17). A measured
  value beats the letter; any decision that rests on a letter caps the
  evidence grade at C and the result names the reading in its warnings.
  A and B horizons are read as ripe (the i marks unripe C horizons
  only): noted, no grade cap.
- The point code is the subgroup part only; the deposit prefix (M, R …,
  as in R5p) is deferred.
- Organic-matter classes as straight lines in the triangle of 2024
  fig. 2.1 (item 14; the moerig line reproduces the formula of p. 15);
  organic matter from `loi_pct`, else `oc_pct` x 1.724; a recorded class
  prevails.
- Six new horizon attributes (section “Dutch system”):
  `organic_matter_class_nl`, `texture_class_nl`, `ripening_class_nl`,
  `iron_coatings_nl`, `podzol_b_humus_nl`, `disturbed_layer`.
- Registered in the systems registry (order 18), the app’s example list
  and the translations (en, pt).
- Effect: a new, experimental system; no other system changes. Result on
  the 51 example profiles of the 1989 book, encoded from their printed
  descriptions: 25 of 51 key to the book’s subgroup; the others stop at
  a higher level where the description leaves a criterion undecided, and
  none keys to a wrong order. With the omitted data supplied (lutum or
  ripening of a layer, iron coatings, Mn concretions, CaCO3 of the rock,
  the content of a transitional layer), 49 of 51. Known differences: the
  gooreerdgrond, whose Ap of 10YR 3/2 meets the brown colours of table
  2.6, keys as a bruine beekeerdgrond (4h; the key’s result is kept),
  and the vlakvaaggrond is a beekvaaggrond under item 4. No labelled
  Dutch data are available locally, so there is no benchmark yet.

## soilKey 0.9.503

The Austrian soil classification (Oesterreichische Bodensystematik 2000,
revision of 2011) as the nineteenth system.

### The Austrian soil classification: `classify_oebs2011()` (Hugo, 2026-12-09)

- New system `oebs2011` (aliases `oebs`, `at_oebs`, `oebs2000`,
  `austria`): the Oesterreichische Bodensystematik 2000 in its revision
  of 2011 (Nestroy et al., Mitt. Oesterr. Bodenkundl. Ges. 79), keyed in
  the couplet order of the only Austrian key, that of 2002 (Wagner et
  al., Heft 67, couplets 1-61), each couplet rewired to the classes,
  types and thresholds of 2011 (decision sheet item 1; the 35
  differences between the two books and the 24 decisions in
  `inst/rules/oebs2011/readings.yaml`). The 61 couplets are written as
  one first-match list of 71 exits, each carrying the couplets of its
  path (`key.yaml`); the numbers are in `thresholds.yaml`, each with its
  page.
- Two orders, 13 classes, 46 types and 73 subtypes. The subtype is given
  where its criterion is measured or recorded (carbonate in the upper
  100 cm, humus form from the forest floor described, Rumpf-, Brauner,
  Relikt-, podzolic, frost forms, Halden- and Planieboden, anmoorig and
  Torf-); the varieties are open lists and are not keyed. The qualifiers
  the key itself sends profiles to (vergleyt, pseudovergleyt, anmoorig)
  are in `qualifiers$oebs_qualifiers`; the horizon read for each layer,
  with its depth from the mineral top, in `qualifiers$oebs_horizons`.
- The OeBS horizon notation (L F H M T A B C E G P S Y with their
  suffixes, `inst/rules/oebs2011/horizons.yaml`) is read only where
  `site$designation_system` declares it (oebs, OeBS 2011, AT, Austria,
  Oesterreichische Bodensystematik, Bodensystematik 2000 or 2011; item
  14). Other profiles, and declared rows the reader cannot read, are
  read through the KA5 horizon recogniser mapped to the OeBS horizons;
  its numbers stand in where the OeBS prints none (P and S, B), and the
  evidence grade is then C at most (item 12).
- Missing data follow Hugo’s rules: Hochmoor or Niedermoor without the
  water supply or the kind of peat, Dy, Gyttja or Sapropel without the
  sediment named, Typischer or Reliktpseudogley without the water regime
  are left undecided between their candidates, with the class when they
  share it (items 15, 18). A measured value beats the letter: OM decides
  an Ai, rust and reduction colours decide Go, Gr and Go,r (items 5,
  11).
- Readings settled on 2026-12-09 (follow-ups): gypsum is read as a field
  observation in the purity of the rock: with no sign of gypsum recorded
  (no visible gypsum, no gypsum suffix such as the OeBS cs or a y after
  a master, no evaporite in the lithology), CaSO4 not measured counts as
  absent and the result says so; a sign of gypsum without a measurement
  leaves pure carbonate (or sulphate) rock undecided; a measured CaSO4
  always decides. A loose C counts as the substrate; a layer is
  technogenic at 50 % artefacts, soilKey’s line and not the text’s, and
  a Deponieboden resting on it is graded C at most; the cap of the KA5
  route applies only to exits that test horizons, so Dy, Gyttja and
  Sapropel keep their grade.
- [`make_oebs2011_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_oebs2011_example.md)
  gives one profile per type in the OeBS notation.
- New site attribute `water_regime_oebs` (section “Austrian system
  (OeBS)”): the step of the OeBS water-regime scale, which separates the
  Reliktpseudogley from the Typischer Pseudogley (item 18).
- The KA5 no longer takes a declared “Bodensystematik 2000” (or 2011) as
  its own notation: it is the Austrian one.
- The Pro app lists the 46 Austrian examples.

### KA6 symbols in the KA5 reader (Hugo, 2026-12-09, KA6 sheet item 19 b)

- The KA6 `Dh` (compost or garden material) is read as the KA5 `Ex`, one
  to one. In a profile declared KA6, a bare `E` or `M` (no prefix, no
  suffix) is left unread with a note, since the KA6 E is eluvial and its
  M is floodplain material, not the Esch and colluvium of the KA5. `Au`
  stays unread until the KA6 book is read.

- Effect: a new system, so no existing classification changes, except
  two narrow cases in the KA5: a profile declared “Bodensystematik 2000”
  (or

  2011. is no longer read as KA5 (its designations now read through the
        KA5 data route, as for any other declared notation); and in a
        profile declared KA6, a bare E or M no longer opens the Esch
        (Plaggenesch) or the Kolluvisol, while Dh now does what Ex did.
        No loader of soilKey writes either declaration, so the
        benchmarks do not move.

## soilKey 0.9.502

The Polish soil classification (Systematyka gleb Polski, 6th edition,
2019) as the eighteenth system, with the readings Hugo accepted on
2026-12-09.

### Polish soil classification: Systematyka gleb Polski, 6th ed. (2019), `classify_sgp6()` (Hugo, 2026-12-09)

- New system `sgp6` (aliases `pl_sgp6`, `sgp`, `poland`, `polish`,
  `systematyka`; order 18 in the registry, experimental):
  [`classify_sgp6()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sgp6.md)
  keys a pedon to the 9 orders and 30 types of chapter 4 (pp. 55-70),
  then names the subtypes of the type with the rules of pp. 15-16 and
  adds the computable varieties of chapter 5 (pp. 73-77) as an additive
  level (as the KA5 key does). The genus (rodzaj) and species (gatunek)
  are not given (pl_sgp6 item 2).
  [`make_sgp6_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_sgp6_example.md)
  gives one example per order, plus the rusty soils (10 in all); each
  keys to its class with evidence grade A.
- The diagnostics of SGP6 are functions of their own
  (`R/diagnostics-sgp6.R`, `R/diagnostics-sgp6-horizons.R`): the
  horizons mollik, umbrik, arenimurszik, antrik, hortik, albik, eluwik,
  argik, kalcik, kambik, siderik, rubik, spodik, wertik, fragipan,
  placik, orsztyn; the organic materials (fibric, hemic, sapric,
  murszik, limnic: gyttja, muck, lake marl); fluvial, deluvial and
  coarse material; the artefacts and anthropogenic layers; gley and
  stagnic gley, reducing conditions, slowly permeable layers, salinity,
  sodicity, sulfidic and thionic material. They reuse soilKey’s WRB
  layer readers (the WRB 2022 redox reading of gleyic and stagnic
  layers, the vertic layer status, Munsell hue units, the texture
  triangle), not the WRB 2022 diagnostics as they are (item 1).
- The Polish horizon notation (pp. 19-22, A17-A21;
  `R/designation-sgp6.R`, `inst/rules/sgp6/horizons.yaml`) is read when
  `site$designation_system` declares it (`pl_sgp6`, `sgp`, `sgp6`,
  `ptg`, `polish`, `polska`) or a designation carries a sign only it
  writes (gg, Lc, Ll, Lm, Au, Bo, Ofh, pl, @, ^, \#); a profile that
  also carries a sign of another notation is mixed and its Polish
  readings are undecided; never from the country (item 9).
- Subtypes: the 183 subtypes of the 30 types
  (`inst/rules/sgp6/subtypes.yaml`) with their kind (priority, whose
  name replaces the type name and counts as one of the two; equivalent;
  typowe, never combined; supplementary). Two subtypes at most are
  named; a third goes to the varieties in brackets. Pairs that cannot be
  combined follow the table `exclusive` of the same file, read from the
  definitions and prepared for Hugo’s approval (items 4 and 5).
- Varieties: 60 (entries 3-62; the English summary says 61); 38 are
  computed, 22 need data soilKey cannot hold and are not implemented
  (item 41). The symbols `or` and `zr` printed twice (pp. 73-77) get
  distinct ids `or`/`orn` and `zr`/`zrz`; the Polish name is printed
  (item 6). A buried soil is classified with the whole profile; a cover
  of 10-50 cm is the variety pz, and in anthropogenic and deluvial soils
  the buried soil is the variety b followed by its own type code (item
  7).
- The readings of the 41 items of the reading sheet, accepted by Hugo on
  2026-12-09, are in `inst/rules/sgp6/readings.yaml` and in the comments
  of the code with their pages: depths from the mineral surface (item
  8); the 12 % or 20 % Corg threshold by measured saturation, else by
  designation (item 10); peat classes from fibre or von Post before the
  designation (item 11); the mollik means over 0-30 cm (item 12); only
  base saturation recorded leaves mollik vs umbrik undecided (item 13);
  dry colour = moist value + 1, flagged (item 14); the PTG 2008 texture
  classes from the digitised triangle (item 22); the parent colour from
  the nearest C or BC (item 24); two hue pages for the rubik (item 25);
  secondary carbonates of the chernozems by data or a k suffix, a
  description ending above 150 cm undecided (item 29); the water table
  of the pm subtypes (item 34); the predominant pHw of the black earths
  as more than 50 % of 0-100 cm (item 35); mady need a recorded Holocene
  setting (item 36); the reactive artefacts (item 39); and the others
  listed there.
- The 8 follow-up questions of the implementation, settled by Hugo on
  2026-12-09, are readings 42-49 of `readings.yaml`: the table of
  subtypes that cannot be combined (p. 16), the variety symbols printed
  twice and the count of 60 against the summary’s 61 (pp. 73-77), a
  priority subtype counting as one of the two (pp. 15-16), the naming
  order of the peat soils and the pair wy/ck, slg and slo dropped under
  a deeper gley variety (p. 74), bxx from the buried part keyed again
  (pp. 16-17, 74), torfiaste only from recorded peat (pp. 34-35, 63),
  all as implemented; and salinity not measured read as undecided
  (pp. 51-52).
- New horizon attributes `ph_saturation_extract` (pHe) and `sar` (SARe),
  read by the SGP6 salinity and sodicity (pp. 51-52; ESP stands in for a
  missing SAR, item 40). Salinity is a measurement: where ECe (and pHe
  and SARe or ESP where the criterion needs them) is not recorded, the
  varieties zasolone, slono-sodowe and sodowo-alkaliczne are undecided,
  not absent, unless a measured value already decides them (Hugo,
  2026-12-09, follow-up 8); new site attribute `technic_layer_building`
  (the technic hard layer is part of a building, p. 58, item 39);
  `designation_system` accepts `pl_sgp6`, `sgp`, `sgp6` and `ptg`.
  `inst/ATTRIBUTES.md` regenerated.
- Registered in the app (national examples, one per order and the rusty
  soils) and in the English and Portuguese catalogue
  (`classify.sys_sgp6`, `classify.edition_sgp6`).
- Effect: no system changes its classes (no shared key code was
  touched). No labelled SGP6 profiles exist locally, so no agreement can
  be measured. The 10 examples and 52 synthetic boundary profiles (81
  keyings in the tests) all reach an order and a type; 20 of the 30
  types are reached; 74 keyings have evidence grade A and 7 grade C
  (provisional), each past a class the profile genuinely leaves
  undecided (5 past CC in descriptions ending above 150 cm, item 29; one
  past P and L in a description ending 95 cm below the mineral surface;
  one past SN with a surface layer of no texture). Every keying leaves
  the three salinity varieties (zs, ss, sd) undecided, since none of
  these profiles records ECe; besides them, 8 keyings leave a subtype or
  variety undecided (the antrik variety kz where soil fauna is not
  recorded, item 18, 7 times; og once). Reading salinity as undecided
  instead of absent changed no name, type or grade of the 81 keyings and
  none stops at a higher level (80 reach the subtype, 1 the type, as
  before); undecided subtypes and varieties rose from 8 to 251 (the 243
  added are zs, ss and sd). 14 keyings carry a flag of a reading that
  treats something not recorded as met (the albik criteria 3-4 read from
  an E designation, item 28).

## soilKey 0.9.501

Correspondence tables between the WRB editions and the label reader
[`translate_wrb_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_wrb_label.md),
with the decisions of 2026-12-09.

### WRB editions: correspondence tables and `translate_wrb_label()` (Hugo, 2026-12-09)

- New tables in `inst/extdata/wrb_correspondence/` (CSV, with a README):
  the steps 1998-2006, 2006-2007, 2007-2014, 2014-2015 and 2015-2022 for
  the Reference Soil Groups and the qualifiers, and the direct tables
  from each of WRB 1998, 2006, 2007, 2014 and 2015 to WRB 2022. Each
  direct row gives a WRB 2022 candidate, whether it is the default, the
  conditions along the path, the flags `ambiguous`, `inferred` (from the
  texts), `inferred_from_isis` and `unresolved`, and the page of every
  step. `resolvers.csv` lists the qualifiers of an old name that point
  to one candidate, `aliases.csv` the misprints read, `codes.csv` the
  codes of each edition and whether each is unique. Built by
  `data-raw/wrb_correspondence_build.py` from the work tables.
- Cleaning of the work tables (corr items 4 to 6): the duplicate
  Albeluvisols -\> Gleysols row dropped; Leptosols -\> Kastanozems and
  Calcisols added for 1998; Aricic, Hypogyspic and Thaptic read as
  misprints; Petroferric read as Petroplinthic; Hypoduric and Endoduric
  left unresolved (not defined in 1998); 2006 Lixic read with CEC \< 24;
  Ombric and Rheic of 1998 read with the 2006 meaning and flagged; the
  1998 Dystric and Eutric left unresolved (both candidates); Solodic not
  translated to Columnic; 179 qualifiers whose name stayed but whose
  diagnostic changed now `same_name_changed_criteria`, with the
  diagnostic named.
- 21 rows of the 2015-2022 step added after the ISIS check, flagged
  `inferred_from_isis` (apart from `inferred`, which marks targets
  inferred from the texts): every group keyed after the Plinthosols may
  become a Plinthosol (WRB 2022 p106, any plinthic, pisoplinthic or
  petroplinthic horizon starting \<= 100 cm), and Ferralsols may become
  Acrisols, Lixisols, Alisols or Luvisols (2022 p110, delta pH replaces
  geric properties in the argic exception). The Plinthic, Pisoplinthic
  and Petroplinthic resolvers rest on them; a resolver changes only the
  default, and the old group stays among the candidates (a Pisoplinthic
  Alisol: Plinthosols by default, Alisols a candidate).
- New `translate_wrb_label(label, from, pedon = NULL)`: reads a name of
  WRB 1998, 2006 (also “WRB06”), 2007, 2014 or 2015 in that edition’s
  syntax (prefix forms such as “Calcari-”, suffixes or supplementary
  qualifiers in brackets, specifiers, RSG codes, qualifier codes when
  unique in the edition, misprints, group names glued to a qualifier),
  and returns the WRB 2022 candidates, the default, the qualifier that
  chose it, a WRB 2022 name built from the default group’s lists, the
  flags and notes. A split is resolved from the full name: Abruptic
  Stagnic Albeluvisol -\> Planosols, Umbric Albeluvisol -\> Umbrisols,
  Technolithic Leptosol (2015) -\> Technosols. Stagnic alone does not
  resolve the Albeluvisols: the default stays Retisols, with Stagnosols
  a candidate (ISRIC named all 3 Stagnic Albeluvisols of ISIS Retisols
  in 2022). With `pedon`, it classifies the profile with
  [`classify_wrb2022()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_wrb2022.md)
  and reports “compatible”, “not compatible” or “undecided”. Vectorised
  and cached by label.
- [`wrb06_code_to_rsg()`](https://hugomachadorodrigues.github.io/soilKey/reference/wrb06_code_to_rsg.md)
  reads the WRB 2006 table; the return is unchanged (the default target,
  singular names, NA for unknown codes). Its help now says AB has
  conditional targets (Retisols by default; Stagnosols, Planosols,
  Umbrisols or Gleysols).
- Benchmarks tell an edition change from a key error: AfSP sites carry
  `reference_wrb_edition = "2006"` and `reference_wrb06_code`;
  [`benchmark_afsp()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_afsp.md)
  returns `edition`, `disagreement` per profile (“agree”,
  “edition_change”, “key_or_data”) and `n_edition_change`;
  [`benchmark_isis()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_isis.md)
  returns `isric_wrb_candidates_2022` and `wrb_edition_compatible` for
  profiles whose latest ISRIC name is older than 2022; LUCAS sites carry
  `reference_wrb_edition` when the CSV records it.
- [`benchmark_lucas_2018()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_lucas_2018.md)
  reads the ESDB code AB (Albeluvisols), and any code its table lacks,
  through the WRB 1998 table (the Retisols) instead of dropping it;
  [`soilgrids_wrb_lut()`](https://hugomachadorodrigues.github.io/soilKey/reference/soilgrids_wrb_lut.md)
  and the SoilGrids class names read the 2006 Albeluvisols through the
  2006 table instead of a hard-coded RT.
- Effect, ISIS (756 older labels of the 481 profiles ISRIC also named in
  2022). Independent result, the tables as built from the texts: ISRIC’s
  2022 group is among the candidates for 741 (98.0 %) and equals the
  default for 715 (94.6 %); reading the old group name as the 2022 name,
  as before this version, matches 708 (93.7 %). With the rows and the
  Stagnic decision that this check led to, 754 (99.7 %) and 735 (97.2
  %), an in-sample figure on the same profiles. AfSP: of 3360 WRB06
  names, 3348 have their group read; a qualifier of the name decides the
  default in 139; 93 defaults rest on `inferred_from_isis` rows. LUCAS
  2018: 400 of 18984 points on ESDB AB had no reference and now have one
  (Retisols): 18389 -\> 18789 points with a reference group. SoilGrids:
  the class table is unchanged.

## soilKey 0.9.500

The Technosols key of WRB 2022 as worded, with the Technic, Hypertechnic
and Prototechnic qualifiers, a readings file for the WRB key, and
benchmarks that count profiles with no horizons apart from errors (Hugo,
2026-12-09).

### WRB 2022: the Technosols key as worded (Hugo, 2026-12-09)

- [`technic_features()`](https://hugomachadorodrigues.github.io/soilKey/reference/technic_features.md),
  the test of the Technosols, now follows the key of WRB 2022 Chapter 4
  (p. 97) criterion by criterion. Until 0.9.499 it tested only 1.a.i
  (\>= 20 % artefacts in the upper 100 cm), a geomembrane starting \<=
  100 cm and technic hard material starting \<= 5 cm, the WRB 2014/2015
  rule. New or changed:

  - 1.a.i: the weighted average of artefacts runs to 100 cm or to a
    limiting layer (Ch 2.1, rule 8), whichever is shallower.
  - 1.a.ii: a layer \>= 10 cm thick, starting \<= 50 cm, with \>= 80 %
    artefacts (weighted average; it may span several horizons or part of
    one).
  - 1.b: no layer containing artefacts that qualifies as an argic,
    duric, ferralic, ferric, fragic, hydragric, natric, nitic,
    petrocalcic, petroduric, petrogypsic, petroplinthic, pisoplinthic,
    plinthic, spodic or vertic horizon starting \<= 100 cm, unless
    buried (designation suffix `b`, Annex 3 Table 10.2, read by the new
    `.wrb_buried_layers()`). An undecided horizon leaves 1.b undecided
    only if the layers it could be in hold artefacts.
  - 1.c: no limiting layer starting \<= 10 cm unless it consists of
    artefacts (technic hard material).
  - 2: technic hard material (\>= 95 % cover, i.e. continuous or with \<
    5 % free space, Ch 3.3.18, p. 93, or an asphalt or concrete
    designation) counts starting \<= 100 cm (argument
    `hardmaterial_max_top_cm`, default now 100, was 5). New arguments
    `layer_min_pct`, `layer_min_thickness_cm`, `layer_max_top_cm` and
    `limiting_max_top_cm`; `evidence$criteria` gives the answer of each
    criterion.

- Artefacts are a field observation, so an amount not recorded is read
  as none; technic hard material and geomembranes “also fulfil the
  diagnostic criteria of artefacts” (Ch 3.3.2, p. 85) and are read the
  same way. The layers so read are named in the result’s `notes`. A
  profile with nothing technic recorded is therefore no longer undecided
  for the Technosols (it was undecided almost always), and the
  Technosols leave `$ambiguities`.

- The Technic qualifier follows WRB 2022 Chapter 5 (p. 148): \>= 10 %
  artefacts (by volume, weighted average) in the upper 100 cm or to a
  limiting layer, whichever is shallower. Until 0.9.499 it was the WRB
  2014/2015 reading: \>= 20 % in the upper 100 cm, or a geomembrane
  starting \<= 100 cm, or technic hard material near the surface. The
  2022 definition names neither a geomembrane nor technic hard material,
  so neither is a path of its own: technic hard material is a limiting
  layer and ends the window (a soil with it near the surface is a
  Technosol by item 2 and takes Ekranic), and a geomembrane counts only
  through the artefacts recorded in its layer. Artefacts not recorded
  are read as none, as for the Technosols, and named in `notes`.
  `qual_technic()` takes the threshold as `min_pct` (Hypertechnic 20 %,
  Prototechnic 5 %, same wording; the subqualifiers are not built yet).
  It no longer goes through
  [`technic_features()`](https://hugomachadorodrigues.github.io/soilKey/reference/technic_features.md),
  so 1.a.ii, 1.b and 1.c of the Technosols do not reach it. Reductic,
  which needs Technic, follows.

- The readings above (artefacts, technic hard material and geomembranes
  not recorded read as absent; “consisting of artefacts” in 1.c read as
  technic hard material; the Technosols undecided when a horizon of 1.b
  is undecided in layers with artefacts; buried layers; the Technic
  qualifier) are in the new `inst/rules/wrb2022/readings.yaml`, in the
  format of the other systems’ readings files (Hugo’s decisions,
  2026-12-09).

- The Leptosols were checked: WRB 2022 (p. 99) names continuous rock
  only, and
  [`leptic_features()`](https://hugomachadorodrigues.github.io/soilKey/reference/leptic_features.md)
  does not read technic hard material; a soil with technic hard material
  starting \<= 25 cm now keys to the Technosols, before the Leptosols.

- [`make_technosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_technosol_canonical.md):
  the fill’s bulk density below 35 cm is 1.55 and 1.60 (was 1.65 and
  1.70, which with its massive structure read as a fragic horizon and
  so, under 1.b, excluded the soil), and carbonates, gypsum, ferric
  nodules and oxalate Fe and Al are recorded (0, 0, 0, about 0.2 and 0.1
  %) so that 1.b is decided. Its WRB name is unchanged.

- Hypertechnic (jt, \>= 20 %) and Prototechnic (qt, \>= 5 %), the
  subqualifiers WRB 2022 defines under Technic (Ch 5, p. 148), are new
  (`qual_hypertechnic()`, `qual_prototechnic()`). Ch 4 lists neither;
  Technic stands as Technic/Kalaic among the supplementary qualifiers of
  31 groups. Hypertechnic fulfils every criterion of Technic, so it is
  an optional subqualifier (Ch 2.3, rule 1, p. 26) and replaces Technic
  where it applies (`.wrb_optional_subqualifiers`). Prototechnic
  deviates from Technic, so it is a mandatory one (rule 3; Ch 2.3.2,
  p. 29): it is named in Technic’s place, before Kalaic, where Technic
  fails and it applies (new `.wrb_mandatory_subqualifiers`, read by the
  name builder). Both sort as Technic among the supplementary
  qualifiers. The reading is in `inst/rules/wrb2022/readings.yaml`.

### WRB 2022: Neocambic/Neobrunic in the Luvisols

- The supplementary qualifiers of the Luvisols
  (`inst/rules/wrb2022/ qualifiers.yaml`) list Neocambic/Neobrunic
  between Aric and Columnic, as the key does (Ch 4, p. 122).
  `qual_neocambic()` and `qual_neobrunic()` already existed.
- `data-raw/wrb2022_ch4_lists.py`, which reads the lists off the WRB
  2022 text, dropped the pair because p. 122 prints it with the space
  before the slash (“Neocambic /Neobrunic”); it now joins it, and
  `qualifiers.yaml` is the regenerated file (only the Luvisols list
  differs from 0.9.498).

### Benchmarks: profiles without horizons counted apart

- The benchmark functions skip the profiles that have no horizons and
  count them apart, instead of counting the refusal of `classify_*()` as
  a classification error:
  [`benchmark_isis()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_isis.md)
  (attributes `n_no_horizons` and `no_horizons`, the codes),
  [`benchmark_afsp()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_afsp.md),
  [`benchmark_bdsolos()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_bdsolos.md)
  (`config$n_no_horizons`),
  [`benchmark_lucas_2018()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_lucas_2018.md),
  [`benchmark_natsoil()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_natsoil.md),
  [`benchmark_sali()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_sali.md),
  [`benchmark_npdb()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_npdb.md),
  [`benchmark_nsd()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_nsd.md),
  [`benchmark_redape()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_redape.md),
  [`benchmark_run_classification()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_run_classification.md)
  and
  [`benchmark_wrb_vs_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_wrb_vs_usda.md)
  (element `n_no_horizons`); a verbose run says how many it skipped.
  [`benchmark_unified()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_unified.md)
  and
  [`run_all_benchmarks()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_all_benchmarks.md)
  get it through these. `classify_*()` still stops on such a profile
  (error class `soilKey_no_horizons`). Internal helper
  `.benchmark_drop_no_horizons()` (R/benchmark-no-horizons.R).

### Effect

- Effect (0.9.498 -\> 0.9.500): package examples (57 makers), WRB names
  and reference soil groups changed 0 -\> 0; the Technosols test went
  from undecided to failed in 47 examples (the other 9 are keyed before
  it); the evidence grade rose from C to A in 3. ISIS (974 profiles, 943
  classified): WRB names changed 0, reference soil groups changed 0,
  profiles that became or stopped being Technosols 0, Leptosols 0; the
  Technosols test went from undecided to failed in 131 profiles;
  evidence grade C -\> A in 1. No ISIS profile records artefacts above 0
  or technic hard material, so 1.a.ii, 1.b, 1.c and the deeper hard
  material do not reach it. Neocambic/Neobrunic changed no name.
- [`classify_rp2008()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_rp2008.md)
  errors on ISIS: 31 before and after; the classifiers keep the error
  (Hugo, 2026-12-09) and the benchmarks count them apart. They are the
  profiles without horizons (29 with no layers, 2 with a sample row
  only, which the ISIS reader does not take for a horizon); every
  `classify_*()` stops on a pedon without horizons by design, with the
  same message (checked for WRB and USDA).
- Effect of the Technic qualifier (\>= 10 % to 100 cm or a limiting
  layer, no geomembrane or hard-material path), measured against the
  Technosols change alone: package examples (57 makers), WRB names
  changed 2, reference soil groups 0, evidence grades 0; the two are
  [`make_cscj2011_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cscj2011_example.md)
  and
  [`make_scsj2017_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_scsj2017_example.md)
  (18 % artefacts in the upper 100 cm), which become Eutric Regosol
  (Ochric, Panpaic, Technic). ISIS (974 profiles, 943 classified): WRB
  names changed 0, reference soil groups 0, grades 0 (no profile records
  artefacts above 0).
- Benchmarks: on ISIS, 31 of the 974 profiles have no horizons; the
  benchmarks now count them in `n_no_horizons` (31) and classify the
  other 943, where they reported 31 classification errors.

### Benchmark scripts: profiles without horizons counted apart

- The scripts in `inst/benchmarks/` (`fao_isis.R`, `cst2001_isis.R`,
  `hscs_isis.R`, `jp_isis.R`, `ka5_isis.R`, `za1991_afsp.R`,
  `fao_wosis.R`) mark a profile with no horizons as `no_horizons` and no
  longer count it as an error; `error` is left for real classification
  errors. The scores are unchanged (checked against the 0.9.498 scripts
  on the same library: every score table identical). New: column
  `no_horizons` in the profile tables, `no_horizons` in the status of
  `fao_isis.R` and `za1991_afsp.R`, `n_no_horizons` and `n_error` in the
  results of `cst2001_isis.R`, `ka5_isis.R` and `jp_isis.R`, two rows in
  the accounting of `fao_wosis.R`, and a column or line in each report.
- Counts (before: error; after: error / no horizons): FAO ISIS 1974 7
  -\> 0 / 7, 1988 6 -\> 0 / 6; KA5 ISIS 6 -\> 0 / 6; CST 2001 ISIS 0 -\>
  0 / 0; HSCS ISIS 0 -\> 0 / 0; SCSJ and CSCJ ISIS 0 -\> 0 / 0; ZA 1991
  AfSP 0 -\> 0 / 0; FAO WoSIS 0 -\> 0 / 0 (5861 scored).
- Effect of Hypertechnic and Prototechnic, against the Technic change
  alone: package examples (57 makers), WRB names changed 1, reference
  soil groups 0, grades 0:
  [`make_asc3_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_asc3_example.md)
  (7.55 % artefacts) becomes Eutric Regosol (Ochric, Panpaic,
  Prototechnic). ISIS (943 classified): names 0, reference soil groups
  0, grades 0.

## soilKey 0.9.499

Hugo’s decisions of 2026-12-09 on the open items of the 0.9.495 audits
(items 1 to 14 of `DECISOES.md`): the WRB 2022 argic, natric and
ferralic horizons read as the text writes them, the SiBCS latossolic B
and the FAO 1974 oxic B, the Japanese andic layers, the ASC missing
lists and base-status split, a recorded stop in every hierarchical key,
one combinator per rule block, and the provenance label of spectral
predictions.

### WRB 2022

- **The WRB argic horizon reads criteria 1 and 4 as the text writes
  them** (Hugo, 2026-12-09, item 1; WRB 2022 Ch 3.1.3, pp. 35-36).
  Criterion 1 asks a texture class of loamy sand or finer (Table 8.39,
  p. 182), not sandy loam or finer (new
  `test_texture_loamy_sand_or_finer()`; the cambic and ferralic
  horizons, the USDA argillic and the SiBCS B textural keep the sandy
  loam). Criterion 4 is the thickness of the horizon (Ch 2.1, rule 7,
  p. 23): a run of adjoining layers that meet every other criterion, at
  least 7.5 cm if it is sandy loam or finer, 15 cm otherwise (4.b, new),
  and one tenth or more of the overlying mineral material (new). An
  undescribed depth between two layers breaks the run. Until now each
  layer needed 7.5 cm on its own. Lamellae are not read. On ISIS: ZW012
  gains a deep argic horizon (no name change); SY002 Luvisol to Calcisol
  (now as ISRIC), LK004 Luvisol to Lixisol, IE002 Luvisol to Retisol;
  KE064 (Solonetz) loses Retic and Hypernatric.
- **The argic horizon is not part of a natric horizon** (item 2;
  criterion 3.a, p. 36).
  [`argic()`](https://hugomachadorodrigues.github.io/soilKey/reference/argic.md)
  takes out the layers of a natric horizon that passes; an undecided
  natric horizon leaves the argic layers as they are. It was enforced
  only by the key order.
  [`natric_horizon()`](https://hugomachadorodrigues.github.io/soilKey/reference/natric_horizon.md)
  and the stand-ins of KA5, RP, KiDPR, ZA and CST read the core test
  (new internal `.argic_core()`), which keeps the natric layers as
  evidence of illuvial clay. On ISIS no name changes; the argic horizon
  of the Solonetzes is now absent or smaller.
- **The WRB ferralic horizon tests its other criteria** (items 3 and 11;
  Ch 3.1.10, p. 44): at least 8 % clay (criterion 1; not recorded:
  undecided, unless a clay-rich field texture class), less than 80 %
  coarse fragments (criterion 2; not recorded: absent), less than 10 %
  weatherable minerals (criterion 4) and no andic or vitric properties
  (criterion 5; a layer shown to have them is excluded, an undecided one
  is not). Weatherable minerals not recorded are read as met, as the
  USDA oxic horizon reads them (L21), and the notes of
  [`ferralic()`](https://hugomachadorodrigues.github.io/soilKey/reference/ferralic.md)
  say so; a recorded value is tested. This is the first entry of the new
  `inst/rules/wrb2022/readings.yaml`. The documentation of
  [`ferralic()`](https://hugomachadorodrigues.github.io/soilKey/reference/ferralic.md)
  no longer lists water-dispersible clay and rock structure as deferred
  criteria: neither is a criterion of the WRB 2022 ferralic horizon
  (water-dispersible clay is read in the Ferralsols key, Ch 4, p. 110).
  On ISIS: PE020 Ferralsol to Regosol (sandy loam with 4 % clay; ISRIC
  2006 Arenosol, not scored); BR029 stays a Ferralsol, Epic to Endic.
- **`is_loamy_sand_or_finer()` uses the limit of Table 8.39** (item 3,
  p. 182): silt + 1.5 clay \>= 15 (it was silt + 2 clay \>= 15), with 10
  % clay or 15 % silt enough alone and a missing silt read as 100 -
  sand - clay.
- **[`harmonize_to_gsm()`](https://hugomachadorodrigues.github.io/soilKey/reference/harmonize_to_gsm.md):
  “not recorded” competes as a value in the text columns of a slice**
  (item 13, option G-a). The leading value is taken only when its
  overlap exceeds that of the horizons that record nothing; the depth
  below the deepest horizon is not counted, as for the numeric columns.
  A field observation not recorded (clay films) is then absent in the
  slice, a colour or structure undecided. In the book’s profile the
  100-200 cm slice no longer carries clay films “common” from 5 cm of
  Bt2; its name is unchanged. Ties between two values now go to the
  uppermost horizon, as the documentation said (item 3); they went to
  the alphabetically first value.
- Dystric (half or more) and Eutric (the major part) keep their
  asymmetric limits; a comment now cites WRB 2022 Ch 2.3.1, rule 3
  (p. 28) (A6, kept).
- **Effect** (ISIS, 974 profiles, 943 classified, 481 with an ISRIC 2022
  name): RSG agreement 271/481 -\> 272/481; 6 names change, 4 RSGs
  (SY002, LK004, IE002, PE020), no evidence grade changes. argic: FALSE
  -\> TRUE in 1, TRUE -\> FALSE in 12, other layers in 27; ferralic:
  TRUE -\> FALSE in 1, undecided -\> FALSE in 3, other layers in 5;
  natric: undecided -\> TRUE in 1. On the fixed depth slices: 6,235 of
  75,599 text values become NA (244 of 1,294 clay-film values) and 490
  others change by the tie rule, in 827 profiles; 67 names and 23 RSGs
  change on the slices (all changes of this release together); agreement
  on the slices 180/481 -\> 180/481.

### SiBCS, FAO 1974 and Japan

- FAO 1974 oxic B (74 p. 27, “mostly gradual or diffuse boundaries
  between its subhorizons”): with no internal boundary recorded, a run
  of two or more layers is now undecided (missing
  `boundary_distinctness`, flag
  `oxic_internal_boundaries_not_recorded`); a single layer has no
  internal boundary and still passes alone. Until 0.9.498 such a run
  passed, flagged. In line with the rule that a boundary not recorded is
  undecided (FAO audit R11 a). The reading “Oxic B of 1974” is updated
  in `inst/rules/fao1974/readings.yaml` and
  `data-raw/fao_readings.yaml`. The canonical Ferralsol keeps its name
  and grade, but its oxic B of 1974 is now the BA alone (35-65 cm)
  instead of BA, Bw1 and Bw2 (Hugo, 2026-12-09, item 4).
- Japan, SCSJ 2017 and CSCJ 2011: `andosols_scsj()` (and
  `andosols_cscj()`) report as `$layers` only the layers the test
  counted, those with the kuroboku or immature kuroboku feature inside
  0-50 cm, or the run under a fill (II C, pp. 2-3); until 0.9.498 every
  layer with either feature at any depth. `humic_surface_scsj()` now
  reports the layers that add to the humic surface horizon and their
  thickness (`evidence$thickness_cm`; IV.1, pp. 23-24); until 0.9.498 it
  reported none. No test reads these layers: no name or grade changes
  (Hugo, 2026-12-09, item 5).
- SiBCS B latossolico (Cap 2, p. 59): items (a), (c) and (f) are now
  tested (Hugo, 2026-12-09, items 6, 11 and 12). (a) A layer whose
  recorded structure item (a) rules out (angular blocks, prismatic,
  columnar, platy, wedge-shaped, single grain; subangular blocks of
  strong grade; granular medium or larger) is no B latossolico; a range
  is read by its lower end; a structure not recorded, massive or “que se
  desfaz” is read as met and the result’s notes name the layers. (c)
  `rock_structure_pct` (else `saprolite_pct`) of 5 % or more excludes
  the layer; not recorded, absent (a field observation). (f)
  `weatherable_minerals_pct` of 4 % or more, or `muscovite_pct` of 6 %
  or more, excludes the layer; not recorded, read as met, as USDA
  reading L21, and the notes say so. The per-layer readings are in
  `evidence$item_a_structure`, `item_c_rock_structure` and
  `item_f_weatherable_minerals`. The readings are recorded in the new
  `inst/rules/sibcs5/readings.yaml`.
- SiBCS B textural, item (d) (Cap 2, p. 55): lamellae that together make
  15 cm or more (`lamellae_cumulative_cm` of the layers below the A, a
  field observation) are a B textural (`evidence$item_d_lamellae`);
  fewer than 15 cm stay the caracter of the Neossolos Quartzarenicos
  argissolicos. Until 0.9.498 lamellae were not tested (Hugo,
  2026-12-09, item 6).
- BDsolos loader: a first structure “Macica (porosa) que se desfaz”
  keeps the structure it breaks into, the next occurrence recorded
  (“Macica porosa que se desfaz em Granular”, with that occurrence’s
  grade and size where recorded); until 0.9.498 it was lost unless it
  was blocky in a B horizon (Hugo, 2026-12-09, item 12).
- SCSJ 2017 and CSCJ 2011, kuroboku feature, immature kuroboku feature
  and Andic subgroups (IV.2, pp. 25, 27; III F, I): the substitutes of
  the phosphate absorption coefficient fail together only when both are
  measured (P retention, and Alo + 1/2 Feo where the edition reads it);
  one that fails with the other not measured goes on to the field
  active-Al test, else stays undecided. Until 0.9.498 one failing
  substitute decided. Reading “Kuroboku feature” updated in
  `inst/rules/scsj2017/readings.yaml` (Hugo, 2026-12-09, item 10).
- USDA Mollisols, reading L19: the code documentation now says that the
  deepest sampled horizon stands in also for horizons described but not
  sampled inside the zone (text only; Hugo, 2026-12-09, item B1).
- Effect (measured, totals only): BDsolos, 4,744 complete profiles,
  order agreement with the label 2,946 -\> 2,932 of 4,674; B latossolico
  TRUE -\> FALSE in 48 profiles and undecided -\> FALSE in 11; 24 orders
  change (22 Latossolos to no order, 2 no order to Neossolos; of the 23
  labelled, 8 agreed before, 0 after); the loader change alone changes 0
  orders and 1 name (a Neossolo Quartzarenico Ortico tipico becomes
  latossolico). ISIS 974 profiles: 0 USDA and 0 FAO 1974 names or grades
  change. 44 canonical fixtures (USDA, FAO 1974, SiBCS): 0 names or
  grades change. Japanese examples and the 4 ISIS Japanese profiles (28
  classifications): 0 names change, 1 grade (ISIS JP004, SCSJ, Haplic
  Brown Fluvic soils, A -\> C: its Alo + 1/2 Feo is measured and low,
  its P retention is not, so the Andosol gate is now undecided).

### ASC and hierarchical engine (items 7, 8, 10, 14)

- **Hierarchical keys: a level that stops is recorded (item 8).** In
  `classify_hierarchical()`, a level below the top where no class passes
  and none is left undecided (the name stops at the level above) is now
  listed in `$provisional_because` as `"<level>:none"` and gets an entry
  in `$ambiguities` (code `"none"`, reason “No class of the list under
  ` passed and none was left undecided: the name stops at .”); the same for a ``<level>_from`` walk that finds no list. The evidence grade is not changed. Up to 0.9.498 only a warning said so, and the result looked complete. This reaches every system keyed by the engine (ASC, CSSC, NZSC, SCSJ, CSCJ, HSCS, CST, KA5, CPCS, KIDPR, RP, ZA, FAO 1974 and 1988). The CSSC and FAO wrappers keep the entry when they rebuild ``$ambiguities``; the CPCS “sous-groupe non defini” note, the KIDPR “not provided by the Field Guide” note, the ZA family candidates, the FAO phases and the KA5 overlay flag do not read ``"<level>:none"`` as an undecided class; the national report shows the stop as such. ``ClassificationResult`` documents the new entry.`
- **A stop is a final name (item 8, Hugo via the coordinator,
  2026-12-09).** A level that stops with nothing undecided gives a
  decided name. The benchmarks
  ([`benchmark_natsoil()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_natsoil.md),
  [`benchmark_sali()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_sali.md),
  [`benchmark_nsd()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_nsd.md),
  [`benchmark_npdb()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_npdb.md)),
  the CST alternatives, the CSCJ phases, the KIDPR chemozem’s original
  soil, the HSCS buried-soil note, the KA5 overlay check and the print
  method read only the undecided entries of `$provisional_because`
  (internal `.hier_undecided()`); the print method shows a stop as
  “Stops: no class passed at ”. KA5’s own `"classes:none"` (no class
  formula of Tab. 51 fits, p. 288) stays provisional, as decided on
  2026-12-08.
- **ASC: base status split between classes (item 14).** When the base
  status of the B2t (or B2) spreads over two or three classes and none
  covers its major part, Dystrophic, Mesotrophic or Eutrophic is the
  class of the thickness-weighted base status of the window, as Hugo
  decided for the ESP classes of the Sodosols on 2026-12-08 (audit B5):
  every horizon of the window needs a base status, the lower and upper
  bounds are weighted separately, and a class holds only when both fall
  in it (otherwise undecided). The window is unchanged (whole B2t or B2;
  item 15, the upper 0.2 m, is open). Glossary “Base status”; great
  groups of the Kurosols to Kandosols, subgroups of the Sodosols and
  Hydrosols. Recorded in `inst/rules/asc3/readings.yaml`. Up to 0.9.498
  such a soil fitted none of the three classes and nothing was
  undecided.
- **ASC: missing lists name only what is missing (item 7).**
  `vertic_b_asc()` builds its list from the rows that leave the test
  open (clay and field texture where clayeyness is unknown, slickensides
  where neither slickensides nor lenticular peds are recorded, structure
  type where it is empty there, depths, designation for rows of unknown
  role); `base_status_asc()` names the cations and clay of the window’s
  undecided horizons, the depths and designations where the window is
  open, and, for Eutrophic, the carbonate record and pH of the B
  horizons that leave the calcareous test open (up to 0.9.498 it always
  named the four cations and clay, never the carbonate record). For the
  other ASC tests, which return fixed lists, the engine drops the
  attributes the profile records on every horizon or on the site
  (registry field `missing_filter: recorded` in
  `inst/rules/asc3/system.yaml`; `designation` is kept); an undecided
  test whose list this empties says “the recorded values do not decide
  it”. No verdict changes.
- **Rule engine: one combinator per block (item 10, sheet C7).**
  [`evaluate_rsg_tests()`](https://hugomachadorodrigues.github.io/soilKey/reference/evaluate_rsg_tests.md)
  stops with an error for a tests block that names two or more of
  `all_of`, `any_of`, `none_of`, `default`, `not_implemented_v01`, and
  `run_single_test()` for a list entry that names two tests (up to
  0.9.498 the first was read and the rest silently ignored).
  `.validate_rules()` now also reports the two-test entries. No rule
  file has either (0 of 499 files).
- **Effect (installed 0.9.498 -\> pend/asc; NatSoil 9,703 and SALI 5,716
  pedons).** Names: NatSoil 5 change (all gain a great group: 4
  Mesotrophic, 1 Eutrophic; one comparable with the surveyor, who has
  another class), SALI 1 (Mesotrophic Red Ferrosol, as the surveyor); 1
  NatSoil and 1 SALI pedon become undecided between Mesotrophic and
  Eutrophic; no grade changes. Stops recorded: NatSoil 66 results (great
  groups 61, suborders 4, subgroups 1; 38 grade A), SALI 68 (great
  groups 67, subgroups 1; 43 grade A). Book tables: with stops counted
  as decided, every decided count and decided agreement of NatSoil and
  SALI is that of 0.9.498 (great groups NatSoil 419 decided, 77.3 %;
  SALI 355, 73.0 %); the one change is SALI subgroups compared 481 -\>
  482 (agreement 41.2 -\> 41.1 %). NPDB (7,294 profiles) benchmark:
  every compared, decided and agreement figure at every level is that of
  0.9.498 (no NPDB prediction or provisional flag changes). Ambiguity
  entries naming an attribute recorded on every horizon or the site:
  NatSoil 28,729 in 7,552 pedons -\> 0; SALI 13,226 in 4,422 -\> 0;
  entries shortened NatSoil 29,394 in 7,775 pedons (Vertic-type 970,
  base status 1,006), SALI 13,710 in 4,599 (1,040 and 486); entries now
  “the recorded values do not decide it” NatSoil 496 (233 pedons), SALI
  222 (124). `$missing_data` entries NatSoil 148,322 -\> 125,032, SALI
  88,460 -\> 74,932 (277 and 252 pedons gain an entry, mostly the
  carbonate record and pH that leave Eutrophic open). The Vertic list is
  “slickensides” alone in 509 of the NatSoil and 544 of the SALI Vertic
  entries.

### Spectra: provenance label and prediction interval (item 9)

- [`fill_from_spectra()`](https://hugomachadorodrigues.github.io/soilKey/reference/fill_from_spectra.md)
  (and so
  [`predict_from_spectra()`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_from_spectra.md))
  now writes in the provenance note of each predicted value the library
  or models that produced it, `"<source>/<method>; PI95=[low, high]"`,
  instead of `"OSSL/<method>/<region>"` for every real prediction. The
  source comes from the library’s `metadata`:
  [`download_ossl_subset()`](https://hugomachadorodrigues.github.io/soilKey/reference/download_ossl_subset.md)
  records `source = "OSSL v1.2"` (a subset cached by an earlier version
  is recognised by its OSSL version),
  [`read_spectral_library()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_spectral_library.md)
  records its new argument `source_label` (default `"user library"`;
  e.g. `"OSSL ICRAF-ISRIC"` for OSSL files read with it), and the
  bundled `ossl_demo_sa` now says
  `"soilKey synthetic demo ossl_demo_sa"`. The library’s region is added
  only when the library records one; the `region` argument of
  [`fill_from_spectra()`](https://hugomachadorodrigues.github.io/soilKey/reference/fill_from_spectra.md),
  which the real backends never used, is no longer written for them. The
  synthetic placeholder keeps `"SYNTHETIC/<method>/<region>"`.
- [`train_pls_from_ossl()`](https://hugomachadorodrigues.github.io/soilKey/reference/train_pls_from_ossl.md)
  records the training library in each model (`library_source`) and as
  an attribute of the list, and the pretrained path writes it in the
  note; models with no such record (trained elsewhere or before this
  version) are written `"user-supplied models"`.
- Documented that the prediction interval of a
  [`train_pls_from_ossl()`](https://hugomachadorodrigues.github.io/soilKey/reference/train_pls_from_ossl.md)
  model is a normal interval of fixed width, the prediction plus or
  minus 1.96 RMSE_CV, the same for every horizon and narrowed only by
  the clipping to physical limits; that
  [`pi_to_confidence()`](https://hugomachadorodrigues.github.io/soilKey/reference/pi_to_confidence.md)
  makes it a confidence relative to the value (low values get lower
  confidence for the same error); and that `validation = "none"` gives
  no interval and a confidence of 0.5
  ([`?predict.soilKey_pls_model`](https://hugomachadorodrigues.github.io/soilKey/reference/predict.soilKey_pls_model.md),
  [`?predict_from_spectra`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_from_spectra.md),
  [`?fill_from_spectra`](https://hugomachadorodrigues.github.io/soilKey/reference/fill_from_spectra.md),
  [`?pi_to_confidence`](https://hugomachadorodrigues.github.io/soilKey/reference/pi_to_confidence.md),
  [`?train_pls_from_ossl`](https://hugomachadorodrigues.github.io/soilKey/reference/train_pls_from_ossl.md)).
  The help of `predict.soilKey_pls_model` gives the coverage measured in
  the book’s Spectra chapter (near 95 % overall, 80 to 93 % in the
  highest quarter of values). A `%` that cut that help page short is
  escaped.

### RP 2008: an Ae with no clay in the contrast index (item 10)

- RP 2008, luvisols (pp. 225-227, 401): the index divides the most
  clayey BT by the poorest E or Ae; an Ae whose clay is not recorded was
  dropped from that minimum silently. It could be the poorest and raise
  the index (a neoluvisol turned typique, a flat contrast turned
  neoluvisol), so the contrast is now undecided unless no lower Ae clay
  could change the band (as for a BT with no clay since 0.9.495). The
  reading is recorded in `inst/rules/rp2008/readings.yaml`, “Luvisols:
  the texture contrast”.

### CSSC readings (C2, C3, text only)

- `inst/rules/cssc3/readings.yaml`, “Chernozemic subgroups”: Ch 5
  (p. 64, and pp. 66, 68, 70) writes the B of the Rego subgroups as
  “(Bm)”, but its Orthic subgroups take a Bm, Btj or Bt (p. 63); the
  “(Bm)” is the typical B and any B counts, as in the key (Ch 3, p. 45;
  D9). No code change.

- Same file, “Chernozemic A colour contrast with the parent material”:
  criterion 3 (p. 16) is said to be read on the moist value. No code
  change.

- Effect: names and grades, 0 -\> 0 changes. RP 2008 on the 110 package
  examples and the 974 ISIS profiles: 0 names or grades change. Spectra:
  notes only; on the book’s KE031 fold the 4 clay notes change from
  `"OSSL/pretrained/global; PI95=..."` to
  `"user library/pretrained; PI95=..."` (or
  `"OSSL ICRAF-ISRIC/pretrained"` with `source_label`), values,
  intervals and confidences identical; in the book’s cached run all
  13,536 predicted cells carried the old label.

## soilKey 0.9.498

- KA5
  ([`classify_ka5()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_ka5.md)):
  the Al follows the Bt (Hugo, 2026-12-08). When the measured clay
  refutes a written Bt (audit B14, 0.9.495), the Al or Ael of the
  notation directly above it is read on the data as well, instead of an
  Al kept over no Bt. The LL example with the Bt clay set to 15, 17 or
  19 % now keys to the Normregosol (grade C), as on the data route, not
  to the Terrestrische Boeden with grade A. A Bt run the data still
  confirm keeps its Al. The other 750 KA5 example profiles (types, near
  misses, subtypes, varieties, both routes) keep their names and grades.
- KA5: when no class formula of Tab. 51 fits (the fallback of p. 288),
  the name of the division is provisional (`classes:none`) and the grade
  is C at most, never A. On the 24 German ISIS profiles no name changes;
  one grade goes from A to C (a Terrestrische Boeden reached by this
  fallback).

## soilKey 0.9.497

- The readings file of the CPCS 1967 key
  (`inst/rules/cpcs1967/readings.yaml`) parses again: the reading of the
  groups of the brunified soils (VII), added in 0.9.495, quoted the
  French text in double quotes inside a double-quoted string, so
  [`yaml::read_yaml()`](https://yaml.r-lib.org/reference/read_yaml.html)
  stopped on the file. The SiBCS diagnostics index (a missing space
  after a key) and the USDA diagnostics index (the kandic horizon listed
  twice) parse too. No key reads these files, so no name changes. A new
  test reads every YAML file the package installs.

## soilKey 0.9.496

The open items left by the audits of 0.9.495, settled with Hugo’s
decisions of 2026-12-08: the WRB 2022 anthraquic and hydragric horizons
read from their data, the French RP 2008 key, the South African red
apedal B, the Russian ISIS local names, and the undecided classes of the
ordered national keys.

### WRB 2022: anthraquic and hydragric horizons

- [`anthraquic()`](https://hugomachadorodrigues.github.io/soilKey/reference/anthraquic.md)
  reads the WRB 2022 anthraquic horizon from the data the text names (Ch
  3.1.2, p. 35): a puddled layer at the mineral soil surface with moist
  colours of 7.5YR or yellower, value 4 or less and chroma 2 or less (or
  GY, B, BG with value 4 or less) in 80 % or more of the area, over a
  plough pan with a platy or massive structure, a bulk density 10 %
  (relative) or more higher than the puddled layer and 5 % or more
  oximorphic features on the biopore walls (2.5 hue units redder, 1
  chroma unit higher than the matrix), 15 cm or more in all (was 20 cm,
  designations only). A criterion whose data are not recorded is
  undecided. The designations Apl, Apg and Hh decide a criterion only
  where its data are missing (flagged `stand_in`); a measured value that
  contradicts them wins. Organic layers (an Hh peat) are no longer
  anthraquic; a layer recorded as not puddled is no puddled layer. On a
  recorded paddy site (`site$flood_irrigated`, or a `site$land_use`
  naming paddy or irrigated rice) the plough-pan items whose data are
  missing are read as met, never over a measured value, flagged
  `paddy_site` with a note (Hugo, 2026-12-08, D1); the colours of the
  puddled layer are never read from the site. New argument `paddy_site`
  (default TRUE) of
  [`anthraquic()`](https://hugomachadorodrigues.github.io/soilKey/reference/anthraquic.md)
  and
  [`hydragric()`](https://hugomachadorodrigues.github.io/soilKey/reference/hydragric.md);
  the CST anthrostagnic epipedon and hydragric horizon, which read the
  paddy record themselves, call the WRB stand-ins with
  `paddy_site = FALSE`, so the CST results do not change. Where the
  mottles lie is not recorded: undecided (D2).
- [`hydragric()`](https://hugomachadorodrigues.github.io/soilKey/reference/hydragric.md)
  reads the hydragric horizon from its data (Ch 3.1.17, pp. 49-50): the
  layers directly under the anthraquic horizon with grey reductimorphic
  features around the biopore walls, 15 % or more oximorphic features
  inside the aggregates or on the biopore walls, or a dithionite Fe 1.5
  times or more that of the puddled layer; 10 cm or more (was 20 cm).
  Mn-dith has no column, so a lower Fe leaves item d undecided. The
  designations Bg, Brg and Bdg decide a layer only where its data leave
  it undecided. Under an undecided anthraquic horizon the hydragric
  horizon and the Anthrosols item 2 (p. 96) are undecided, no longer
  absent.
- The Anthraquic qualifier asks no hydragric horizon, as Ch 5 prints it
  (p. 128).
- Effect (classify_wrb2022() on 1346 package examples of all systems and
  974 ISIS profiles): 26 examples change name, all to Hydragric
  Anthrosol: the CST paddy example B1 (“Eutric Cambisol (Loamic, Humic)”
  before, now “Hydragric Anthrosol (Loamic, Eutric)”, as the CST
  correlation says) and its 25 group and subgroup variants (Loamic or
  Clayic, Eutric or Calcaric); 27 examples change grade. Anthraquic
  horizon: examples 2 TRUE / 1344 FALSE before (the 2 were Hh peat
  layers of KA5 examples), 26 TRUE / 209 NA / 1111 FALSE after; ISIS 3 /
  39 / 932 before, 1 / 76 / 897 after. ISIS (no profile records a paddy
  site that changes a result): 1 profile leaves the Anthrosols (its Apg
  has 27.5 % redox features, so the puddled colours cover less than 80
  %), 1 profile changes grade to C; Hydragric in 1 name (was 2).

### France (RP 2008)

- Frozen layers in a profile declared in the RP notation: `f` is fibric
  (Hf, Annex 5 p. 384), not frozen. A frozen horizon is written `-*`
  (H*, C*) and the permafrost layer is written P (RP 2008 pp. 27, 139).
  The shared `.frozen_designation_pattern()` now has an RP branch.
  Before this, the RP histosols fibriques and composites keyed as Fibric
  Cryic Histosols in WRB (and as Gelisols in USDA), and the cryosols
  minéraux (C\*) as Protic Regosols. They now key as Fibric Histosols
  and a Protic Cryosol (France C3).
- The H horizon: the ash must be under 50 % (p. 205), and p. 64 gives
  this limit no tolerance. A loss on ignition of exactly 50 % is no
  longer holorganic.
- Andosol horizons (pp. 77-80):
  - Avi: when Alox + 1/2 Feox is from 0.4 to 2 % and the glass is not
    recorded, the Avi is now undecided. Before, the layer was put
    outside the andosol domain.
  - Avi: it now needs more than 20 % glass, a CEC under 20 cmol+/kg and
    Alox + 1/2 Feox under 2 % when these are recorded. A CEC that is not
    recorded leaves the Avi undecided.
  - And and Snd: they now need Al3+ (KCl) under 1 cmol+/kg or Al3+/CEC
    under 1 % (pp. 78-79). With neither recorded, the test is undecided.
  - Slu: it now needs Siox under 0.6 %, as the Alu does.
- Aca: redox mottles now rule it out, and it needs S/CEC over 95 %
  (p. 12). As with the Sca, a calcareous layer with no S/CEC recorded is
  read as saturated.
- Anthroposols lithiques: an artificial hard layer within 50 cm now
  counts (concrete, asphalt, technic hard material, or anthropic
  material that is very hard; p. 95). This is the new predicate
  `hard_layer_rp()`. Before, only an R counted.
- F, OX and FS: these horizons can now be found at the surface when the
  first layer holds no A material (“A (facultatif)”, pp. 157-161, 178,
  181).
- F: the pH in water must be above the pH KCl (pp. 150-151). With either
  not recorded, the F is undecided.
- OXm and OXc: when no cementation class is recorded, a rupture
  resistance of very hard or more now makes the OXm (p. 152). With
  neither recorded, an accumulation of oxides leaves the OXm and OXc
  undecided. Before, it was not found.
- Ferric nodules in the intertropical domain no longer make an Fe, which
  took the layer before the F, OX, RT and OXc tests. There they are the
  -nod suffix, an ND or a cemented OXc or OXm (pp. 151-154). Where the
  domain is undecided, the Fe from nodules is undecided.
- Decision 1: Ca/Mg from 2 to 5 is now a full Aci or Sci. The rendisols
  and calcisols attach simply and are named calcimagnésique (pp. 12,
  120-123). Before, they attached imperfectly. Reference rules gain a
  `qualifiers` field: qualifiers named on a simple attachment.
- Decision 2: the S of the brunisols dystriques needs a pH in water over
  5.0 (+/- 0.2) and exchangeable Al3+ (KCl) under 2 cmol+/kg (pp. 103,
  107). Either not recorded leaves the reference undecided.
- Decision 3: a G or an H starting at exactly 50 cm stays allowed in a
  fluviosol (réductique, bathyhistique) and makes no réductisol
  (pp. 184, 279, 281). The code is unchanged; the reading is recorded in
  readings.yaml.
- The Aca reading (a calcareous layer with no S/CEC recorded counts as
  saturated, as the Sca) is recorded in readings.yaml.
- Effect (0.9.495 -\> 0.9.496), measured on 1140 profiles: 110 RP
  examples, 12 CPCS examples, 44 canonical profiles and 974 ISIS
  profiles.
  - RP key:
    - The 110 RP examples, the CPCS examples and the canonical profiles
      do not change.
    - ISIS: the name changes in 6 profiles, and \[non rattaché\] goes
      from 534 to 538. Grade A goes from 130 to 129 and grade C from 809
      to 810. The CPCS key does not change.
    - Of these, decisions 1 and 2 account for 1 name and 1 grade: the
      one ISIS brunisol dystrique becomes undecided. No ISIS profile or
      example is a rendisol or calcisol with Ca/Mg from 2 to 5.
  - WRB and USDA on the 110 RP examples: 3 names change in each (the
    frozen notation). Cryic and Cryosol names go from 3 to 2, and
    Gelisols from 3 to 2. Nothing changes on ISIS.

### South Africa (1991)

- South Africa (za1991): a B with a red hue (5YR, 2.5YR, 10R, 7.5R or
  redder) and a moist chroma of 1 or 2 that is not grey (D5) is no
  longer read as red. The 1991 text that defines the colours of the red
  apedal B and the yellow-brown apedal B is not on disk, and the
  yellow-brown apedal B already asks a moist chroma above 2, so such a B
  is left undecided between the red apedal B and its alternatives (not
  passed, not failed). The result is provisional and lists the colour as
  the open reading in `$warnings`. A red hue with no moist chroma
  recorded is undecided too, the chroma listed in `$missing_data`. New
  threshold `red_open_chroma` (2, flagged as soilKey’s stand-in) and a
  new entry in `inst/rules/za1991/readings.yaml` (Hugo, 2026-12-08, text
  of 1991 not on disk). The red structured, pedocutanic and neocutanic B
  read red the same way; the family criteria FC 5 and FC 9 keep the hue
  reading. Example: the Bainsvlei example with a 2.5YR 3/2 B was
  “Bainsvlei, Bv1100” with grade A and is now undecided between
  Westleigh and Bainsvlei, with grade C.
- Effect (0.9.495 -\> 0.9.496): the 74 form examples and the 404 family
  examples give the same names and grades (their red B have a moist
  chroma of 4 or more); 1 provisional example before and after. On the
  649 South African AfSP profiles no name changes and no benchmark
  figure moves (44 decided, 597 undecided, 616 provisional before and
  after); 7 profiles already undecided now list the open reading. On the
  20 South African ISIS profiles no name changes (19 provisional before
  and after), none lists the open reading.

### Russia: ISIS local names and the 1977 correlation

- [`read_isis()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_isis.md)
  and
  [`isis_profile_to_pedon()`](https://hugomachadorodrigues.github.io/soilKey/reference/isis_profile_to_pedon.md)
  now keep the local (national) name ISIS gives a profile, as ISIS
  writes it, in `site$reference_local`, with `reference_local_common`,
  `reference_local_system` and `reference_local_edition` where ISIS
  records them (ISIS records no system and no year for any of them). The
  live query asks ISIS for `localClassifications`. No key reads the name
  (Russia audit C7).
- New internal `.kidpr_c77_types_of()`: the correlation of chapter 6 of
  the Field Guide of 2008 (pp. 139-161, `correlation_1977.yaml`) read
  the other way round, from a unit of 1977 (its Russian name as the
  table prints it, optionally its 1977 type and level) to the types of
  2008 whose row names it, with the table’s extent (full, mostly,
  partly, approximately) and whether the soils were distinguished
  in 1977. A unit stands in several rows (the podzolic subtype in CA01,
  CB07, CB09 and partly CD06, CO01), so the answer is a set of
  candidates. Still a note and a benchmark aid, never used to classify
  (decision Q1).
- Effect: of 974 ISIS profiles, 691 carry a local name; 0 kept it on the
  pedon before, 691 now. Of the 12 Russian profiles, 5 carry a local
  name, now kept. The KIDPR 2008 comparison stays at the trunk for all
  12 (12 of 12 trunk C, grade C, 158 undecided entries, before and
  after): the ISIS names are in English and chapter 6 gives the 1977
  units in Russian only, so no name is matched to a type until an
  English-Russian list of the 1977 names is decided.

### Ordered national keys: ambiguities and trace

- **Undecided classes of every level in `$ambiguities` (ordered national
  keys).** `classify_hierarchical()`, the engine of the Australian, New
  Zealand, Chinese, German, Hungarian, Japanese (SCSJ and CSCJ),
  Romanian, South African and French keys, now lists in `$ambiguities`
  every class tested before the one assigned (every class tested, where
  none was) whose result is NA, at every level (suborders, great groups,
  groups, subgroups, forms, families, as each key has them), with its
  `level`, in the shape of the USDA, FAO, SiBCS and Canadian keys
  (`rsg_code`, `rsg_name`, `reason`, `level`). A class of a “, as a ”
  walk (the Rudosolic Hydrosols) counts when it could lead to another
  list, as in `provisional_because`. Up to 0.9.495 only the top level
  was read, so an undecided suborder, great group or subgroup reached
  `provisional_because` and the warning only, and many provisional names
  had an empty `$ambiguities` (ASC audit C1). Names, levels and grades
  are unchanged (the grade has been C at most past an undecided class
  since 0.9.487). The Canadian and FAO keys already filled
  `$ambiguities` themselves and are unchanged.
- **The trace marks a class passed on an open reading.** In
  [`key_trace_table()`](https://hugomachadorodrigues.github.io/soilKey/reference/key_trace_table.md)
  (and so in [`print()`](https://rdrr.io/r/base/print.html), the reports
  and the app), a class of the Chinese key assigned on a reading the
  book leaves open (gley colours without a ferrous-iron test, cracks
  without their duration, an argic increase without fine clay, …) keeps
  the status “passed” with “(provisional: passed on an open reading)”
  after its name, as the horizon panel marks a provisional layer. Since
  0.9.495 such a class has grade C at most and its alternative in
  `$candidates` (CST audit C6, decision 11); up to now the trace showed
  it as an ordinary pass. Example: the J3.1.1 example without the Childs
  test keys to the Gleyosols (I), now marked, with the alternative
  J3.1.1 Albic Stagni-Udic Isohumosols.
- **Effect on the package examples** (301 results of the example makers
  of eleven ordered keys, the CST near-miss variants included): 33
  results gain entries in `$ambiguities` (61 entries in all, 2 before):
  ASC 5 of 15 (23 entries: 3 great groups, 20 subgroups), NZSC 8 of 15
  (9: 4 groups, 5 subgroups), CST 18 of 53 (23: 8 groups, 15 subgroups),
  South Africa 2 of 78 (4 families); the 2 entries of the South African
  “undecided” example (no form passed) now carry `level = "forms"`.
  Every one of the 34 results that had undecided classes in
  `provisional_because` but an empty `$ambiguities` now lists them,
  except the South African Lichtenburg form, whose own assignment is
  provisional (no class before it is undecided). Japan (SCSJ, CSCJ),
  Germany, Hungary, Romania, France and Canada: no change on their
  examples. No name or grade changes.

## soilKey 0.9.495

Reading decisions taken by Hugo on 2026-12-08 after the book’s
exercises, and the audits of the nine national keys (ASC, CST, RP and
CPCS, KA5, HSCS, SCSJ and CSCJ, NZSC, KIDPR, South Africa), each
implemented with the recommended option of its decision table.

### Reading decisions (WRB 2022, USDA, SiBCS, CSSC)

- WRB mollic and umbric horizons: a colour not recorded leaves the
  colour criterion undecided; it is no longer inferred from the organic
  carbon. The dry value is still taken from a moist value of 2 or less.
- WRB calcic horizon: secondary carbonates not recorded leave it
  undecided, unless the designation carries a k; a measured value of
  secondary carbonates (or gypsum, for the gypsic horizon) decides over
  the letter.
- WRB andic properties: Alox + 1/2 Feox of 2 % or more, bulk density of
  0.9 kg/dm3 or less and P retention of 85 % or more (no longer 70 %)
  are required together, as WRB 2022 states them; the NaF field test
  stands in for the bulk density only.
- WRB Leptosols: less than 20 % fine earth averaged over the upper 75 cm
  (or to continuous rock), thickness-weighted, with coarse fragments not
  recorded read as 0 to 100 %. This rule and the 10 cm of the USDA
  umbric epipedon over a lithic contact (below) are written from the
  editions’ wording as Hugo and soilKey’s readings record it; the texts
  are not on disk.
- WRB Stagnic and Gleyic: the field-absent copy no longer sets the
  groundwater to “none observed”, so with the water source not recorded
  both stay undecided (the meadow example lost its Stagnic).
- USDA umbric epipedon: read by the mollic epipedon’s own test with the
  base saturation reversed, so the dry value is inferred only from a
  moist value of 2 or less, the colour is never inferred from carbon,
  and 10 cm suffice directly over a lithic contact.
- USDA: a name reached past orders the data leave undecided keeps that
  name, with the grade C at most; the undecided orders are listed in
  `$provisional_because` (printed as “Provisional”) and in a warning.
  Stopping the name at the order level was measured first: it left 824
  of the 974 ISIS profiles without an order (Andisols undecided in 677,
  Aridisols in 467, Spodosols in 295), so Hugo chose to keep the name.
  The ASC, CST and KA5 keys follow the same rule.
- SiBCS horizonte vertico: a crack recorded narrower than 1 cm no longer
  fails the horizon; it is undecided unless the COLE decides (p. 73).
- CSSC calcareous B: a measured CaCO3 decides over the k of the
  designation; the letter decides only when the value is missing.
- Effect on the 974 ISIS profiles: WRB 135 names and 7 grades change (6
  C to A); USDA 20 names change (umbric and mollic readings), no grade;
  the 4,744 BDsolos profiles keep every SiBCS name.

### Shared changes for the national audits

- ISIS loader: a fluviatile, marine or lacustrine deposition is also
  written as the `layer_origin` of the mineral layers where none is
  recorded, and the land-use remarks are kept as `site$land_use` (Japan
  audit decision 9, A8). On the ISIS profiles the WRB names do not
  change and 2 USDA names become Anthraquic Eutrudepts. The notation
  stays declared as FAO 2006: ISIS harmonises the designations to the
  FAO guidelines, and only one Canadian profile keeps a Canadian Bm
  (HSCS audit C2, left as it is).
- Reports: the provisional list of a Russian chemozem names the classes
  of the original soil with their missing attributes (Russia audit C5);
  the HTML and PDF reports show the soil phases of the Japanese systems
  and the alternative of a provisional reading, and the HTML report the
  names in the system’s own script (Japan audit C8, China audit).
- RP 2008: the SV with shrinkage cracks not recorded is read as absent,
  as before, and the trace now says so (Hugo, 2026-12-08; making it
  undecided broke the readings of Sp, FS, F, Sn and V).

### Australian Soil Classification (ASC): the audit of 2026-12-06 (decided 2026-12-08)

- Australian Soil Classification (audit of 2026-12-06, Hugo’s decisions
  of 2026-12-08): the clear or abrupt textural B now reads its 30 mm on
  the A horizons above the boundary taken together (glossary, “Clear or
  abrupt textural B horizon”: the overlying horizon is “normally an A”),
  so a thin A2 under a thick A1 no longer blocks the Kurosols, Sodosols
  and Chromosols (audit A1).

- Australian Soil Classification: an intertidal flat or a tidal creek
  recorded as the landform element is tidal flooding (key to orders,
  steps 2 and 5): such soils are Hydrosols and never Organosols. No
  loader fills `site$tidal_inundation`, so the step was never taken on
  survey data (audit A2).

- Australian Soil Classification: Organosols, definition (ii), now
  accept organic materials resting directly on saprolite or partially
  weathered rock, or on fragmental material (coarse fragments 50 % or
  more, or an origin naming gravel, cobbles, stones, boulders, scree or
  talus), as the key to orders, step 2, names them; only rock and hard
  layers counted before (audit A3).

- Australian Soil Classification: an O1 (litter) no longer counts as
  organic material by its designation where organic C is not measured;
  the glossary keeps it out of the solum (audit A4).

- Australian Soil Classification: Anthroposols need anthropic material
  from the surface, a layer whose origin names it (Anthroposols,
  Definition); artefacts in a layer of unrecorded origin leave the order
  undecided, and in a layer of recorded natural origin they are a trace.
  Any artefact made an Anthroposol before. No loader reads artefacts yet
  (audit A5).

- Australian Soil Classification: a missing exchangeable cation no
  longer leaves the base status (Dystrophic, Mesotrophic, Eutrophic)
  undecided: the cations measured give a lower bound (glossary, “Base
  status”) (audit B1).

- Australian Soil Classification: Calcic is also the residual of the
  carbonate classes. A calcareous soil with no calcareous horizon that
  is not Hypocalcic, Lithocalcic, Supracalcic or Hypercalcic is Calcic
  (the Calcarosol suborders and the carbonate great groups of the
  Chromosols, Dermosols and Kandosols); such soils fitted no class
  before, and nothing was undecided (audit B3).

- Australian Soil Classification: a thin (30 mm or less) massive or
  weakly structured top is a surface crusty horizon only over a pedal A
  or clay; over a massive or weakly structured A it is part of a Massive
  Vertosol surface (Vertosols, great groups Crusty and Massive). The
  Epipedal great group keeps its blocky or polyhedral peds, as its
  definition names them (audit B4).

- Australian Soil Classification: when the ESP of the upper 0.2 m of the
  B2t spreads over two Sodosol classes and none covers its major part,
  the class is that of the thickness-weighted ESP (Sodosols, great
  groups) (audit B5).

- Australian Soil Classification: the residual Tenosols reached past
  orders the data leave undecided keep their name, with grade C at most,
  the undecided orders in `$provisional_because` and a warning, as in
  the USDA key; `readings.yaml` now says so (audit C3; behaviour
  unchanged since 0.9.487).

- [`benchmark_natsoil()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_natsoil.md)
  and
  [`benchmark_sali()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_sali.md)
  no longer count an Arenosol given to a surveyed Tenosol or Rudosol as
  agreement when the label is of the 3rd edition, which introduced the
  Arenosols (the edition a SALI report cites, or a NatSoil description
  dated 2022 or later); the results gain a `third_edition_label` column
  (audit C4).

- Australian designations: suffix letters after the subdivision digits
  (Bt1k, Bt2n, Ap1j, Ap2cc) are read, and a designation of suffix
  letters alone (k, m) keeps an unknown role but its suffixes are read;
  A0 stays an unknown role (audit C9).

- [`load_natsoil_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_natsoil_pedons.md)
  reads total gypsum (method 11A1, %) into `caso4_pct` (28 NatSoil
  horizons) (audit C11).

- Effect (measured on NatSoil, 9,700 pedons with an ASC order, and
  Queensland SALI, 5,716, against 0.9.494): order agreement NatSoil
  44.03 to 44.27 %, decided 1,306 to 1,329 (decided agreement 74.50 to
  74.42 %); SALI 34.94 to 37.93 %, decided 1,042 to 1,095 (83.21 to
  83.93 %). Orders changed: NatSoil 59 (agreeing 5 before, 28 after:
  Dermosols and Kandosols to Chromosols, Sodosols, Kurosols), SALI 203
  (2 before, 173 after, mostly to Hydrosols on tidal landform elements).
  Great groups changed with the same order and suborder: NatSoil 78,
  SALI 131 (mostly new Calcic, also Eutrophic and Massive); names
  changed: NatSoil 194, SALI 363. Edition figures with the 3rd-edition
  labels uncredited: decided edition agreement NatSoil 75.47 to 75.24 %,
  SALI 84.84 to 84.66 %.

### Chinese Soil Taxonomy (CST 2001): the audit of 2026-12-06 (decided 2026-12-08)

- Rust mottles: the cumulic and anthrostagnic epipedons and the
  hydragric horizon (pp. 25, 27, 34) read rust mottles as the redoxic
  features do (`.cst_rust_mottles()`): a mottle colour of chroma 3 or
  more; a mottle recorded as “none”, “absent” or “-” is none, and a grey
  mottle (10YR 6/1) is no rust. The amount (“much”) is not read. A built
  B1 with Ap1 mottles “none” or grey now keys to Typic Ferri-Udic
  Cambosols instead of Stagnic Anthrosols (audit B1, B2, decision 7).
- Hydragric horizon item 5 (p. 35): a well-developed prismatic or
  angular blocky structure; subangular blocky fails, a blocky structure
  of unstated kind or a grade not recorded is undecided (the WRB
  hydragric horizon stands in as before). B1 with a subangular Bg: Typic
  Ferri-Udic Cambosols (audit B6).
- Agric horizon (p. 33): item 4 asks the pH and the base saturation both
  higher than the layer below (audit B3); item 5 (Olsen P) is read only
  through the phos-agric horizon of the Fimi-Orthic Anthrosols, so Olsen
  P not measured no longer leaves the Agric subgroups undecided (audit
  B4, decision 6).
- Albic horizon (pp. 26-28): a cultivated layer (Ap, the plough pan P)
  and a layer of an anthropic epipedon are no albic horizon; an
  undesignated layer of albic colours is undecided and the WRB albic
  horizon does not stand in for it. Trunic on an undesignated first
  mineral layer is undecided. The package’s B1.2 example keys past Albic
  to its next subgroup (B1.2.3); B1 with dry values: Endogleyic instead
  of Albic Fe-accumuli-Stagnic Anthrosols (audit B5, C5, decision 9).
- Glossic evidence (Table 3.1, p. 30): narrow tonguing only, under 15 %
  albic materials, 2 mm wide or more and narrower than the glossic width
  for the texture. The J2.4.3 and J2.5.2 subgroup examples were
  rewritten to narrow tonguing (audit B7).
- Histic evidence (pp. 21-22): with the saturation days not recorded it
  passes only when the carbon of both kinds is met, and is undecided
  where only one is (audit C1).
- Structure not recorded leaves undecided the platy layer of the aridic
  epipedon, the claypan structure and the alkalic horizon and its
  evidence (it was absent); surface crusts not recorded stay absent
  outside the aridic regime (audit B8, C2, decision 8).
- Notation: the Chinese field letters (the redox r of Cr, the paddy P,
  W, G) are read only when `site$designation_system` declares nothing or
  the Chinese notation (`.cst_notation()`). Under FAO, WRB, USDA, KST,
  NASIS or SiBCS a Cr is a paralithic contact; under the KA5 P and G are
  subsoil horizons and Cr is undecided; other declared notations leave
  these letters unread. The KA5 example DD (Ah, P, eC) now keys to Typic
  Claypani-Udic Argosols instead of reading its Pelosol P as a plough
  pan (audit C3, C4, decision 10).
- Regimes (pp. 51, 54): a recorded anthraquic or anthroaquic regime
  reads as anthrostagnic, flagged (audit A2, decision 1); paddy records
  give the anthrostagnic regime ahead of a recorded aquic one, flagged,
  so B1 recorded aquic keys to Stagnic Anthrosols again instead of
  Ochri-Aquic Cambosols (audit A3, decision 2).
- Ustic Cambosols (M3, p. 146): irrigation not recorded reads as absent,
  with a note (audit A4, decision 3).
- Residuals \[E2\], \[A1.4\], \[A2.5\] reached past an undecided class
  of their level keep their name, as the USDA key does: grade C at most,
  the undecided classes in `provisional_because`, and a new warning
  naming them (audit A5, decision 4 as aligned on 2026-12-08).
- Vitric Andosols (pp. 89-90): the texture window still ends at a lithic
  or paralithic contact; the reading now records that the text names the
  lithic one only (audit A6, decision 5).
- A class assigned on an open reading with an alternative in
  `$candidates` has grade C at most (audit C6, decision 11): J3.1.1
  without the Childs test, A to C.
- Docs: the help page and file header of
  [`classify_cst2001()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cst2001.md)
  no longer say the subgroups of orders H to N are not keyed (audit A1);
  `correlation.yaml` notes the “Leptisols” misprint of Table 4.3.
  Thirteen new readings (2026-12-08) in `readings.yaml`.
- Effect: of the 781 CST examples (suborder, group, subgroup,
  near-miss), 767 of 767 class examples still reach their own class; one
  result changes (the B1.2 group example: Albic to B1.2.3, grade A to
  C); grades 720 A and 61 C before, 719 A and 62 C after. Blanking
  structure_type in the 767 class examples: 203 names change either way,
  but those changed with no undecided class drop from 9 to 0 (214
  instead of 178 results now undecided). ISIS benchmark (51 Chinese
  profiles) unchanged: order 25 of 50, suborder 22 of 49, group 14 of
  49, subgroup 0 of 1.

### French keys (RP 2008, CPCS 1967): the audit of 2026-12-06 (decided 2026-12-08)

#### Référentiel pédologique 2008

- The evidence grade of an RP name is now C at most when the attachment
  is not sure: \[non rattaché\], a provisional name, an imperfect or
  simple-or-imperfect attachment, or a horizon read on a lower grade (p.
  XVII). It came from provenance only, so 939 of 974 ISIS profiles were
  graded A (audit A1, C8).
- `.rp_salic()` reads the measured EC first. An EC upper bound
  (`ec_max_dS_m`, the ISIS 1:2.5 bound) can now only rule the salic
  character out (pp. 24, 294-296); it no longer proves it (A2).
- The nearest references now rank a failed clay contrast by how far it
  misses its band, so the néoluvisol that misses by 0.07 of index is
  listed (p. 64; A3).
- Silandosols eutriques: the 30 cm S/CEC window starts under an Avi
  cover up to 50 cm (pp. 81-82; A4).
- Arénosols: a description that ends above 120 cm leaves the sandy test
  undecided (new `described_to_rp()`, p. 99; A5).
- Chernosols typiques and mélanoluviques: the Ach must not be
  carbonated. The mélanoluvique S/CEC is tested in the Ach and in the
  BTh separately (p. 127; A6, A7). Rankosols: neither the A nor the R
  may be carbonated (p. 276; A8). An acid pH still rules the carbonates
  out, and a rankosol with no A (on an Xc) passes the test (new
  `none_ok` argument of `carbonated_rp()`).
- Planosols: only wide, deep tongues exclude the contact. Narrow tongues
  pass, and plain “tongues” or a contact topography not recorded are
  undecided (p. 259; A9 and the unmeasured topography item).
- Y: Ys needs CaCO3 under 20 % and Yp under 40 %. With CaCO3 not
  recorded the kind stays open, and the sequences read the layer as
  undecided between its kinds (pp. 197-198; A10).
- Luvisols: when a BT clay is not recorded, the contrast is decided only
  if no higher clay in that BT could change the verdict (pp. 225, 401;
  A11).
- Veracrisols: the vermic Ah must be more than 50 cm thick (p. 314;
  A12). Organosols: the 10 cm minimum is strict (p. 238; A13).
- A ploughed Ach passes the structure test (pp. 12, 126, 128; A14).
- Strict limits (“\> 12 %”, “\< 3,5”) are no longer met at the limit
  itself (the new `strict` argument of `.rp_tol()`):
  - F: clay over 12 % and CEC under 16 cmol+/kg (pp. 150-151);
  - X: more than 10 cm (p. 24);
  - U: pH under 3.5 (p. 25);
  - Aso: carbon over 12 g/kg (p. 13).
- Sca: CaCO3 not recorded in the layer or the layer below leaves the
  “less CaCO3 than below” test undecided; it passed before (p. 15).
- Reductic G: no colour recorded leaves it undecided, except on a well
  or excessively drained site. A perched groundwater counts as a wet
  sign (p. 21; C5, decision 14).
- Decision 1: a BT under the néoluvisol minimum is read as an S with
  clay coatings. It gives brunisol eutrique or dystrique “luvique” as an
  imperfect alternative (p. 230, Annex 7 p. 396).
- Decision 2: an E or a BT between the A and the parent material fails
  the rendisol and magnésisol sequences (pp. 112-123).
- Decision 3: a weakly cemented BP is no alios (pp. 269-270).
- Decision 4: thiosols need every TH within 50 cm to be acid (p. 309).
- Decision 5: a sodic overlay with Na 15 % or more and the structure not
  recorded is undecided (p. 24).
- Decision 6: coordinates never decide the permafrost. Ice alone leaves
  it undecided (p. 135).
- Decision 7: RT from variegated colours needs a colour of 5YR or redder
  and no gley matrix (p. 152).
- Decision 8:
  - grisols need a BTh starting between 30 and 50 cm (p. 193);
  - fluviosols typiques A-Jp-D attach past 80 cm (pp. 185-186);
  - Sg is among the ferrallitisol exclusions (p. 162);
  - the brunisol A must be biomacrostructured (undecided when not
    recorded; a ploughed A passes, p. 104);
  - a stacked BP is compared with the first non-BP layer above (p. 267);
  - a peyric run cut by the end of the description is undecided
    (p. 250);
  - the double pélosol brunifié and brunisol eutrique is written as the
    vertisol doubles are (pp. 247, 325).
- The CPCS “A2 over B” sign is kept with no declaration, so A1 A2 Bt C
  gives luvisol typique (Annex 6; C4).
- The trace no longer lists missing attributes for a failed reference
  (C9).
- A measured organic carbon decides the -ho over the RP notation (8 +/-
  2 to 30 +/- 5 %, pp. 65, 238) where they contradict: an Aho with the
  carbon outside the band and its tolerance is read as an A, and an A or
  Aca with the carbon inside the band (not only within its tolerance)
  takes the -ho; within the tolerance, or with the carbon not recorded,
  the letter decides (audit A15, by Hugo’s rule of 2026-12-08 that a
  measured value wins over the letter). The organosol saturé example
  with 3 % carbon in its Aho is now \[non rattaché\].
- The examples that the new tests left undecided now record the data:
  - chernosols typiques and mélanoluviques: CaCO3 and effervescence;
  - brunisols eutriques and dystriques: biogenic aggregates;
  - planosols distaux and structuraux: contact topography;
  - grisols hapliques: the BTh now starts at 30 cm, not 25 (decision 8).

#### CPCS 1967

- Sub-classes VII-2 and VII-3 use the textural B of VII/12: the measured
  clay index and its increase (pp. 46-48; B1).
- X/36 sols ferrallitiques lessivés: clay index 1.4 or more, and clay
  films in any amount.
  [`textural_b_leached_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  gains a `ferrallitic` argument (p. 70; B2, decision 9).
- VIII-3 now needs a true A2 or a G above the B. A hydromorphic sign in
  the top B row no longer makes it (pp. 50-54; B3). The deep-hydromorphy
  subgroups keep B rows with signs (p. 51; B4).
- The notes of V/122 and V/322 now agree with the code (B8).
- A profile declared in RP notation is translated by Annex 6 reversed
  before the CPCS key reads it (RP p. 393; C1).
- Declarations such as “CPCS-1967” or “cpcs_1967” are recognised (C2).
- A blank designation inside a designated profile is read by its data
  row by row, for the A2 and B rows. Andic material is read before
  [`cambic()`](https://hugomachadorodrigues.github.io/soilKey/reference/cambic.md)
  (pp. 11-13; C7, decision 15).
- VII/124 tests name the attributes they lack when undecided (C9).
- Decision 10: the clay increase is more than 4 %, and VII/114 is capped
  at a clay index of 1.4 (p. 46).
- Decision 11: the “encroûtement” step counts only inside a calcic
  horizon. The readings are corrected.
- Decision 12: A1 A2 (B) C gives sols bruns, with a trace note and a
  warning.

#### Effect

- Effect, measured on 1140 profiles: the 110 RP examples, the 12 CPCS
  examples, the 44 canonical profiles and 974 ISIS profiles (0.9.494 -\>
  0.9.495).
  - RP examples: all 110 still attach simply to their own reference.
    Their CPCS class changes in 46 of 110, from the Annex 6 translation.
  - ISIS, RP key:
    - the name changes in 91 profiles;
    - \[non rattaché\] goes from 478 to 538;
    - salisol, sodisalisol and salisodisol names go from 53 to 4;
    - grade A goes from 939 to 123, and grade C from 0 to 816.
  - ISIS, CPCS key: the class changes in 61 profiles; grade C goes from
    389 to 394.
  - The 14 French ISIS profiles: the RP name changes in 2, and 12 stay
    \[non rattaché\].
  - Canonical profiles: the RP name changes in 3 (\[non rattaché\] goes
    from 25 to 27), and grade A goes from 44 to 9.

### German key (KA5 2005): the audit of 2026-12-06 (decided 2026-12-08)

- The salt prefix z is no longer tidal evidence in the semiterrestrial
  gate, the Marschen or the Strand; only tm, tb and tp count there, and
  z only on the F at the GOF (Tab. 46 no. 11, p. 267). Inland salty
  gleys and pseudogleys no longer reach the Kleimarsch (audit A1).
- The tidal zone is read before `subaqueous`, so a Watt recorded under
  water stays class I (pp. 255-256, 284; A5).
- An aX row makes an Auenboden only in the present solum with its top
  under 4 dm, or with the floodplain site record (pp. 234, 238, 286;
  A2).
- An anthropogenic soil goes to the Podsole only for a podzol whose Ae
  starts above or in the M, E or R body (A3).
- Strand: a G under 2 dm is typical (“meist”), not required; the UeA is
  the default with a note (A4). The near-miss Strand example is now a
  Normstrand.
- When no class of Tab. 51 fits, the result says so (p. 288); the
  sentence on missing horizon differentiation is given only without B,
  S, P, T, E or M horizons (A6).
- The Ap is the ploughed topsoil whatever its humus (B1); a patchy first
  row under 2 cm is an Ai before an Ah (B2).
- The Ah humus minimum takes the texture class of Tab. 30 per Bodenart,
  not the main group (Sl4 and Slu now class 1); the reading is amended
  (B3).
- The Bs must be redder than the rows above and below it, so a last-row
  Bs is no longer redder by default (B4). The Bfv must also be a Bv
  (p. 95; B5).
- A dense Sd is read without visible marbling from the measured kf and
  air capacity (pp. 102-103; B6).
- The hidden A part of the subtypes needs the row’s own Ah minimum (B7).
- An Axh left open on the data is an Axh or an Ah (Axp or Ap), never a
  C; the three ISIS profiles that stopped at the Terrestrische Boeden
  now key to a Normparabraunerde (B8).
- Horizon tests: z on every master that takes it and c on the M (p. 84,
  106; B9); the Gr combines only with the Ah, and the Ah-Gr is written
  on the data (p. 105; B10), so the Humusnassgley is decided; the Al
  must be lighter than the Ah above it as well (B11); the P boundary is
  clay over 45 % (p. 100), the Oh over 70 vol-% fine humus, and both now
  come from `thresholds.yaml` (B12).
- A Bt written in the notation whose measured clay difference fails is
  read on the data, with a note (B14 and the general decision that a
  measured value contradicting a designation letter wins). The
  difference is taken against the row above the Bt run, rows with a Bt
  part included; the Btv of the Parabraunerde-Braunerde keeps its own
  band (p. 217; C14).
- Bj, Cj and Bku stay notation-only; Ahe humus minimum and “ausgepraegte
  Tonhaeute” readings recorded in `readings.yaml` (B13, decisions 14 and
  15).
- A lower-case prefix is a KA5 sign only when every prefix is allowed on
  its master, and the vetoes are tested behind it (a bBw is no KA5 sign;
  C1).
- Moor suffixes m and v left open by the data (structure, colour or von
  Post missing) keep the H, but the earthified Moore types are undecided
  rather than silently refused (C2).
- A row with only one of Cp and Fep recorded is undecided between a
  podzolic B and a Bv (pp. 96-97; C3).
- When the classes under the level the key reaches are undecided, the
  name stays the class the key reaches; the undecided classes are listed
  in `$provisional_because` (printed as “Provisional”), a warning names
  them, and the evidence grade is C at most (C4, aligned with USDA on
  2026-12-08). A horizon decided by a stand-in or on a lower grade of
  evidence (the “horizons:” entries) also caps the grade at C (C5).
- The variety summary is one row of the flattened trace, no longer read
  as classes (C6). The VV and VW names fill their dots with the cover
  keyed without class V, or warn that it keys to no type (p. 226; C7). A
  conflict of the notation with the data for the Fahlerde is reported in
  the notes, not only in the trace (C8).
- Checked against the KA5 text: the Tschernosem needs an Axh of 4 dm or
  more (p. 210, Tab. 51 p. 286) and the Pararendzina subtypes
  (pp. 209-210) have no Tschernosem-Pararendzina, so an Axh of 39 cm
  keys to a Pararendzina; nothing added, a test covers it.
- Effect: on the 618 example runs (56 types on three routes, 225
  subtypes on two), 2 names and 30 grades changed; grades A/C went from
  496/122 to 470/148 (data-route Moore, Watt, Strand and subhydric
  soils, Y and D subtypes and the C4 levels to C; LL on the data to A;
  the near-miss Strand now a Normstrand, the GNh example a
  Humusnassgley). On the 18 classified ISIS profiles, 3 names changed;
  agreement with the labels rose for classes from 4/16 to 6/16 and for
  types from 3/15 to 5/15; subtypes 0 agree (3 compared, was 2).

### Hungarian diagnostic soil classification (HSCS 2024): the audit of 2026-12-08

- The horizon designations are read in the notation the site declares in
  `site$designation_system` (Table 1, p. 6, adopts FAO 2006; audit C1,
  decision 13). FAO, WRB, HSCS, nothing declared, or an unknown value
  are read as before. In another declared notation the masters and only
  the suffixes of the same meaning are read: a USDA Cr is weathered
  bedrock, no longer a strongly reduced C (a USDA A/Bw/Cr profile is a
  Barnaföld, not a Réti talaj), and a USDA or CSSC g leaves the stagnic
  pattern undecided; a CSSC Bm, Bmy or Cy is no longer read as cemented
  or gypsic, its L, F and H read as folic O, its O as peat, its Ae as E;
  outside FAO an i is slickensides only where written ss (a SiBCS Bi is
  not); a declared older notation has its A2 read as E, its B3 as BC and
  its “(B)” as Bw.
- The `missing` lists of the type gates and of the subtype and variety
  properties name only what is not recorded: nothing once a test is
  decided, else the attributes some row lacks, or `bottom_cm` when what
  leaves it open is the soil below the description (audit C5).
- Human-made material (8.4, p. 28) includes material dug up and spread
  elsewhere: a layer whose `layer_origin` names fill, terric material,
  spoil, dredged material, refuse or rubble counts 100 % in the
  Antropogén key’s 20 % and in műtermékes (audit A1, decision 1). A
  brown earth with 25 cm of fill at the surface is an Antropogén talaj.
- Clay films not recorded on a designated row without t are absent
  (route b of the clay accumulation horizon, p. 25); undecided only on a
  row with no designation (audit A2, decision 2). Ploughed chernozems
  with an Ap over AB and Bk are Mezőségi talajok, no longer left with
  the Agyagbemosódásos type undecided.
- Clay of 30 % for the Duzzadó agyagtalajok (p. 14) and base saturation
  for the Mezőségi talajok (p. 17) are read from the mineral soil
  surface: a litter layer no longer makes either type undecided (audit
  A3, decision 3).
- A B directly on continuous hard rock of the same material has its
  structure compared with the massive rock for the cambic horizon
  (p. 25); its colour stays undecided (audit A4, decision 4). An A/B/R
  profile with a pedal B is a Barnaföld.
- The mottles of a g row (without l or r) are the perched-water pattern
  of p. 27 and no longer count as the groundwater gley pattern of the
  Réti talajok and glejes; reduced colours still count (audit A5,
  decision 5).
- With no rock recorded, a description that ends above 25 cm
  (Kőzethatású talajok, p. 11) or above 100 cm (Mezőségi talajok,
  criterion 4), not on rock, leaves the rock below it possible:
  undecided, no longer absent (audit A6).
- The dry colour of the humic horizon (value and chroma 5 or less,
  p. 24) not recorded is undecided, no longer passed (audit A7; Hugo’s
  alignment of 2026-12-08 with the rule that colour not recorded is
  undecided).
- Carbonate degrees (pp. 29-31): the 15 cm are of material of that
  degree or a stronger one, and the row names the strongest that reaches
  15 cm (audit B1, decision 7); 10 cm at 3 % over 10 cm at 6 % is now
  gyengén karbonátos.
- The humus classes, fekete and mély humuszos rétegű read the humic or
  the umbric horizon (the umbric is a humic horizon with base saturation
  below 50 %, p. 24): an acid Agyagbemosódásos talaj with 1.5 % organic
  carbon is “humuszgazdag, umbrikus” (audit B2, decision 8).
- Where continuous hard rock lies less than 20 cm below the mineral soil
  surface, the humus class is read from the surface horizon’s organic
  carbon (the Köves-sziklás váztalajok table lists the classes, p. 10;
  audit B3, decision 9): the rocky example is “Igen erősen humuszos
  Köves-sziklás váztalaj”.
- Nyers is the raw surface of 8.1 (p. 24): no diagnostic surface horizon
  (organic or anthropogenic) and surface organic carbon below 0.2 %; a
  subsurface horizon no longer undoes it, so the five tables that list
  it (pp. 12, 13, 14, 18, 20) can name it (audit B4, decision 10).
- A row of the surface humic or umbric horizon is no longer also a
  subsurface horizon for fakó (p. 29): a dark AB over a clay
  accumulation horizon is not fakó (audit B5).
- “Within X cm, at least Y cm thick” counts only the part of the layer
  above X, for the carbonate degrees, gipszes, szolonyeces, szoloncsákos
  (15 cm), magnéziumos, rozsdabarna (30 cm), glejes, lejtőhordalékos,
  öntés (25 cm), vörös (150/15 cm) and the Mezőségi key’s secondary
  carbonates (15 cm within 100 cm, p. 17) (audit B6, decision 11). The
  steppe example’s Ck at 90-130 cm gives 10 cm: “Középmélyen közepesen
  karbonátos”, no longer erősen.
- `properties.yaml` cites p. 31 for savanyú, sekély, száraztőzeges and
  szennyezett (was 32) and p. 8 for textúra (fekü) (was 35) (audit B7).
- A row with no designation and no recorded soil property may be rock:
  the Köves-sziklás and Kőzethatású types are undecided where it begins
  within 10 or 25 cm (audit C4, decision 12).
- New offline benchmark `inst/benchmarks/hscs_isis.R`
  (`hscs_isis_benchmark()`): the 20 ISIS profiles from Hungary against
  their genetic unit mapped to the HSCS type by section 9 (pp. 38-46),
  with the alternatives the text allows (audit C7, decision 14).
- `readings.yaml` records the decisions above;
  [`?classify_hscs2024`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_hscs2024.md)
  says the declared notation is read.
- Effect: the 15 examples keep their types; 3 names change
  (rocky_skeletal gains “Igen erősen humuszos”, steppe “erősen
  karbonátos” becomes “közepesen karbonátos”, clay_illuvial loses “igen
  erősen humuszos” as its A has no dry colour). ISIS Hungary: types
  unchanged, 7/20 strict and 9/20 with the alternatives (as before), 18
  of 20 provisional (SZK and RET undecided), names unchanged; the
  Agyagbemosódásos type is now decided in 3 profiles (HU004, HU005,
  HU008). `missing_data` entries on the 35 profiles fall from 737 to
  137, and those naming an attribute recorded in every horizon from 310
  to 0.

### Japanese keys (SCSJ 2017, CSCJ 2011): audit of 2026-12-06

- Kuroboku feature, immature kuroboku feature, Andic subgroups and
  podzolic accumulation by analysis: with Feo missing, Alo alone is read
  as a lower bound of Alo + 1/2 Feo, so Alo of 2.0 % (1.2 % for the
  Andic subgroups, 0.5 % for the podzolic horizon) already decides (SCSJ
  IV.2 pp. 25 and 27, III F p. 13, III I p. 14). The Andosol example
  without the coefficient keys as Humic Allophanic Andosols, no longer
  as Calcareous Eutrosols (audit A1).
- CSCJ: in layers of volcanic ejecta the kuroboku feature is read from
  the phosphate absorption coefficient or the P retention only, as the
  flow chart of IV.5 sorts them (pp. 25-26); Alo + 1/2 Feo stands in
  only outside them (audit B4, decision 5).
- A designated B horizon whose colour is not recorded is undecided for
  the bleached horizon, which is defined by its colour (IV.1, p. 23),
  instead of unbleached (audit A2).
- The Podzols’ “no red-yellow layer”, the “no red-yellow layer, no argic
  horizon” of the podzolic accumulation horizon, and the Podzolic,
  Bleached and Reddish subgroups are read to about 1 m, the depth the
  system classifies on (I, p. 1): a red 2C at 120 cm no longer turns a
  Podzol into a Regosol (audit A3).
- The Japanese texture classes are read: `texture_class_jp`, or a
  Japanese code or word in `field_texture` (SiL, LiC, CoSL …; JSP 1997,
  p. 30). S and LS are loamy sand or coarser for the Sandy Regosols and
  the weathered horizon’s criterion 3 (SCSJ III J p. 15, IV.1; CSCJ VI J
  p. 44, IV.1 p. 20). A loamy sand recorded only as `texture_class_jp`
  no longer keys a Brown Forest soil (audit A4, B1, B2). readings.yaml
  states that the lab line (silt + 2 clay of 30, silt 2-50 um) is the
  USDA one, borrowed, as the Japanese classes follow the ISSS fractions
  (audit A7, decision 3).
- Red-Yellow soils (SCSJ): the 25 cm are added up (“sekisan shite”, II F
  p. 4) over the red-yellow layers, to about 1 m, of the argic
  horizon(s) whose top is within 50 cm, or over the red-yellow weathered
  horizons whose top is within 35 cm; the reading of 2026-11-01 (one run
  of adjacent layers) is replaced (audit A5, decision 1).
- In an undesignated horizon whose moist hue is recorded and is not 10Y
  or bluer, a dipyridyl reaction, clay coatings or mottles not recorded
  are absent (field observations are recorded when present); with a
  neutral or bluer hue, or none, they stay undecided (audit A6, decision
  2).
- CSCJ Man-made soils: the great group of a fill’s material is named by
  its features in the order of the key (peat, kuroboku, dark red,
  alluvial, red-yellow; IV.3 p. 23, VIII p. 58); the fill is keyed on
  its own only when none applies, and one that then keys as the residual
  Regosols (criterion 1 allows no horizons in a fill) leaves the
  heterogeneous-material criterion undecided (a fill that keys as Sandy,
  Volcanogenous or Lithic Regosols is named by that material). A 40 cm
  fill of red-yellow Bt material over the Red-Yellow example now keys
  Red-Yellow, not Upland Reformed. The Reformed soils’ fill phase names
  its material the same way (audit B3, decision 4).
- Notation. In a declared KA5 (KA6), RP 2008, Russian 2008 or CPCS 1967
  notation only the letters that mean the same as in the Japanese
  notation are read (masters H, A, B, C, G, and E and R where they are
  eluvial and hard rock; suffixes t, s, h, k, p, g, o and r of a G; the
  KA5 v as a weathered B); the conflicting ones are left unread: KA5 R
  (deep-ploughed), E (Esch), F (subaqueous); RP L and O codes, S, BT,
  BP; CPCS A0, A00, A2 and the s of a C (gypsum); the Russian s (salts).
  A KA5 Rigosol no longer keys Lithosols (audit C1, decision 6, as the
  HSCS decision 13).
- L and F are the forest floor only on top of the profile (under nothing
  but L, F or O horizons) and only in the Japanese or an undeclared
  notation; an L or F under peat or a mineral horizon, or in a declared
  FAO, USDA or KA5 notation, is not read. Low-moor Peat soils with a
  deep L no longer become Terrestrial Regosols (audit C2, decision 7).
- A0 and A00 of the forest surveys are read as O in the Japanese or an
  undeclared notation, as readings.yaml records (audit C3).
- A Cr is a strongly reduced C (the Japanese G) also under the declared
  fao1977, fao1990, isric and hscs notations (p. 31; CSCJ p. 26) (audit
  C4, decision 8).
- An unreadable designation no longer ends the humic surface horizon for
  certain: Humic and Cumulic are undecided, with `designation` listed as
  missing (audit C5).
- New offline benchmark `inst/benchmarks/jp_isis.R`: both keys on the
  four ISIS Japan profiles, the old Japanese names scored at the great
  group they map to (audit C7, decision 10).
- Effect: the 10 SCSJ and 10 CSCJ examples and the 4 ISIS Japan profiles
  keep their names and provisional status under both keys. The 20
  examples with their designations removed: SCSJ 4 great groups
  recovered (Man-made, Stagnic, Eutrosols, Brown Forest instead of
  provisional Terrestrial Regosols), provisional results 8 to 3 of 10;
  CSCJ the same 4 recovered, provisional 7 to 3 of 10. Built profiles of
  the audit (A1, A3, A4, A5, B3, C1 to C5) key as the audit expected.
  The examples of the other notations keyed by the Japanese keys (220
  examples of the KA5, RP 2008, Russian 2008, CPCS 1967 and HSCS
  readers, both keys, 440 results): 27 names change (KA5 5, Russian 6,
  RP 16; CPCS and HSCS none), 4 of them at great group (Brown Forest to
  Regosols twice, Regosols to Stagnic and to Eutrosols once each), 2 RP
  results become provisional. ISIS benchmark: great group 2 of 4 under
  both keys, as before (the loader issue C6 remains).

### New Zealand Soil Classification (audit of 2026-12-06, Hugo’s decisions of 2026-12-08)

- A designated mineral horizon without g or r whose moist matrix has
  low-chroma colours and which gives a positive Childs’ test is now
  reductimorphic whatever its letter (Diagnostics, p. 35): the measured
  values win over the letter, which decides only when either is missing.
  A Bw of chroma 1 and hue 5Y with a positive Childs’ test now opens the
  Gley Soils (it keyed Mottled Immature Semiarid Soils); the trace of
  the Gley gate names the horizons so read.
- Semiarid Soils: the 150 cm limit now applies when the texture group is
  predominantly sandy or sandy-skeletal (more than 35 % coarse rock
  fragments), by thickness of the mineral horizons (p. 44);
  sandy-skeletal was ignored and rows were counted (audit A3).
- Coarse rock fragments not recorded are none everywhere in the key, as
  the Ultic and Granular gates already read them; the vitric material
  (Pumice Soils) and the Melanic Soils read them as undecided (audit
  A5). They stay undecided where the description shows fragments of
  unknown amount (a stony, gravelly or bouldery texture word, a gravel
  share, a recorded weathering).
- The order key reads the weathering of the rock fragments in Ultic
  2(c), Melanic 4(a) and Granular 1(b) (pp. 42-45); it never did (audit
  A6). It reads `weathered_fragments_pct` only, as Hugo decided on
  2026-10-29 (`weathering_stage` describes the parent material, not the
  clasts; a share not recorded reads as none). A weathered share passes
  Ultic 2(c) and leaves “very highly or completely weathered” (Melanic
  4(a), Granular 1(b)) undecided, since it does not tell the stage.
- An order gate whose mineral soil surface is undecided (top rows with
  no designation and no carbon) is read at every surface those rows
  allow and holds or fails when all agree; it was undecided outright,
  and such profiles fell through to Raw Soils (audit A7).
- Melanic Soils: moderate or strong pedality with the ped size not
  recorded leaves “less than 60 mm” undecided; it passed (audit A9,
  p. 43).
- Aged-argillic Semiarid Soils: the red colour must hold in a part 10 cm
  or more thick of the argillic horizon, as for the Aged Argillic Pallic
  Soils; any row passed (audit B1, pp. 110, 141).
- [`read_nsd_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_nsd_pedons.md):
  the 3rd-edition codes BFAC and BFAL are read as withdrawn (order and
  group only); they were recoded to BFCA and BFLA, which do not exist
  (audit B4, p. 68).
- [`read_nsd_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_nsd_pedons.md):
  the older forest-floor notation is read as litter (F and F&H as Lm, H
  as Lh, L&F, LFH and the other composites as L), and an FAO H with no
  prefix as Lh unless the soil is poorly or very poorly drained, when it
  stays peat (O) (audit C1, C2; 3rd ed. p. 35, 4th ed. p. 41). Roman
  lithologic prefixes (IIC, (II)B, IIuC) are read as Arabic, (B)1 as
  Bw1, and older forms left in `designation_fao` (B2g, AG, AP, BW1, OH,
  OF) as the current ones (audit C3).
- A mineral row with no designation and no eluvial horizon above it may
  be a Bh or a Bs with dark coatings: its podzolic-B status is undecided
  unless its colour or carbon rule out the Bh and no strong
  reactive-aluminium test makes it a possible Bs (audit C9, p. 34); it
  was not one, so a profile without designations never keyed Podzol
  Soils.
- A designation “Band” is a B horizon, no longer a B with the suffixes
  a, n and d (audit C10).
- [`classify_nzsc4()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_nzsc4.md):
  `$missing_data` carries an attribute `"by_class"` naming, for each
  undecided class, the attributes its test lists as missing (audit C13).
- Granular Soils 2(a) reads a reductimorphic horizon within 30 cm of the
  mineral soil surface only, and 1(b) needs the fragments very highly or
  completely weathered; Anthropic Soils 2 needs manufactured material
  overlain by more than 30 cm; the subgroups OFA, OMA and OHA are Acidic
  (not Acid) Fibric, Mesic and Humic Organic Soils, and PXMJ is
  Mottled-argillic Fragic Pallic Soils: all as the printed edition
  behind the DOI (pp. 45, 46, 98-99, 108). The code AMZ and the wider
  window of UPT keep the later Quarto source. Every variant is recorded
  in `readings.yaml` (audit A1, A2, B3).
- A transitional horizon whose first master is A (AB, A/B, AC, AE) can
  be a distinct topsoil, judged by colour and thickness (p. 24); only a
  row designated A could (audit A4).
- Brown Soils part 2 leaves out B horizons below a lithologic
  discontinuity, as part 1 does (audit A8, p. 46).
- Melanic Soils: a calcareous or mafic rock named only as a lesser part
  of the parent material (minor, little, small, some, trace, occasional,
  scattered, rare, or after “with”) leaves “predominantly derived”
  undecided; any mention passed (audit A10, p. 43).
- Tephric soil material: measured volcanic glass decides (10 % or less
  not tephric, more than 40 % tephric, 10-40 % only on an andesitic or
  basaltic source or an origin naming tephra); the origin word decides
  only without glass (audit B2, p. 39).
- [`read_nsd_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_nsd_pedons.md):
  stones recorded by weight only (`stones`, `stonesairdry`, kept in
  `coarse_fragments_wt_pct`) are converted to volume for
  `coarse_fragments_pct` (stones 2.65 g/cm3, fine earth at the bulk
  density, else 1.3) (audit C6); a stony, gravelly or bouldery texture
  modifier is kept in `coarse_fragments_noted` (now in the horizon
  schema and `ATTRIBUTES.md`) and leaves the amount of fragments
  undecided (audit C7); the landform’s genesis is kept in
  `site$landform_genesis`, and a fluvial genesis (not glacio-fluvial) is
  read as a fluvial landform (audit C8, p. 26).
- `readings.yaml` records that the older B1, B3 and A3 stay B and A
  horizons, as the NSD’s own conversions read them (audit C4), and that
  open bottoms (“\>”) keep the recorded depth (audit C5).
- The 15 package examples key as before.

### Russian soil classification (KIDPR 2008): audit of 2026-12-06

- A layer in which key 2.1 finds no diagnostic horizon (position 66,
  p. 27) between two horizons no longer makes “directly over” false: it
  may be a transition (p. 36), so the answer is undecided. A / B massive
  / Bg / Cg in FAO letters now names the gley soils (CH) as undecided
  instead of ending with no division and nothing provisional (audit A1).
- The stratified body of the stratozems must be more than 40 cm thick,
  as pp. 28, 39 and 128 print it; RY 0-40 over D is no longer a
  stratozem with no type and a false “not provided” note (audit A3). A
  deposit of exactly 40 cm stays the thin deposit of key 2.2, step 3,
  with the print difference of C.4, C.10, C.11 and C.20 recorded in
  readings.yaml (audit A2).
- Key 49 passes over transitions (Russian, or FAO and WRB EB, BE, E/B)
  to the middle horizon (p. 36): the sod-podzolic profile of the audit
  report (A-E-EB-Bt-Bt-C) now keys to Sod-podzolic soils (CA04) instead
  of Postlithogenic soils with no division (audit B1).
- 49a is read for sand, loamy sand and light loam only (p. 24; E,
  p. 43): a light horizon of medium loam or heavier with the texture of
  the middle horizon is E or EL undecided (audit B2).
- A whitish platy layer directly on hard rock is the lightest of the
  profile when no layer above is lighter (22.1, p. 18; whitish as E and
  EL are on p. 43, dry value 7 or more and chroma 2 or less, so a dark
  humus layer on rock stays a humus horizon): O-E-R is no longer read as
  a grey-humus lithozem (AY); on the rock the layer is E for sand to
  light loam, else E or EL undecided (audit B3).
- Layering recorded at the surface with no origin recorded leaves the
  deposit of key 8 undecided (criterion 1, p. 14), so RU, RY and RJ and
  trunk B are reachable on data (audit B4).
- The gley colours of the GY and G pages are every colour at moist value
  5-6, as p. 54 prints them; N, BG, B and PB keep soilKey’s chart at
  value 4-7, chroma 1 or less, recorded in readings.yaml (audit B6).
- ASN needs a moist value under 3 (p. 52); the BMK and AK cuts are kept
  and recorded (audit B7). The mixed layer of key 6 needs over 80 % of
  fragments (p. 53; audit B8). The feature nn takes iron concretions of
  10 % or more (p. 66; audit B9). The more than 5 cm of chapter 3 for
  AY, AJ, AK and H and the defaults AU (16a) and AJ (18a) are recorded
  as readings (audits B5, B10). The comment of keys 44 and 45 gives the
  50 cm the code reads (audit B11).
- Species: a layer with no top depth keeps its place in the profile (by
  its bottom) instead of sorting last, and the ground not recorded
  leaves the depths undecided instead of 0 cm; 13 silent species changes
  in the blanking runs become undecided or the class of the whole
  profile (audit C1). Depths are measured from the first layer under the
  O, small horizons (e, \[e-hf\], ao) included (p. 60, p. 136; audit
  C6). An AY or AJ over 30 cm names no species and the trace says so
  (p. 135). The bleached species reads E and EL only.
- The place of gleying reads the whole layer, not its top only: a gleyed
  layer that starts above 50 cm and reaches below it carries gleying
  below 50 cm, so a BTg of 45-80 cm is no longer surface-gleyed (book
  exercises; make_kidpr2008_example(“CA”) with designation\[4\] “BTg”
  drops “surface-gleyed”). The CL example (Gs 10-40, CGs 40-80) is no
  longer surface-gleyed either.
- KA5 horizons in capitals (SW, SD, GO, GR, M, P, T) no longer prove the
  Russian notation beside AH: AH-SW-SW-SD-SD-C and AH-GO-GO-GR-GR-C are
  no longer “Muck-dark-humus \[typical\]” with grade A (audit C2).
- A declared notation reads its own letters for the hints: the Canadian
  z is frozen, not salts; the FAO and WRB f is frozen on any master, not
  an iron B (audit C3).
- A chemozem whose original soil is named past undecided classes has
  grade C at most, as the 0.9.487 cap gives the levels of the key: 4 of
  4 CU runs with a designation blanked go from A to C (audit C4).
- make_kidpr2008_example(): CB writes BF (its BHF has 1.2 % carbon, the
  ochre BF) and CJ writes BMca (its BM has 1 % CaCO3), so blanking a
  datum no longer changes the name silently (audit C8). system.yaml
  names the release.
- Effect, measured on 832 runs (27 examples, the same without
  designations, 735 blanking runs of the examples, 31 canonical
  profiles, 12 Russian ISIS profiles): trunks, divisions and types
  unchanged everywhere except where a class became undecided; 1 example
  name changes (CL, surface-gleyed dropped); 38 blanking runs change
  their name, none above the subtype (18 top_cm blanks whose species are
  now undecided or the class of the whole profile, 4 by C8, 16 by the CL
  gleying; 21 runs list more undecided species), 4 more provisional
  (trunk B undecided in BC, CA04 among the undecided types of CA), grade
  A to C in 6 (4 chemozems, 2 BC); the 31 canonical and 12 ISIS profiles
  unchanged (all 12 ISIS still trunk C, grade C).

### South African soil classification (1991): the audit of 2026-12-06 (Hugo, 2026-12-08)

- Inanda is `Ia`, the code SASRI (1999) prints (S 46-47), no longer
  soilKey’s `[Ia]`, which looked like an undecided family (“Inanda,
  \[Ia\]1100” is now “Inanda, Ia1100 Himeville”); Longlands, Glenrosa
  and Cartref are tagged `sasri1999`, not `sat2018` (audit A1).
  Plooysburg keeps `[Py]`.
- Two consecutive layers undecided between the same codes are no longer
  joined into one horizon, so yellow-brown over red stays a completion:
  Kranskop and Griffin come back to their own candidate lists when the B
  has no hue (A2).
- An undecided name ends with “or not classified” only when some
  completion of the undecided layers gives no form; when every
  completion gives one, it lists the candidates only (“\[Undecided …:
  Bainsvlei (Bv) or Hutton (Hu)\]”) (A3). The sequences are enumerated
  (up to 500 completions); the 500 mm tests are not.
- A profile that no form takes is named “\[Not classified in the South
  African soil classification (1991): no form has the sequence …;
  nearest …\]” instead of `NA` (A7, C9).
- The pedocutanic B reads its cutans itself, no longer through the
  Russian cutan reader: carbonate neoformations and a clay content under
  90 % of the argic maximum no longer refuse it (S 31; K 53-55; FC 16).
  Clay films common or more decide; not recorded, soilKey’s argic
  horizon stands in only one way, flagged. A calcareous Valsrivier with
  no clay films recorded is Valsrivier (Va1112 Luckhoff), not “not
  classified” (B1).
- The second pass of the humic A reads signs of wetness in the first
  subsoil (T-humic iv), whatever horizon it is: a humic A over an apedal
  B with grey mottles is orthic (Magwa to Clovelly, Inanda to Hutton)
  (B2).
- Soft plinthic B: only mottles that are not grey and the concretions
  count toward the 10 % (S 33; decision 1): grey mottles alone no longer
  make it (B3). Mottle colours recorded that are not all grey with no
  amount recorded leave it undecided instead of absent (B4, C6).
- A recent deposit over a buried soil: a deposit of exactly 500 mm is
  set aside and the buried soil classified (G; K 38, 74, 75; decision 4;
  A6, B5); a deposit over 500 mm, classified, is no longer read as a
  description that stops above 1500 mm (it was undecided among 46
  forms), and a deposit that is all topsoil has the material of its
  lowest layer read under the A, flagged (a 60 cm aeolian layer: Namib)
  (B5).
- A layer with no top depth keeps its place among the rows instead of
  being moved to the bottom; the depths that depend on it stay
  undecided, also in the 500 mm tests and in FC 19 (C1).
- R6: a red and a yellow-brown apedal layer whose thickness is not
  recorded are two horizons or one of either colour, undecided, flagged,
  instead of merged into the upper colour (Griffin with the B1 bottom
  blank: Griffin, Clovelly or Hutton, not Clovelly) (C2).
- The texture in the name writes “pure sand” over 95 % sand (G) (C3).
- The letters of the designations (R rock, Cr, the master letters, the b
  of a buried horizon) are read with their FAO meanings only when the
  site declares no notation, the South African one or an FAO/USDA one;
  under KA5, RP, KIDPR and the like they are not read (a KA5 R is a
  Rigol) (C4). A surface designation that is not FAO letters (LA, AY,
  AU, PU) is no longer read as a subsoil: the surface layer is the
  topsoil (R9) (C5).
- A G horizon must follow the topsoil or the E directly (K 76 Arcadia
  note i, K 74 Dundee note iii, K 11 Inhoek note i; decision 2): vertic
  A, a non-diagnostic layer, G is Arcadia, no longer Rensburg (A4).
- “Within 500 mm” of saprolite is less than 500 mm (decision 3): exactly
  500 mm under a pedocutanic or podzol B is Valsrivier, Concordia …, no
  longer two forms broken by the order (A5).
- The unconsolidated material with signs of wetness is read by a grey
  low-chroma matrix only, like the unspecified material (S 33; decision
  6); grey mottles in a matrix that is not grey no longer make it wet
  (B7). The example layer of the material has a grey matrix.
- Variegated colours not recorded are undecided (kept by Hugo on
  2026-12-08 after the AfSP measure below), like a colour not recorded,
  no longer a uniform colour (decision 8): an apedal B with no
  variegation recorded is undecided between the apedal and the
  neocutanic B (C7). The example apedal B record
  `variegated_colors = "none"`.
- Lichtenburg, outside the 1991 key, has evidence grade C at most;
  undecided families keep the grade of their form (decision 9; C8).
- FC 8 (base status): with no exchangeable cation recorded, the S-value
  is the base saturation times the CEC, flagged (`bases_from_bs`), as
  the melanic and humic A read it (decision 10; C10).
- A transitional layer (BA) at the top of the B stays the B1 (R5), with
  a note that P defines the B1 as the uppermost part of the master B
  (decision 11; C11). The luvic B1 (FC 10) of a truncated profile is
  undecided with a note (decision 12; C12).
- Not done: B6 and B8 (decisions 5 and 7, recommended option: keep the
  present reading); the colour definitions of the red apedal and
  yellow-brown apedal B as written in 1991 (Hugo’s decision from the
  book exercises), because the 1991 definitions of the B horizons are
  not on disk.
- Effect (0.9.494 -\> 0.9.495): the 74 form examples (and the 4 special
  ones) and the 404 family examples give the same names (Inanda’s code
  apart), each still its own form and family; Lichtenburg’s grade goes
  from A to C. With the top depth of one layer blanked (213 runs) the
  results decided on another form go from 50 to 0, and no form from 45
  to 0 (undecided 34 -\> 115, own form 84 -\> 98). With the mottle
  amount removed from every example (74 forms, 404 families), forms
  silently changed go from 20 to 0 (Bainsvlei to Hutton, Avalon to
  Clovelly, Longlands to Constantia, Westleigh to Clovelly). The 20
  South African ISIS profiles: undecided 14 -\> 17, grade A 5 -\> 1.
  AfSP benchmark (641 labelled South African profiles): decided 210 -\>
  44, forms agreeing 138 -\> 28 (65.7 % -\> 63.6 % of those decided),
  undecided 429 -\> 597 (label among the candidates 340 -\> 502); all of
  the drop comes from C7 (variegation not recorded is undecided; AfSP
  records none): without C7 the other changes give 210 decided, 138
  agreeing, 430 undecided and 1 no form (was 2).

## soilKey 0.9.494

Fixes found while writing the exercises of the book.

- SiBCS, B latossolico: the layers of a B textural are no B latossolico
  (2018, Cap 2, p. 59). Where the data leave the B textural undecided,
  the B latossolico now passes only if it also passes without any B
  layer that could be textural; otherwise it is undecided on what the B
  textural lacks. Until now an undecided B textural excluded no layer,
  and the Latossolos passed.
- SiBCS, B textural, item (i): undecided only where a value of what is
  not recorded (clay, structure type or grade) would meet one of its
  conditions with the cerosidade recorded (“pouca e fraca” meets none,
  whatever the structure), and the missing list names only what each
  sub-horizon lacks.
- WRB 2022: exchangeable aluminium recorded only as KCl-extractable Al
  (`al_kcl_cmol`, the WRB method) is read by the Acrisol/Lixisol/Alisol
  aluminium test and the Dystric/Eutric fractions; it was read from the
  pH.
- WRB 2022 and USDA, sandy loam or finer (argic, ferralic texture):
  decided by 15 % clay or 30 % silt alone, and a missing silt is 100 -
  sand - clay. A profile without silt left the argic groups undecided at
  any clay.
- KA5, Bt: with no clay coatings recorded and only soilKey’s argic
  horizon standing in for them, a layer that meets the T (p. 101) is the
  T, not a Bt: its clay is residual from the carbonate rock.
- WRB 2022 mollic/umbric criterion 6a: “not cemented”, “noncemented”,
  “uncemented”, “weakly cemented” and their Portuguese forms are read as
  not cemented (only “none” and “weakly” were), so recording them no
  longer reopens the Kastanozems and Phaeozems.
- Missing lists: the Cambisols name the data of every alternative left
  undecided, not only the cambic horizon’s; the Acrisols, Lixisols and
  Alisols name only what the CEC-per-clay and aluminium tests lack; the
  USDA Mollisols name the colours of the upper part when the albic
  alternative (item I.1.b) is undecided.
- [`classify_all()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_all.md)
  and
  [`classify_profiles()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_profiles.md)
  take `rules` (local rule sets, by system id or one set for one
  system); other unused arguments raise a warning instead of being
  dropped silently.
- [`report()`](https://hugomachadorodrigues.github.io/soilKey/reference/report.md),
  [`report_html()`](https://hugomachadorodrigues.github.io/soilKey/reference/report_html.md)
  and
  [`report_pdf()`](https://hugomachadorodrigues.github.io/soilKey/reference/report_pdf.md)
  take `include_familia` (passed to the SiBCS key; it was always TRUE).
- [`read_pedon_csv()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_pedon_csv.md)
  takes `dec`, a comma by default when `sep = ";"`, and names the values
  of numeric columns it cannot read instead of turning them into NA
  silently.
- VLM extraction keeps attributes the schema gives as plain strings
  (boundary distinctness and topography were dropped).
- `PedonRecord$validate()` no longer errors on a latitude or longitude
  not recorded (NA), and the message for oc_pct reads “outside
  \[0,60\]”.
- [`harmonize_to_gsm()`](https://hugomachadorodrigues.github.io/soilKey/reference/harmonize_to_gsm.md)
  carries `bs_pct` by default (the default named `base_saturation_pct`,
  which is no soilKey column).
- [`?gapfill_derive_horizon`](https://hugomachadorodrigues.github.io/soilKey/reference/gapfill_derive_horizon.md):
  the evidence grade of derived values is D, not
  3.  
- Effect, measured against 0.9.493: ISIS (974 profiles, WRB 2022) 2
  names change (JM005 and RO007 become Luvisols, their texture now
  decided without sand), no grades; BDsolos (4,744 complete profiles,
  SiBCS) 22 names change (13 Latossolos to an undecided order, 7
  Latossolos to Cambissolos, 2 undecided-order names), no grades.

## soilKey 0.9.493

- WRB 2022 argic horizon and USDA argillic horizon: the clay-increase
  test is three-valued. A layer whose clay is not recorded, or a
  candidate layer with a mineral layer above whose clay is not recorded
  (it could be the coarser layer), leaves the test undecided when no
  layer passes; until now it failed as soon as any other pair of layers
  could be compared, and the Luvisols, Lixisols, Acrisols and Alisols
  were “failed” with nothing missing. Hard rock (an R layer) is no
  longer compared: a clay recorded in an R layer made it an argic
  horizon. Organic layers above (O, H, or 20 % organic carbon or more)
  are not read as the coarser layer.
- WRB 2022 Calcisols and Gypsisols (“no argic horizon above” the calcic
  or gypsic horizon) and the Sodic qualifier (no natric horizon starting
  \<= 100 cm): an undecided argic horizon holds them only when a layer
  that could make it starts above the calcic or gypsic horizon, or
  within 100 cm.
- Effect, measured against 0.9.491: ISIS (974 profiles) ten names
  change, no grade. Two Leptic Luvisols whose argic horizon was the R
  layer become a Regosol and a Cambisol; two Regosols with a calcic
  horizon from the surface become Haplic Calcisols; six lose the Sodic
  qualifier because a layer within 100 cm has no clay recorded (an E, an
  Ah over a Btn, or a C layer), so a natric horizon there is undecided.

## soilKey 0.9.492

- WRB 2022, Stagnosols: a mottled layer whose moist value or chroma is
  not recorded may have a grey matrix, and the matrix then counts in the
  area of reductimorphic and oximorphic features. The area was read as
  the mottles alone, so the package’s Stagnosol example with its moist
  chroma removed failed the Stagnosols with nothing listed as missing
  and keyed to a Stagnic Cambisol. The Stagnosols are now undecided and
  name the moist value and chroma as missing. The same open area leaves
  the 50% of the Planosols and the 25% of the Stagnic qualifier
  undecided when it decides them. A recorded matrix that is not grey
  still weighs the mottles only.
- Effect, measured against 0.9.489: ISIS (974 profiles) no name or grade
  changes.

## soilKey 0.9.491

- WRB 2022: Anthrosols are now also reached by the second item of their
  key (Chapter 4, p. 96): an anthraquic horizon over a hydragric
  horizon, both present, with a combined thickness of 50 cm or more.
  Paddy soils without a hortic, irragric, plaggic, pretic or terric
  horizon keyed to Hydragric Gleysols, Stagnosols or Andosols, since the
  Anthrosols tested only the first item. The new internal test
  `anthraquic_hydragric_anthrosol()` is undecided when either horizon
  is, and its evidence gives the combined thickness.
- WRB 2022, anthraquic horizon: an Ahg designation no longer marks it. A
  gleyed A horizon is common in natural Gleysols and says nothing of a
  puddled layer; the designations read are Apl, Apg and Hh. A made-up
  Gleysol with an Ahg over a Bg keyed to a Hydragric Anthrosol by the
  new route.
- Effect, measured against 0.9.488: ISIS (974 profiles) two names
  change, the two paddy profiles, from a Hydragric Gleysol and a
  Hydragric Andosol to Hydragric Anthrosols (grade C before, A now).

## soilKey 0.9.490

- Frozen layers in a profile from Canada (`site$country` “CA”) that
  declares no notation are read in the Canadian notation: z marks a
  frozen layer, and f is the illuvial iron and aluminium of a podzolic B
  (Bf, Bhf). The package’s Canadian Podzol example (LFH, Ae, Bf, BC, C),
  which declares no notation, keyed to a Haplic Cryosol in WRB 2022 and
  a Typic Haplorthels in USDA; it now keys past them. A declared
  notation still decides, as for Brazil since 0.9.488.
- Effect: ISIS (20 Canadian profiles) no name changes; the NPDB reader
  declares the Canadian notation already.

## soilKey 0.9.489

- WRB 2022, Dystric, Eutric and their sub-qualifiers: an exchangeable
  base not recorded is no longer read as zero. The sum of the bases that
  were recorded is only a lower bound, so it can still show that the
  bases reach the aluminium, but not the opposite; the layer then goes
  on to the Al saturation and the pH, as when no cations are recorded.
  Until 0.9.488 the package’s Ferralsol without its calcium went from
  Oligoeutric to Dystric.
- WRB 2022, Rhodic and Chromic: a colour not recorded leaves a horizon
  undecided. A dry value not recorded no longer passes the dry-value
  clause of Rhodic, and a moist value, hue or chroma not recorded no
  longer fails a horizon. A Rhodic left undecided leaves Chromic
  undecided too (it was read as “not Rhodic”). In the group
  Rhodic/Chromic/Rubic/Claric the first that passes is still named, as
  for every group but the texture one.
- Depths below the end of the description still do not count for the
  Rhodic and Chromic layer (they were never described).
- Effect, measured against 0.9.488 on ISIS (974 profiles): 33 WRB names
  change, no RSG and no grade. Rhodic 66 to 39, Chromic 44 to 38, nearly
  all for a dry value not recorded; one Arenosol goes from Chromic to
  Rubic. No base-status qualifier changes (ISIS records all the bases or
  none).

## soilKey 0.9.488

- WRB 2022: the frozen suffix of a designation is read with its case, a
  lower-case f after the master letters (Of, Cf, Bwf). The cryic test
  read the designation without regard to case, so the OF of the
  Referentiel pedologique 2008, the fragmented layer of the forest
  humus, counted as a frozen layer: the package’s podzosol example (OF,
  OH, Ae, E, BPh, BPs, C) keyed to a Haplic Cryosol. It now keys past
  the Cryosols. “Permafrost” written in a designation still counts in
  any case. The other keys read the pattern with its case already.
- In a profile from Brazil (`site$country` “BR”), f marks plinthic
  material, as in Bf, Btf and Cf, and only “permafrost” written in a
  designation marks a frozen layer.
- Effect, measured against 0.9.480: ISIS (974 profiles) no name changes.
  BDsolos (7,714 records): WRB 2022 names change in 132, all of them
  Cryosols before (now Acrisols 33, Alisols 33, Regosols 19, Ferralsols
  11, Lixisols 9, Umbrisols 9, others 18); USDA in 121, all Gelisols
  before (Orthels and Turbels; these were all 58 of the BDsolos profiles
  with evidence grade A in USDA, now C); FAO 1988 in 31 and FAO 1974 in
  40 (Gelic units and undecided lists); SiBCS none.

## soilKey 0.9.487

- Hierarchical keys (the national systems keyed by
  `classify_hierarchical()`: CST 2001, ASC, NZSC, KA5, the South
  African, Korean, Hungarian and Japanese systems, CPCS 1967): a name
  reached past a class left undecided holds only if that class fails, so
  it is inferred by elimination. The evidence grade is now C at most, as
  [`classify_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md)
  has done since 0.9.415, and a warning names the undecided classes. The
  grade used to come from the data alone, so nearly every profile with a
  full analysis got an A whatever the key had left open. The FAO and
  CSSC keys already lowered it.
- Effect on ISIS (974 profiles), grade A before and after: CST 939 to
  76, ASC 939 to 180, NZSC 939 to 25, KA5 939 to 565, South Africa 935
  to 229, KIDPR 939 to 463, HSCS 939 to 26, SCSJ 939 to 178, CPCS 939 to
  550, CSCJ 939 to 167; every other one becomes C. No name changes. RP
  2008, FAO 1974, FAO 1988 and CSSC are unchanged (RP 2008 has its own
  key).

## soilKey 0.9.486

A horizon whose minimum thickness can be reached only with layers left
undecided for want of a measurement is now undecided, not absent. This
changes WRB 2022 and FAO 1974 names of profiles with missing data and
belongs to the 0.10.0 release.

- The thickness test took only the layers that passed the point
  criteria, so a layer whose CEC, CaCO3 or other value was not measured
  counted as failing. A new internal helper,
  `.test_minimum_thickness_3v()`, tests the thickness on the decided
  layers and then on the decided plus the undecided ones: TRUE if the
  first passes, undecided if only the second does, FALSE otherwise. The
  subtests record the layers they leave undecided (`undecided`), and
  `aggregate_subtests()` returns undecided when no layer passes every
  subtest but some layer could.
- WRB 2022: the ferralic horizon first (no subsoil CEC used to give a
  Cambisol where Ferralsols is undecided), then the gypsic, salic,
  petrocalcic, petrogypsic, thionic, fragic, hortic, plaggic, pretic,
  cohesic, folic and tsitelic horizons. The Sombric and Protovertic
  qualifiers pass an undecided horizon on instead of dropping it. A
  cemented layer counts only where its cementation is recorded: a field
  observation not recorded is absent, as before.
- FAO 1974: the oxic B through its WRB stand-in, as above.
- A hard-rock layer (designation R or Cr) is never counted among the
  undecided layers: a value not measured in the rock does not make a
  horizon above it undecided.
- USDA: the umbric epipedon (it could never be undecided) and the calcic
  horizon read by the USDA and SiBCS keys.
- SiBCS: the B latossolico is undecided whenever B layers that lack the
  CEC or the clay, and that no recorded value excludes, could make its
  50 cm. Up to 0.9.485 this was checked only when a whole subtest was
  undecided.
- Effect, measured against 0.9.480 (same code as main before this
  change): ISIS (974 profiles) ferralic absent to undecided in 52; WRB
  names change in 3 (Sideralic dropped, now undecided), FAO 1974 in 18
  (2 decided names change, 2 become undecided, 14 undecided lists
  change), FAO 1988, USDA, CST 2001 and RP 2008 none; grade A in WRB 21
  to 19, FAO 1974 301 to 292. BDsolos (7,714 records) ferralic absent to
  undecided in 107; WRB names change in 15 (Sideralic), FAO 1974 in 170
  (29 decided names change, 24 become undecided, 102 undecided lists
  change, 15 undecided become Humic or Gelic Cambisols: the USDA umbric
  epipedon, now undecided where the BS is missing, gives way to the WRB
  stand-in, which reads a low base saturation from the Al saturation),
  SiBCS in 21 (1 becomes undecided, 20 undecided lists add Latossolos),
  FAO 1988 and USDA none.

## soilKey 0.9.485

- `cran-comments.md` reports the two win-builder R-devel checks
  (0.9.480: 781 s, OK; 0.9.483: 852 s, one NOTE on the spelling of FAO
  and Unesco in the Description), explains the check time by the amount
  of R code and compares it with the CRAN checks of 0.9.403. No code
  change.

## soilKey 0.9.484

- `inst/cran-submission/HOW_TO_SUBMIT.md` is rewritten for an update of
  a package already on CRAN: the release commit, the build from a clean
  clone with `NOT_CRAN=true`, the `--as-cran` check, win-builder, the
  form and what follows acceptance. It was written for the first
  submission, 0.9.11.
- `inst/cran-submission/PUBLISH_LAZY_FETCH_RELEASE.md` is removed. It
  told how to publish the AfSP, KSSL and WoSIS benchmark samples as
  attachments of a GitHub release; soilKey has distributed no
  third-party observations since 0.9.199,
  [`download_extdata_cache()`](https://hugomachadorodrigues.github.io/soilKey/reference/download_extdata_cache.md)
  refuses unless the user names a mirror of their own, and the release
  it named does not exist.
- No code change. The folder is in `.Rbuildignore` and does not ship.

## soilKey 0.9.483

- NEWS.md now starts at 0.9.403, the version on CRAN. The entries of
  0.9.259 to 0.9.402 move to NEWS-archive.md, which holds the whole
  history before 0.9.403 and stays out of the package tarball.
- The example of
  [`classify_with_uncertainty()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_with_uncertainty.md)
  sets `sensitivity = FALSE`: the ranking of the attributes took 7 of
  its 7.5 seconds, and the example shows the posterior. A comment says
  what the default adds.
- The status note at the foot of the README, last written for 0.9.186,
  gives the CRAN version (0.9.403), the seventeen systems, the last
  local check and the GitHub checks, and points to NEWS-archive.md.
- No code change.

## soilKey 0.9.482

- DESCRIPTION: the Title and Description name the seventeen
  classification systems the package implements; they named only WRB
  2022, SiBCS and USDA Soil Taxonomy. The package help page,
  [`?soilKey`](https://hugomachadorodrigues.github.io/soilKey/reference/soilKey-package.md),
  does the same, and its section on the scope of version 0.1 gives way
  to one that points to
  [`soilkey_systems()`](https://hugomachadorodrigues.github.io/soilKey/reference/soilkey_systems.md)
  and
  [`classify_all()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_all.md).
  No code change.

## soilKey 0.9.481

Preparing the next CRAN release (no code change). The README gives the
CRAN version, 0.9.403, and how to install it, and its opening sentence
names the seventeen systems; `cran-comments.md` is rewritten for 0.10.0;
`inst/cran-submission/HOW_TO_SUBMIT.md` builds the tarball with
`NOT_CRAN=true`, so that the vignettes in it carry their output.

## soilKey 0.9.480

- `R CMD check --as-cran` gave a NOTE on the mineralogy classes of the
  USDA family: the key has a section named `E`, which R matched
  partially to the `EXPR` argument of
  [`switch()`](https://rdrr.io/r/base/switch.html). The section is now
  passed as `switch(EXPR = section, ...)`. Nothing changes in the
  classes.

## soilKey 0.9.479

### SoilGrids no-data pixels

- [`lookup_soilgrids()`](https://hugomachadorodrigues.github.io/soilKey/reference/lookup_soilgrids.md)
  returned -3276.8 where a pixel held the SoilGrids no-data code,
  -32768, times the scale factor of 0.1. It happened when a read over
  the network failed part way: for the Maps chapter of the book a whole
  layer of clay contents for the ISIS profiles came back at -3276.8 %.
  Every SoilGrids property is non-negative, so negative pixels now come
  back as `NA`, also with `raw = TRUE`, before the scale factor is
  applied.
  [`apply_soilgrids_depth_prior()`](https://hugomachadorodrigues.github.io/soilKey/reference/apply_soilgrids_depth_prior.md),
  which reads through
  [`lookup_soilgrids()`](https://hugomachadorodrigues.github.io/soilKey/reference/lookup_soilgrids.md),
  no longer fills a horizon with such a value.

## soilKey 0.9.478

### SoilGrids classes and organic carbon

The Maps chapter of the book found that soilKey read the SoilGrids 2.0
maps wrongly in two places.

- [`spatial_prior_soilgrids()`](https://hugomachadorodrigues.github.io/soilKey/reference/spatial_prior_soilgrids.md)
  and
  [`soil_classes_at_location()`](https://hugomachadorodrigues.github.io/soilKey/reference/soil_classes_at_location.md)
  gave the wrong Reference Soil Group. The SoilGrids “MostProbable” WRB
  layer stores codes 0 to 29 with a category table of WRB 2006 names (0
  Acrisols, 1 Albeluvisols, …, 29 Vertisols). On that raster
  [`terra::extract()`](https://rspatial.github.io/terra/reference/extract.html)
  returned the labels as a factor, and its
  [`as.numeric()`](https://rdrr.io/r/base/numeric.html) is the position
  of the label, one more than the code, so every class moved to the next
  group: profile BF001 of the ISRIC collection, a Plinthosol on the map,
  came out as a Podzol. The numeric table
  [`soilgrids_wrb_lut()`](https://hugomachadorodrigues.github.io/soilKey/reference/soilgrids_wrb_lut.md)
  was wrong as well: it numbered the 32 groups of WRB 2022 from 1, so
  code 0 was dropped, code 1 read as Acrisols and codes 25 to 29 one
  group off. soilKey now reads the stored codes (`raw = TRUE`) and the
  names in the raster’s own category table; Albeluvisols are read as
  Retisols, the name WRB 2014 gave them. A raster without a category
  table goes through
  [`soilgrids_wrb_lut()`](https://hugomachadorodrigues.github.io/soilKey/reference/soilgrids_wrb_lut.md),
  which now follows the ISRIC legend, 0 to 29. The demonstration raster
  of the app is rebuilt on that legend.
- [`apply_soilgrids_depth_prior()`](https://hugomachadorodrigues.github.io/soilKey/reference/apply_soilgrids_depth_prior.md)
  wrote the organic carbon of SoilGrids, which the ISRIC REST API gives
  in g/kg, into `oc_pct`, a percentage: ten times too high. It now reads
  the six depth slices from the SoilGrids Cloud-Optimized GeoTIFFs
  through
  [`lookup_soilgrids()`](https://hugomachadorodrigues.github.io/soilKey/reference/lookup_soilgrids.md),
  the same source as the other SoilGrids functions, and divides the
  organic carbon by 10.

## soilKey 0.9.477

### Evidence grade of a replaced value

- The grade of a `(horizon, attribute)` cell, and of the name, counts
  the last provenance row of the cell: the one whose value the cell
  holds. `PedonRecord$add_measurement()` records a row only when it
  writes the value, so the last row is the current one whether a
  stronger source replaced a weaker one or `overwrite = TRUE` put a
  weaker source over a stronger one. 0.9.476 took the most authoritative
  row instead, so a measured profile whose values
  `predict_from_spectra(overwrite = TRUE)` had replaced kept grade A
  instead of B. Found by the chapter on spectra of *Keying Soils with R*
  (1 of 305 ISIS profiles).

## soilKey 0.9.476

### Vision-language extraction: model, output cap, photographs, grades

Findings of the chapter “Photographs and documents” of the book *Keying
Soils with R*, which ran two extractions against soilKey 0.9.474 (a
field description with laboratory tables, and an NRCS profile
photograph).

- `vlm_provider("anthropic")` defaults to `claude-opus-5-5`, checked
  against the Anthropic models endpoint. The default up to 0.9.475,
  `claude-sonnet-4-7`, never existed: the API answered 404 and every
  call that did not name a model failed. The OpenAI and Google defaults
  could not be checked without keys and are unchanged; the documentation
  now points to `ellmer::models_*()` for listing what an account can
  reach.
- The Anthropic provider caps a response at `max_tokens = 32000` unless
  `params` sets another cap. `ellmer` supplies 4096 when none is given,
  which cut the JSON of a five-horizon description with its laboratory
  tables (about 13,000 characters; on current Claude models the thinking
  shares the cap). A response cut at the cap now stops the extraction at
  once, with an error of class `soilKey_vlm_truncated` that says how to
  raise the cap; up to 0.9.475 the extractor retried the same prompt
  under the same cap and spent all its attempts on the same cut. The cut
  is read from the provider’s finish reason, or from the text (a JSON
  object that ends before its last brace, a reasoning block that never
  closes) for recorded and mock providers.
- The horizon extraction schema and prompt carry
  `water_dispersible_clay_pct`, the clay content dispersed in water (%
  of the fine earth), which the Ferralsol argic exception of WRB 2022
  reads. The prompt tells it apart from the degree of flocculation and
  the dispersed / total clay ratio, which it must not convert.
- Photographs: each described horizon takes the colour of the band that
  covers the largest part of its thickness, provided the band covers at
  least half of it. A description records the dominant (matrix) colour
  of a horizon, the colour of the larger part of it (FAO 2006,
  Guidelines for soil description; Schoeneberger et al. 2012, Field book
  for describing and sampling soils); the half-thickness rule carries
  that over to depth. The model’s confidence is multiplied by the share
  of the horizon the band covers, and the note records the band and the
  share. Up to 0.9.475 the match ran band by band and each band coloured
  one horizon: in the book’s Clarion photograph, two bands over seven
  horizons coloured the Ap and the Bw1 only; now they colour six of the
  seven (the C2 lies below the bands). A thin band inside a thick
  horizon no longer colours it.
- Evidence grades follow the authority order of `PedonRecord`. Grade C
  is now a value read by a vision-language model from the profile’s own
  description, laboratory sheet or photograph, and D a value estimated
  from somewhere else (neighbouring horizons, other soils, a map, a
  class default: `inferred_prior`). Up to 0.9.475 the two were the other
  way round, so a reading of the profile’s own record replaced an
  estimate (it has the higher authority) and the grade went down from C
  to D. The order is by how directly a value observes the horizon it is
  recorded for: measured on it, predicted from its spectrum, read from
  its record, estimated from elsewhere, assumed.
- A model reading below confidence 0.5 is graded D with the estimates.
  The extraction prompts tie 0.5 to the conditions of a reliable reading
  (for a photograph, a Munsell card in frame), so below it the model
  itself reports an estimate. Transcriptions from documents grade C (the
  124 values of the book’s field description came back between 0.80 and
  0.97); colours read from a photograph without a card (at most about
  0.4) keep the D they had. The Monte-Carlo perturbation of
  [`classify_with_uncertainty()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_with_uncertainty.md)
  follows the cell grades, so it now perturbs a transcribed value less
  than a prior (the C and D scales) and a low-confidence photo colour as
  before.
- The evidence grade counts only the provenance row that holds each
  cell’s value. A gap filled from a prior and later measured is graded
  by the measurement; up to 0.9.475 the replaced row still lowered the
  whole profile.
- A name reached past an undecided test keeps grade C at most. With the
  prior now at D, a gap filled from a prior grades lower than a test
  left undecided: the fill puts a value from elsewhere into the test,
  the undecided test leaves it open and says so in `$ambiguities`.

### Attribute reference

- `reference_cssc_subgroup_source` and `reference_cssc_subgroup_either`,
  written by
  [`load_npdb_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_npdb_pedons.md)
  since 0.9.473, are now in
  [`site_attribute_spec()`](https://hugomachadorodrigues.github.io/soilKey/reference/site_attribute_spec.md)
  and `inst/ATTRIBUTES.md`. The test that every site property the code
  reads is documented runs only from the sources, so `R CMD check` had
  not caught the gap.

## soilKey 0.9.475

### Spectra: the OSSL download works again, and predictions stay in range

- [`download_ossl_subset()`](https://hugomachadorodrigues.github.io/soilKey/reference/download_ossl_subset.md)
  fetched prebuilt regional files (`ossl_subsets/ossl_<region>.rds`)
  that the Open Soil Spectral Library never published, so every call
  ended in a 404. It now builds the subset from the three public files
  of OSSL v1.2 (site, laboratory and Vis-NIR spectra, about 200 MB,
  downloaded once and kept in the cache). The laboratory columns are
  mapped to the package’s names, the base saturation is the sum of the
  exchangeable bases over the CEC (at most 100 %), rows without a
  spectrum are dropped, and the region is the continent of the site
  coordinates. By default only the datasets under a Creative Commons
  licence are kept (`open_licence_only = TRUE`); the LUCAS spectra,
  under the JRC licence agreement, come in with
  `open_licence_only = FALSE`. `Yr` now also carries `dataset`, `top_cm`
  and `bottom_cm`. New arguments `base_url` (or
  `options(soilKey.ossl_base_url = ...)`) and `open_licence_only`; a
  mirror of prebuilt subsets still works through `endpoint`. The
  resampling to `wavelengths` is done for the whole matrix at once.
- Spectral predictions
  ([`predict_from_spectra()`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_from_spectra.md)
  with the memory-based, local PLSR and pretrained methods) are clipped
  to physical limits: 0 to 100 % for clay, sand, silt, organic carbon,
  base saturation, dithionite iron and carbonates, 0 to 14 for pH, and
  at least 0 for the CEC. A PLS model trained on OSSL spectra predicted
  -4.1 % clay for a sandy horizon; the value and its 95 % interval are
  now cut at the limit.

## soilKey 0.9.474

### The Canadian key: order diagnostics, notation and the great groups

Last of the corrections of the audit of
[`classify_cssc3()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cssc3.md)
against the Canadian System of Soil Classification (3rd ed., 1998).
Every reading taken is in `inst/rules/cssc3/readings.yaml` (65 topics;
24 extended, 4 new: lamellae, the Solonetzic B, organic C against the
designation, families and series).

- Order diagnostics. A buried horizon is not diagnostic of the present
  soil, and lamellae count towards a Bt only together. The podzolic B
  reads its chemistry before its colour, with the colour waiver of the
  Ap and the limit of the sands, and the colour alternative of Ch 10.
  The Solonetzic B is tested horizon by horizon. A gley colour test that
  fails where the designation has a g is undecided, not failed.
- Notation. Roman numerals in the FAO notation, A/C as AC, the “&”
  horizons, cca, Ofh, bare letters, a Bw of another notation and Bn are
  read. The weak forms of x and gf, duric only without k or ca, a strong
  g for prominent mottles. The letter decides f and h before the
  chemistry.
- Brunisolic soils. The thick dark A counts the Ah and the Ap together,
  with no colour test; k, ca and CaCO3 make the B pH high; the mull of
  the Melanic Brunisol; a Bg is a Bm for the brunisolic B.
- Organic soils. The tiers follow the order of the key (Fibrisol,
  Mesisol, Humisol by the middle tier, 40 cm included); peat is read as
  one column; terric contacts in the middle or bottom tier; peat above a
  frost table; a base over unknown layers is undecided. Cryosolic soils:
  Bmy is not the Bm of the Brunisolic Cryosols. Gleysolic soils: the
  Humic Gleysol and LH/LHF.
- Chernozemic, Solonetzic and Regosolic soils. The chernozemic A tests
  the darker colour, Ca over Mg and the parent C in other notations,
  with grade C where the colour is partial; brown and dark gray by their
  own limits. The Ae of the Solod is adjacent to the B and the AB is
  below it; calcareous, cumulic, alkaline and ABe subgroups as written.
- NPDB. Carbonates are `CALCITE` plus 1.087 `DOLOMITE`; `EXCH_PCHRG` is
  the ECEC; the scenario reads E rows and gives no zonal subclass to
  poorly drained pedons.

### Other keys

- [`classify_wrb2022()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_wrb2022.md):
  a name reached past an undecided reference soil group has grade C at
  most, as in the other keys, with a warning. Horizons are read in depth
  order.
- [`harmonize_to_gsm()`](https://hugomachadorodrigues.github.io/soilKey/reference/harmonize_to_gsm.md)
  marks the harmonised values as inferred.
- `PedonRecord$from_aqp()` drops the profile id without data.table’s
  `:=`.
- The USDA to WRB lookup says that no book publishes it; Albolls go to
  Planosol (Albeluvisols are not in WRB 2022).

Agreement on the 9,017 pedons: order 6,770 of 8,533, great group 5,227
of 8,509, subgroup 4,175 of 8,410 (outside the Chernozemic labels 6,770
of 7,294, 5,227 of 7,272 and 4,175 of 7,174). Against 0.9.473 that is
178 orders, 372 great groups and 457 subgroups gained, and 19, 18 and 34
lost; the losses follow the readings taken (terric layers, cumulic
subgroups, the organic tiers, the Solod, the Humic Gleysol). Seventeen
peat profiles under 40 cm with nothing recorded below stop at the
Cryosolic order, between the Organic and the Static Cryosol.

## soilKey 0.9.473

### The National Pedon Database of Canada: reader and labels

Second of the corrections of the audit of the Canadian key. No key
changes.

- [`load_npdb_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_npdb_pedons.md)
  reads the subgroup word of `TX_PHASE_1` where `CSSC_SBGRP` is empty,
  as in the provincial historical files: 4,743 subgroup labels become
  8,410. `site$reference_cssc_subgroup_source` says which column the
  word came from. Two typing errors are read. A great group of another
  order leaves no label (4 pedons).
- An “orthic”, “brunisolic” or “histic” Turbic or Static Cryosol of an
  earlier edition is Eutric or Dystric in 1998: both names are kept in
  `site$reference_cssc_subgroup_either` (59 pedons) and
  [`benchmark_npdb()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_npdb.md)
  accepts either.
- Depths: an organic layer recorded upward is read so only at the top of
  the profile; reversed depths below it are typing errors; a missing top
  is not taken from a layer above that is deeper; layers of no thickness
  end where the next begins; a mineral layer above the datum keeps its
  depths; “LH” in the suffix column is litter. 50 pedons, 5 names.
- Columns that hold something else are not read for the dataset as a
  whole: base saturation that disagrees with the bases and the CEC
  (datasets 2 and 4, 982 horizons) and N that does not follow the
  organic C (datasets 15 and 28, 75 values). Cations in percent of the
  CEC (dataset 21) become cmol/kg. These checks read the whole database,
  so a sample (`max_n`) has the same values. The hue “010yr” is 10YR.
- [`npdb_soil_climate()`](https://hugomachadorodrigues.github.io/soilKey/reference/npdb_soil_climate.md):
  a month with no temperature leaves the Hargreaves index undecided, as
  it did Thornthwaite’s.
- The help says what is not read (`FIBRE`, `CALCITE`, `DOLOMITE`,
  `EFFERVESC`, `MOTTLE_FRQ`, sand fractions), that a single colour is
  read as moist, how the moisture index differs from the book’s, and
  that families and series are not implemented.

Agreement on the 9,017 pedons: order 6,611 of 8,533, great group 4,873
of 8,509, subgroup 3,752 of 8,410 (outside the Chernozemic labels 6,611
of 7,294, 4,873 of 7,272 and 3,752 of 7,174); 17 of the 59 Cryosols
agree with one of their two names.

## soilKey 0.9.472

### The Canadian key: undecided tests, grade and candidates

First of the corrections of the audit of
[`classify_cssc3()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cssc3.md)
against the Canadian System of Soil Classification (3rd ed., 1998). No
order changes.

- A name reached past an undecided test, at any level, has evidence
  grade C at most, as in the USDA, FAO and SiBCS keys. Every undecided
  test is in `$ambiguities` with its level; up to now only the order
  level was read and the grade came from the provenance of the data
  alone. Where no class of a level passes, a warning names the undecided
  ones.
- The great groups the book words by their own properties are tested by
  them, instead of being what is left (pp. 35-36): the Dystric Brunisol
  and the Eutric Brunisol (no Ah, or an Ah or Ap thinner than 10 cm,
  with the pH), the Static Cryosol and the Humic Vertisol. With the data
  missing the name stops at the order and lists its candidates. The
  Humo-Ferric Podzol, Gleysol, Solonetz, Gray Luvisol and Regosol,
  “other soils” in the book, keep their names, at grade C past an
  undecided test.
- The Regosolic Turbic and Static Cryosols fail when a B horizon is
  recorded.
- `$missing_data` lists what the undecided tests lack (and
  `permafrost_temp_C` where permafrost is unknown), not the attributes
  of tests that failed. A record of designations only is no longer said
  to be reached by elimination, and a Regosolic name on a record with no
  mineral horizon carries a warning.

On the 9,017 pedons of the National Pedon Database of Canada: the order
is unchanged (6,611 of 8,537 labels agree); 1,493 great groups stop at
the order (1,314 Dystric and 166 Eutric Brunisols, 8 Static Cryosols, 5
Humic Vertisols), of which 349 agreed with the label and 1,055 did not
(89 have no great group label), so the great group goes from 5,220 to
4,871 of 8,509 and the subgroup from 2,286 to 2,060 of 4,743. Grade A
goes from 8,864 to 6,148 pedons, and 2,716 are C.

## soilKey 0.9.471

The test-coverage workflow authenticates its Codecov upload by OIDC
instead of a `CODECOV_TOKEN` secret, which was never set, so Codecov
rejected the reports. Workflow only; no package code changes.

## soilKey 0.9.470

### Two figures of a classification

[`plot_key_path()`](https://hugomachadorodrigues.github.io/soilKey/reference/plot_key_path.md)
draws the path a key took through a profile: every class it tested,
coloured by what it decided, with the missing attributes beside the
classes it could not rule out.
[`plot_profile()`](https://hugomachadorodrigues.github.io/soilKey/reference/plot_profile.md)
draws a profile to depth in its moist Munsell colours. They come from
the book “Keying Soils with R”, so the code on its pages runs with the
package alone. They need the suggested packages ggplot2 and aqp. No
classification changes.

## soilKey 0.9.469

The GitHub workflows use actions that run on Node.js 24 (checkout v7,
upload-artifact v7, codecov-action v7, setup-buildx-action v4,
login-action v4, build-push-action v7, github-pages-deploy-action
v4.9.0); the previous ones target Node.js 20, which is deprecated.
Workflows only; no package code changes.

## soilKey 0.9.468

The five KA5 tests that check that the sources are ASCII are skipped
where the source files are not there, as under covr, which runs the
tests beside an installed `R/` directory. They made the test-coverage
job fail. Tests only; no package code changes.

## soilKey 0.9.467

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`) is
updated for the glossic horizon of 0.9.465: in every scenario the pedons
whose great group the test can reach (40,941 runs, 3,239 pedons) are
rerun with the fix. No package code changes.

- No order changes. The great groups go from 23.0 to 23.5 % in H, from
  21.9 to 22.4 % in Z8 and from 21.1 to 22.7 % in Z12 (1,402 pedons
  change, 442 to the right great group and 18 away from it).
- Estimating the dry chroma (Z9) no longer costs the great groups: 22.4
  % in Z8 and Z9, where Z9 was at 20.8 %.

## soilKey 0.9.466

### A neutral Munsell hue has chroma 0

A neutral hue (N) has no chroma: its chroma is 0 by definition. Surveys
often leave it out (“N 2/”) or write the value with the hue (“N2/”,
“N3,5”); in the national BDsolos export, 152 of the 209 moist neutral
hues have no chroma.
[`ensure_horizon_schema()`](https://hugomachadorodrigues.github.io/soilKey/reference/ensure_horizon_schema.md),
which every `PedonRecord` passes through, now fills the chroma of a
neutral hue with 0 where its chroma column is empty, and the value from
the hue where the value column is empty and the hue carries one from 0
to 10. A chroma or value already recorded is kept, and words that begin
with N (“NA”, “ND”, “N/D”) are not hues. This holds for the moist, dry
and rubbed colours and the colours of the coatings. Until v0.9.465 such
a chroma stayed missing, so a test of chroma 0 or of a low chroma left
the horizon undecided or failed it.

Found while reviewing the reading of the Neossolos Quartzarenicos
Hidromorficos (SiBCS 2018, pp. 222-223), which stays as decided in
0.9.458: the drainage class of the site, with a horizonte H histico or
the colours of item (d) within 50 cm. A profile imperfectly drained with
an A of N 2/ now meets item (d) 1, chroma zero.

On the complete BDsolos profiles (0.9.465 to 0.9.466; the SiBCS key is
the same in 0.9.464 and 0.9.465):

|                                      | 0.9.465 | 0.9.466 |
|--------------------------------------|---------|---------|
| Order agreement                      | 2,956   | 2,956   |
| Subordem agreement                   | 1,300   | 1,301   |
| Great group agreement (1,513 labels) | 582     | 584     |
| Subgroup agreement (781 labels)      | 239     | 241     |
| Grade A                              | 697     | 698     |

Six profiles change name, none away from its label: a Neossolo
Quartzarenico Hidromorfico, a Cambissolo Humico, two Gleissolos
Melanicos, a Latossolo espesso-humico and a Neossolo Regolitico Humico.

## soilKey 0.9.465

`glossic_subgroup_usda()` (Glossudalfs, Glossaqualfs, Glossocryalfs,
Fraglossudalfs, Ferrudalfs, the glossic route of Palecryalfs, Paleudalfs
and the Pale- Ultisols, Glossic fragipan Ultisols) now reads the glossic
horizon of the KST (13th ed., Ch. 3): albic materials, 15 to 85 % of the
layer, that tongue into an argillic, kandic or natric horizon, recorded
as E/B or B/E layers (or a share of albic materials) 5 cm or more thick
at the top of or within that horizon. Until v0.9.464 it passed on the
WRB albic horizon (claric colours) in any layer above the argillic
horizon, so a pale E over a Bt with no tongues made a Glossudalf once
its dry colour was known.

- Albic materials are read with the colours of `.usda_albic_status()`
  (which now also returns the colour reading alone): the colour of an
  E/B layer or of the E above it, that of the E above for a B/E layer.
- Three-valued: `NA` when no designation is recorded or the colour of
  the eluvial part is undecided; a profile whose designations show no
  glossic layer has none.
- KSSL key-ceiling benchmark, 2,081 pedons (every one keyed or
  referenced as a glossic great group, plus 400 Alfisols and Ultisols at
  random), against 0.9.464: in Z12, 1,368 pedons change great group, 441
  to the right one and 17 away from it (great groups right 167 -\> 591);
  in H, 424 change, 148 to the right one and 13 away (484 -\> 619). No
  order changes, and none of the 400 random pedons changes. Pedons keyed
  as a glossic great group fall from 1,526 to 171 (Z12) and from 504 to
  149 (H).

## soilKey 0.9.464

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains scenario Z12, the last of the SOLUS ladder: Z11 plus the NASIS
field estimate of clay where the lab clay is missing. No package code
changes.

- 59.9 % of the orders right on the 26,726 pedons (Z11: 59.8 %; H: 60.0
  %); 61 pedons change order, 26 to the right one and 3 away from it.
- From SOLUS alone (S, 9.9 %) to Z12 the ladder gains 50 points; the gap
  to H is 0.1 points on all pedons, 1.1 since 1999 and 2.3 since 2014.

## soilKey 0.9.463

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains scenario Z11: Z10 plus the NASIS field texture class, which the
key reads where clay and sand are not measured. No package code changes.

- 59.8 % of the orders right on the 26,726 pedons (Z10: 59.4 %), 0.2
  points below H; 349 pedons change order, 137 to the right one and 19
  away.
- Most changes are Entisols that become Inceptisols: the texture class
  settles the texture test of the cambic horizon.

## soilKey 0.9.462

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains scenario Z10: Z9 plus the dry Munsell hue taken as the moist one
where it is not recorded. No package code changes.

- No test of the USDA key reads the dry hue: Z10 gives the same result
  as Z9 for every pedon (59.4 % of the orders, 20.8 % of the great
  groups).

## soilKey 0.9.461

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains scenario Z9: Z8 plus the dry Munsell chroma estimated from the
moist one where it is not recorded. No package code changes.

- The orders do not change (59.4 %; 4 pedons move). The great groups
  lose (21.9 to 20.8 %): 820 Hapludalfs become Glossudalfs.
- The cause is the glossic test of soilKey (`glossic_subgroup_usda()`),
  a proxy that takes the WRB albic horizon at or above the top of the
  argillic one. Soil Taxonomy’s glossic horizon needs albic materials
  that tongue into the argillic. The missing dry chroma used to hide
  this.

## soilKey 0.9.460

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains scenario Z8: Z7 plus the dry Munsell value estimated from the
moist one where it is not recorded (moist + 2 below a moist value of 4,
moist + 1 above). No package code changes.

- 59.4 % of the orders right on the 26,726 pedons (Z7: 57.0 %), the
  largest step of the SOLUS ladder; 1,017 pedons change order, 781 to
  the right one and 147 away from it.
- The mollic and albic tests read the dry value: the Mollisol recall
  goes from 39 to 48 % and the Spodosol recall from 27 to 35 %.

## soilKey 0.9.459

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains scenario Z7: Z6 plus the base saturation by sum of cations as a
lower bound of the NH4OAc one, where that is missing and the sum gives
50 % or more. No package code changes.

- 57.0 % of the orders right on the 26,726 pedons (Z6: 56.8 %); 62
  pedons change order, all of them to Mollisols, 56 to the right one.
- Base saturation still blocks 1,868 Mollisols: the upper layers that
  lack the NH4OAc saturation mostly lack the sum of cations too.

## soilKey 0.9.458

The seventh to tenth changes of the SiBCS 5th edition (2018) audit, in
one release: the definitions of the orders and the subordens, the great
groups and subgroups of the 13 orders, and the families (audit C10 to
C20, E5, D5 to D23, E3 to E28 and F1 to F23; readings R1 a, R2 a, R22 a
to R28 a, R30 a to R34 a and R36 a, decided by Hugo Rodrigues on 27
November 2026). Each part was measured against the one before it, the
first against 0.9.452.

### Orders and subordens (audit C10 to C20, E5)

C3, C4, C15 and C16 came with 0.9.444, C6 and C7 with 0.9.447, and the
clay activity of the Nitossolos (C17) with item (d) of the B nítico in
0.9.452.

- **Neossolos subordens** (C10, R1 a; pp. 219-220). The key follows the
  text: Litólicos, Flúvicos, Regolíticos, Quartzarênicos. The
  Regolíticos are no longer the catch-all. They need (a) 4 % or more of
  weatherable primary minerals in the total sand, or (b) 5 % or more of
  rock fragments or saprolite in the C or Cr within 150 cm. Item (b) is
  read from the coarse fragments of the C and Cr layers. Item (a) is
  undecided, because the data model has no weatherable minerals of the
  total sand. A Neossolo meeting neither item, and not sandy enough for
  the Quartzarênicos, gets no subordem: the name stops at the order, and
  the Regolíticos are listed in `$ambiguities`.
- **Neossolos Litólicos** (C11, C12, R2 a; p. 219). The lithic contact
  is read within 50 cm. Before, any contact counted, because every
  profile has a layer beginning within 50 cm. A description that stops
  at 50 cm or less with no B horizon is still taken to rest on the rock.
  That inference is now documented: the result carries
  `evidence$inferred`,
  [`classify_sibcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs.md)
  lowers the grade to C at most, and a warning names the inference.
- **Neossolos Quartzarênicos** (C13; p. 220). The texture is areia or
  areia franca, finer than francoarenosa nowhere, in every layer above
  150 cm and above the rock. A layer whose texture is not measured
  leaves the test undecided. Before, 70 % sand with clay under 20 %
  admitted the francoarenosa.
- **Espodossolos subordens** (C14; p. 165). The Humilúvicos read Bh and
  Bhm, numbered or not (Bh1, B2h, B21h), whether alone or over other B
  horizons. The Ferrilúvicos read Bs and Bsm the same way, and the
  Ferri-humilúvicos are the residual of the text. Before, the patterns
  missed Bh1, Bhm, Bsm, B2h and B21h, and the Humilúvicos asked for no
  Bs anywhere.
- **Espodossolos at 400 cm** (E5; Cap 3, p. 90). With only A, E and
  histic layers above the B espódico, an E among them, the B espódico
  may begin down to 400 cm. Before, the limit was always 200 cm, so the
  Hiperespessos classes could not be reached.
- **Nitossolos** (G1). A clay not measured in a surface layer leaves the
  350 g/kg requirement undecided. Before, it failed the requirement.
- **Latossolos** (C18; p. 110 b). Only a B textural above the B
  latossólico takes the profile out, since the first diagnostic horizon
  prevails.
- **Gleissolos** (C19; p. 113). A subsurface diagnostic horizon above
  the glei, none of its layers glei, takes the profile out. The horizons
  tested are the B textural, latossólico, nítico, incipiente, espódico
  and plânico, and the horizonte vértico. This was not tested before.
- **Subordens defined more loosely than the text** (C20).
  - Chernossolos Rêndzicos (p. 157). The carbonate must be in the layers
    of the A chernozêmico or of the C, with no B of 10 cm or more. Path
    (b), a lithic contact under an A with 150 g/kg of CaCO3, is now
    tested.
  - Cambissolos Hísticos (p. 139) and Organossolos Fólicos (p. 243).
    Both ask for an O hístico: an O layer of the horizonte hístico. The
    text defines the O by a saturation under 30 consecutive days (Cap 2,
    p. 49).
  - Planossolos Nátricos (p. 251). Two paths are tested: (a) the sodium
    in the first layer of the B plânico, within 200 cm; (b) the sodium
    within 150 cm, with Mg + Na above Ca + H in the upper B, where H is
    the CEC less the bases and the Al.
  - Plintossolos Argilúvicos (p. 261). The caráter argilúvico now counts
    with the B textural.
  - Vertissolos Hidromórficos (p. 273). The glei must begin within 50
    cm, or between 50 and 100 cm under greyish horizons. Greyish uses
    the colours the text gives the Argissolos Acinzentados (hue 7.5YR or
    yellower, value 5 or more, chroma under 4), in the maior parte of
    the layers above the glei. The caráter redóxico is no longer read.
  - Vertissolos Ebânicos (p. 273). The caráter ebânico is read in the B
    and C layers within 100 cm, through
    `carater_ebanico(section = "b_and_c")`.

Measured on the 4,674 complete BDsolos profiles, this part against
0.9.452:

|                                           | 0.9.452 | after |
|-------------------------------------------|---------|-------|
| Order agreement                           | 2,956   | 2,956 |
| Subordem agreement (2,955 SiBCS 5 labels) | 1,304   | 1,299 |
| Grade A                                   | 839     | 710   |

- Two Gleissolos with a B textural above the glei leave the order. One
  goes to the Argissolos and one to the Luvissolos. Neither agreed with
  its label before or after.
- 313 of the 741 complete Neossolos now stop at the order: 256
  Regolíticos, 43 Quartzarênicos and 14 Litólicos. 93 Litólicos are
  named through the inference, with grade C.
- Subordem agreement loses 30 and gains 25 among the scored labels:
  - Neossolos −11. The Quartzarênicos of textura francoarenosa cost 13
    (several labels say “textura média”); between the Quartzarênicos and
    the Regolíticos, 8 are lost and 9 gained.
  - Espodossolos Humilúvicos +5.
  - Vertissolos Hidromórficos to Háplicos +2.
  - Planossolos Nátricos to Háplicos −1.
- Three fixtures change:
  - [`make_arenosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_arenosol_canonical.md)
    stays a Quartzarênico, with grade C, since the Regolíticos before it
    are undecided.
  - [`make_chernossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_chernossolo_canonical.md)
    goes from Rêndzicos Órticos típicos to Háplicos Carbonáticos
    típicos. A 40 cm Bk lies between the A and the carbonatic Ck, and
    the text admits only a Bi under 10 cm there.
  - [`make_gypsisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_gypsisol_canonical.md)
    goes from Neossolos Regolíticos Eutróficos típicos to Neossolos.

### Great groups and subgroups of six orders (audit D5 to D23)

The Argissolos, Cambissolos, Chernossolos, Latossolos, Luvissolos and
Nitossolos (readings R22 a to R25 a). D1 came with 0.9.444. D2 to D4,
D7, D10, D12, D13 and D16 came with the attributes of 0.9.452.

- **Nitossolos férricos** (D5; pp. 234-235). The Fe2O3 starts at 150
  g/kg, as the text gives it for the Nitossolos. Before, the 180 g/kg of
  the other orders was used.
- **Latossolos argissólicos** (D6, R24 a; pp. 201-212). The text’s
  “e/ou”: a ratio B/A of 1.4 or more by the means of item (h), or, in a
  B layer (BA left out) within 200 cm, moderate blocky structure with
  few and weak cerosidade. This is `carater_argissolico_lat()`. Before,
  the subgroups called the caráter argilúvico.
- **Cambissolos latossólicos** (D8, R22 a; pp. 144-155). A B with the
  other requirements of the B latossólico, 50 cm thick, whose CEC is 17
  to under 27 cmolc/kg of clay, within 150 cm
  (`carater_latossolico_camb()`). Before, the test was the Argissolos
  one, a B latossólico below a B textural, which a Cambissolo cannot
  meet.
- **Nitossolos latossólicos** (D9; pp. 239-242). The B latossólico must
  lie below the B nítico, within 150 cm (`carater_latossolico_nito()`).
- **Cambissólicos** (D11, R23 a; pp. 126, 204-212, 215).
  - The weatherable minerals and the rock fragments are read from what
    the description records, in two new fields:
    `weatherable_minerals_visible_pct` and
    `rock_fragments_described_pct`. Both are field observations, absent
    when not recorded.
  - The laboratory gravel (`coarse_fragments_pct`) can be of any
    material and is no longer read as rock fragments.
  - Every B layer counts (BA, Btg, Btn and Btf included); BC and B/C do
    not.
  - In the Latossolos the window is 200 cm, and any amount below the
    limits of the B incipiente counts.
- **Plintossólicos and petroplínticos** (D14, D15). The horizonte
  plíntico counts with the caráter plíntico (`carater_plintossolico()`).
  The window is 150 cm, or 200 cm in the Latossolos, where the
  petroplínticos also read 200 cm.
- **Retráticos** (D17). Read in the first 100 cm of the B of the
  Latossolos.
- **Luvissólicos** (D18; pp. 134, 138). Ta of 20 or more and S of 5 or
  more, both in the maior parte of the first 100 cm of the B. Before,
  one B layer was enough.
- **Psamíticos** (D19; p. 203). Clay under 200 g/kg in the maior parte
  of the first 150 cm. Before, the thickness-weighted mean was used.
- **Nitossólicos** (D20, R25 a; pp. 129-138). The structure of the B
  nítico is now required with the cerosidade: blocks or prisms of
  moderate or strong grade, undecided where not recorded.
- **Luvissolos Pálicos** (D21; p. 214). The solum is every A, E and B
  layer; BC, B/C and AC are left out. Before, a designation pattern
  missed most B sub-horizons.
- **Contact depths** (D22). A contact “dentro de 50 cm” may lie at 50
  cm, in `contato_litico()` and `contato_litico_fragmentario()`. The
  lépticos and leptofragmentários lie deeper than 50 cm.
- **Chernossolos Rêndzicos Petrocálcicos** (D23; p. 158). The
  petrocálcico must begin within 150 cm
  (`horizonte_petrocalcico(max_depth_cm =)`).

Measured on the 4,674 complete BDsolos profiles, this part against the
orders and subordens above:

|                                           | before | after |
|-------------------------------------------|--------|-------|
| Order agreement                           | 2,956  | 2,956 |
| Subordem agreement (2,955 SiBCS 5 labels) | 1,299  | 1,300 |
| Great group agreement (1,513 labels)      | 572    | 575   |
| Subgroup agreement (781 labels)           | 223    | 233   |
| Grade A                                   | 710    | 698   |

- 339 complete names change: Latossolos 231, Argissolos 40, Luvissolos
  32, Cambissolos 22, Nitossolos 8, Neossolos 6.
- Name counts on the complete profiles:
  - argissólicos +196 (Latossolos);
  - cambissólicos −53 (no rock fragments are recorded in BDsolos);
  - Pálicos 13 to 45;
  - latossólicos 56 to 77;
  - luvissólicos −16;
  - Eutroférricos 56 to 61 and Distroférricos 91 to 94 (Nitossolos);
  - nitossólicos 93 to 99;
  - psamíticos 56 to 50.
- The subgroup gains are mostly Latossolos Amarelos argissólicos (+6)
  and Cambissolos latossólicos (+4). Of the 6 losses, 5 are típicos
  labels now named argissólicos or latossólicos, and 1 is a Latossolo
  cambissólico label now named típico.
- Four Neossolos Quartzarênicos lépticos with a contact at 50 cm become
  Litólicos. Two Cambissolos lépticos become típicos, since their great
  groups have no líticos subgroup.
- Three fixtures change:
  - [`make_luvisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_luvisol_canonical.md)
    goes from Pálicos cambissólicos to Pálicos típicos.
  - [`make_luvissolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_luvissolo_canonical.md)
    and
    [`make_retisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_retisol_canonical.md)
    go from Órticos típicos to Pálicos típicos.

### Great groups and subgroups of seven orders (audit E3 to E28)

The Espodossolos, Gleissolos, Neossolos, Organossolos, Planossolos,
Plintossolos and Vertissolos (readings R26 a to R28 a).

- Already done in earlier changes:
  - E1 and E8 came with 0.9.444;
  - E2, E4, E13, E15 and E21 came with 0.9.452.
- **Sections of the great groups** (E3, E10 to E12, R26 a). The clay
  activity, the V and the caráter alumínico gain an argument
  `section = "bc_100"`, `"all_50"`, `"c_150"`, `"b_150"` or
  `"bc_first_100"`. These are the sections the text names for each
  order:
  - the Gleissolos read the B and/or C within 100 cm of the surface;
  - the Litólicos, the horizons within 50 cm;
  - the Flúvicos and Regolíticos, the C within 150 cm, undecided without
    a C;
  - the Planossolos Háplicos, the B within 150 cm, or 200 cm when the B
    begins deeper;
  - the Plintossolos, the first 100 cm of the B and/or C.

  Before, these read the first 100 cm of the B, or one C layer at any
  depth.
- **Espodossolos** (E5 to E7, R28 a; pp. 166-174).
  - The Hidromórficos, Hidro-hiperespessos and Hiperespessos read the
    depth of the B espódico (`carater_espodico_profundo()`). Before, the
    caráter espódico, which needs the oxalate, stood in.
  - `carater_hidromorfico(subordem =)` is the test of each subordem: an
    H hístico, an Eg, manganese in the E or B espódico (Humilúvicos),
    and also mottles or iron oxides (the others).
  - The arênicos and espessarênicos read areia or areia franca from the
    surface to the top of the B espódico (`carater_arenico_espodico()`).
- **Gleissolos intergrades** (E9, E19, E20, R27 a).
  - The cambissólicos read a B layer inside the glei, 10 cm or more
    (`carater_bi_glei()`).
  - The luvissólicos read a B textural coincident with the glei, with no
    abrupt change (`carater_bt_glei()`).
  - The argissólicos read a B textural with no abrupt change, or a B
    incipiente with the caráter argilúvico
    (`carater_argissolico_glei()`).
  - The planossólicos read the caráter plânico alone
    (`carater_planossolico(b_planico = FALSE)`).
  - The neofluvissólicos ask for the caráter flúvico with four layers or
    more within 100 cm (`carater_neofluvissolico_glei()`).
- **Organossolos Fíbricos, Hêmicos and Sápricos** (E14). The class is
  read in the maior parte of the H and O layers within 100 cm. Before,
  one layer was enough.
- **Unreachable intergrades** (E16, E17). The Quartzarênicos Órticos
  argissólicos read the lamellae (`carater_lamelas_rq()`). The
  latossólicos read an areia franca near the francoarenosa with weak
  granular structure (`carater_latossolico_rq()`). The Plintossolos
  Concrecionários latossólicos and cambissólicos read the B latossólico
  or the B incipiente within 150 cm.
- **Neossolos Litólicos Carbonáticos** (E18). No A chernozêmico is
  allowed (`carater_carbonatico_litolico()`).
- **Plintossólicos and solódicos** (E22, E23). The plintossólicos of the
  Gleissolos, Neossolos and Planossolos read `carater_plintossolico()`.
  The solódicos of the Planossolos, Plintossolos and Vertissolos read
  within 150 cm.
- **Boundaries** (E24). The espessarênicos, térricos and tiônicos lie
  beyond 100, 30 and 100 cm. A boundary at exactly the limit no longer
  counts for both classes.
- **H hístico** (E25). The Gleissolos Tiomórficos Hísticos ask for an H
  (`horizonte_H_histico()`).
- **Planossolos espessos and mésicos** (E26). A layer of francoarenosa
  or finer texture must lie above the B plânico.
- **Regolíticos Psamíticos** (E27). No Cr is allowed within 50 cm.
- **Neossolos Quartzarênicos Hidromórficos** (E28; pp. 222-223). This is
  a test of their own (`carater_hidromorfico_rq()`). The drainage class
  of the site must be imperfectly, poorly or very poorly drained. Then
  either an H hístico, or the colours of item (d) in a layer within 50
  cm, is needed. The water-table observations of items (b) and (c) are
  recorded nowhere and count as absent.

Measured on the 4,674 complete BDsolos profiles, this part against the
six orders above:

|                                      | before | after |
|--------------------------------------|--------|-------|
| Order agreement                      | 2,956  | 2,956 |
| Subordem agreement                   | 1,300  | 1,300 |
| Great group agreement (1,513 labels) | 575    | 582   |
| Subgroup agreement (781 labels)      | 233    | 239   |
| Grade A                              | 698    | 697   |

- 150 complete names change.
- Gleissolos:
  - 25 more stop at the subordem (41 to 66), mostly where no clay is
    measured, so the activity of the section is undecided;
  - the Ta, Tb, Eutróficos, Distróficos and Alumínicos move with the
    section;
  - the cambissólicos go from 3 to 10.
- Espodossolos: the arênicos rise (188 to 206 complete names across the
  orders) and the espessarênicos go from 13 to 15.
- Neossolos:
  - the Quartzarênicos Hidromórficos go from 20 to 9 names. Four
    hidromórfico labels are lost: their layers within 50 cm have neither
    the colours nor the mottles item (d) asks for;
  - five Litólicos gain a great group from the horizons within 50 cm.
- Great group agreement: 14 gained, 7 lost. Subgroup agreement: 8
  gained, 2 lost.
- Two fixtures change:
  [`make_gleissolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_gleissolo_canonical.md)
  and
  [`make_gleysol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_gleysol_canonical.md)
  go from Gleissolos Háplicos Ta Eutróficos típicos to cambissólicos, as
  reading R27 a anticipated.

### Families (audit F1 to F23)

Readings R30 a to R34 a and R36 a. The family is not part of the name
unless `classify_sibcs(include_familia = TRUE)` is asked, so no name
changes otherwise.

- **Texture** (F1 to F4, R33 a, R34 a; Cap 1, pp. 46-47; Cap 18, pp.
  282-284).
  - The notation is binary, the A and E against the B and C, when the
    two differ (“textura média/argilosa”).
  - The Neossolos Quartzarênicos take the subgrupamento, not the
    textural group.
  - The arênicos and espessarênicos of the Argissolos, Luvissolos,
    Planossolos and Plintossolos are recognised by their name. Before,
    the end of the code was read, which missed half of them.
  - The subgrupamento classes are the textural classes of the triangle:
    areia, areia franca, francoarenosa with more than 520 g/kg of sand,
    franco-argiloarenosa.
- **Constituição esquelética** (F5, R31 a). It reads the calhaus
  (`cobbles_stones_wt_pct`) as an estimate of the volume over 2 cm. The
  gravel is no longer read.
- **A type** (F6 to F8, R30 a).
  - The A antrópico comes right after the hístico.
  - The A moderado is undecided where the surface horizon has no carbon,
    V or moist colour.
  - The type is left out where the class name already says it (húmicos,
    hísticos, chernossólicos).
- **Base saturation and álico** (F9 to F12, R32 a, R36 a).
  - Both are left out only where the class name already says them
    (Eutróficos, Distróficos, Eutroférricos, Distroférricos,
    Eutrocoesos, Distrocoesos, Alumínicos), and the V also in the
    Chernossolos and Luvissolos. Before, they were left out by order,
    against the decision of 0.9.297.
  - V is read in the B (or in the C with no B), without the epi-, meso-
    and endo- prefixes.
  - The álico is read in any mineral layer, so the epi- prefix covers
    the
    1.  
- **Activity of the clay** (F13 to F15; p. 287).
  - Read in the B (BA in, BC out), or in the C with no B. Before, every
    horizon within 150 cm was read, the A included.
  - Not applied to areia or areia franca.
  - Applied also to the Latossolos, Chernossolos, Luvissolos and
    Vertissolos (“mesmo para”, p. 287).
- **Iron oxides** (F16 to F19; p. 287).
  - The Neossolos Litólicos and Regolíticos take them from their
    horizons, since they have no B. The other Neossolos do not take
    them.
  - They are left out where the great group already says them (the
    férricos).
  - The Nitossolos are férricos from 150 g/kg.
- **Ândico** (F20). Only for the Cambissolos Hísticos and the
  Organossolos Fólicos.
- **Organossolos** (F21, R36 a).
  - The organic layers are those with 80 g/kg of carbon or more, or
    designated H or O.
  - “espesso” counts the organic material continuous from the surface.
  - The lenhosidade has the classes of the stoniness: 3-15, 15-50 and
    50-90 %.
- **Clay mineralogy** (F22).
  [`familia_mineralogia_argila_geral()`](https://hugomachadorodrigues.github.io/soilKey/reference/familia_mineralogia_argila_geral.md)
  gives only the Ki/Kr classes of the text. The “esmectítica” and
  “mista” are gone.
- **Concretions** (F23; pp. 81, 284-285). A new dimension, with the
  prefix of their depth (“endoconcrecionário”). It is read from a “cn”
  designation or the site field `petroplinthite_present`.

Measured on the 4,744 complete BDsolos records, this part against the
great groups and subgroups above:

| Family dimension              | profiles with a value, before | after |
|-------------------------------|-------------------------------|-------|
| Saturação por bases           | 160                           | 1,131 |
| Álico                         | 286                           | 1,950 |
| Atividade da argila           | 2,389                         | 3,498 |
| Tipo de horizonte superficial | 3,294                         | 2,880 |
| Constituição esquelética      | 102                           | 3     |
| Concrecionário                | 0                             | 148   |

- Against the BDsolos’s own fields:
  - álico: 125 of its 1,159 álico profiles before, 810 now. soilKey also
    gives álico to 530 profiles the field calls distrófico or eutrófico,
    against 83 before;
  - Ta and Tb: 682 of 843 compared before (81 %), 985 of 1,064 now (93
    %).
- The textural group changes in 1,714 profiles, mostly to a binary
  notation.
- Families of 31 of the 44 fixtures change. Among them:
  - [`make_acrisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_acrisol_canonical.md)
    gains “epiálico”;
  - [`make_arenosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_arenosol_canonical.md)
    goes from “textura arenosa” to “textura muito arenosa”;
  - [`make_cryosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cryosol_canonical.md)
    and
    [`make_leptosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_leptosol_canonical.md)
    lose “esquelética”;
  - [`make_umbrisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_umbrisol_canonical.md)
    loses “A húmico”;
  - [`make_andosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_andosol_canonical.md)
    loses “ândico”;
  - [`make_latossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_latossolo_canonical.md)
    and
    [`make_ferralsol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_ferralsol_canonical.md)
    gain “Tmob”;
  - the Chernossolos and Luvissolos fixtures gain “Tma”.

## soilKey 0.9.457

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains scenario Z6: Z5 plus the NASIS effervescence with HCl and the KSSL
estimated organic carbon where no organic carbon is measured. No package
code changes.

- 56.8 % of the orders right on the 26,726 pedons (Z5: 56.7 %); 20
  pedons change order, 12 to the right one, mostly Alfisols that become
  Aridisols.
- Neither source fills much: NASIS records effervescence mostly where it
  is present, and the estimated organic carbon covers few of the upper
  layers that lack a measured one.

## soilKey 0.9.456

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains scenario Z5: Z4 plus the dry and moist rupture resistance recorded
in NASIS. No package code changes.

- The soilKey NASIS loader does not read the rupture resistance, so the
  consistence of scenarios W to Z4, and of H, was empty: the gain of W
  came from structure alone. The README now says so.
- Z5 gets 56.7 % of the orders right on the 26,726 pedons (Z4: 56.6 %);
  72 pedons change order, 48 to the right one and 14 away from it, most
  of them to Mollisols (37 to 38 %).

## soilKey 0.9.455

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains scenario Z4: Z3 plus the share of the fine earth in 0.02-2.0 mm
(coarse silt plus total sand), which item 3a of the andic test and the
Vitrandic subgroups read. No package code changes.

- 56.6 % of the orders right on the 26,726 pedons, as for Z3 (balanced
  accuracy 48.2 %, against 47.9 %). The Andisols go from 28 to 30 %; 30
  pedons change order, 22 of them to Andisols (12 rightly).
- Volcanic glass is now the one measurement the undecided Andisols lack.

## soilKey 0.9.454

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains scenario Z3: Z2 plus the pH in NaF and, where the 33 kPa and
oven-dry bulk densities are missing, the field-moist one. No package
code changes.

- 56.6 % of the orders right on the 26,726 pedons (balanced accuracy
  47.9 %), against 56.5 % for Z2. The Andisols go from 22 to 28 %; those
  still undecided lack mostly volcanic glass and the 0.02-2 mm fraction.
- On the pedons classified since 1999, 55.4 % (H: 61.3 %).
- `02_classify_scenarios.R` builds the SOLUS inputs on all the cores, as
  the conversion to a PedonRecord was the slow step of a run; the
  results are the same. It also defines scenarios Z4 to Z11, whose
  results follow.

## soilKey 0.9.453

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains scenario Z2, Z plus the phosphate retention and the volcanic glass
of the lab, and a summary by date of the reference classification. No
package code changes.

- Z2 gets 56.5 % of the orders right on the 26,726 pedons (balanced
  accuracy 47.4 %), against 56.3 % for Z. The Andisols go from 0 to 22 %
  (41 % in H, which reaches them through the NASIS diagnostic feature
  “andic soil properties”); 184 stay undecided, mostly for want of
  volcanic glass, bulk density and pH in NaF.
- Half of the 70 pedons keyed as Andisols against another reference
  order were classified before 1990, when there was no Andisol order.
- `07_by_classdate.R` scores every scenario on the pedons classified
  since 1990, 1999 and 2014. The SOLUS scenarios do not gain (Z2: 56.5 %
  on all pedons, 55.3 % since 1999, 53.4 % since 2014), but H does
  (60.0, 61.3 and 64.1 %): the NASIS diagnostic features it falls back
  on are recorded for 38 % of the pedons classified before 1990 and 83 %
  of those since 2014.

## soilKey 0.9.452

The sixth change of the SiBCS 5th edition (2018) audit: the diagnostic
attributes (audit B1 to B25; readings R15 a, R16 a, R17 a, R18 a, R19 a,
R20 a, R21 a, decided by Hugo Rodrigues on 27 November 2026). B13, B15,
B16, B21 and B23 came with earlier changes, the caráter crômico (B18)
with the colour subordens of 0.9.447.

- **Caráter alumínico** (B1, E4). `carater_aluminico()` is the 2018
  character under its 2018 name (`carater_alitico()` stays as an alias).
  It is read in the maior parte of the first 100 cm of the B, BA
  included and BC not, as the classes read it (pp. 116-119, 140, 196);
  in the C only where there is no B. One layer anywhere, the BC and a C
  below a B included, was enough. Each layer is three-valued: aluminium
  under 4 cmolc/kg says no, either saturation says yes, so a V not
  recorded no longer leaves undecided a layer whose aluminium saturation
  decides.
- **Tb and Distrófico are tested, not negated** (R21 a). The new
  `atividade_argila_baixa()` and
  [`distrofico()`](https://hugomachadorodrigues.github.io/soilKey/reference/distrofico.md)
  test the low activity and the low V in the maior parte of the section,
  as `atividade_argila_alta()` and
  [`eutrofico()`](https://hugomachadorodrigues.github.io/soilKey/reference/eutrofico.md)
  test the high ones: where the layers are exactly half and half,
  neither holds and the profile goes on to the next class. The 15 Tb
  great groups of the rules read `atividade_argila_baixa`. Item (d) of
  the B nítico reads it too, three-valued: an activity that cannot be
  told was taken for a low one (with the caráter alumínico it does not
  matter).
- **Caráter ácrico** (B3, R17 a). The sum of bases, read as the other
  attributes read it (`.sibcs_sum_bases()`), plus the aluminium, per kg
  of clay, in any layer within 150 cm of the surface (pp. 196-199). The
  effective CEC column it read is filled by no BDsolos survey.
- **Caráter ebânico** (B4, R18 a). The colours of the text, moist and
  dry, in the maior parte of the first 100 cm of the B (or of the C
  where there is no B); “preto ou cinzento muito escuro” is value 3 or
  less with chroma 1 or less. The key’s `chernossolo_ebanico()` read one
  B layer and the moist colour only, an unrecorded colour was no, and a
  profile with no B threw an error; `carater_ebanico()` asked besides Ta
  and V of 65 %, which the text does not.
- **Caráter rúbrico** (B5, R18 a). Moist value 4 or less and the dry
  value at most one unit above it, in a hue redder than 5YR, within the
  first 100 cm of the B, BC not; a chroma of 4 or more decided.
- **Contato lítico fragmentário** (B6, R19 a). A Cr is no longer one
  (the text sets the Cr brando against the lithic and fragmentary
  contacts); the contact is read where the survey records it, a
  designation with “fragm” or the new site field
  `lithic_contact_fragmentary` (the BDsolos “Presença contato lítico
  fragmentário”).
- **Caráter espódico** (B7): no fallback to any B with 0.5 % of carbon
  and Fe-DCB.
- **Caráter argilúvico** (B8): the ratio of item (h) of 1.4 or more and
  a B with prismatic structure, or blocky of moderate grade or more,
  three-valued; it asked for a whole B textural.
- **Caráter êutrico** (B9): the maior parte of the layers within 100 cm,
  as the classes read it (pp. 173, 225, 231, 264); one layer anywhere
  was enough.
- **Caráter flúvico** (B10): stratification e/ou irregular carbon,
  within 150 cm (`test_fluvic_stratification(either = TRUE)`); both were
  required, within 100 cm.
- **Caráter plânico, second path** (B11): the caráter redóxico above the
  B with the abrupt textural change (p. 36), not the caráter sódico; a B
  plânico left undecided leaves it undecided.
- **Material orgânico fíbrico, hêmico, sáprico** (B12): the
  pyrophosphate index (`pyrophosphate_index`) is read, fíbrico 40 % of
  fibre or more with an index of 5 or more (75 % needs none), sáprico
  under 17 % with an index of 3 or less; where the index the class needs
  is not recorded the layer is undecided between two classes.
- **Caráter dúrico** (B14): the strong cementation of the text (a strong
  or indurated class, the “m” of a cemented designation other than km,
  cm or fm, a duripã, a caráter plácico). It passed a weak or moderate
  cementation and excluded a strong one.
- **Férrico, perférrico** (B17): the maior parte of the first 100 cm of
  the B, not one B layer.
- **Caráter vértico** (B20), new: slickensides, cracks or wedge-shaped
  or parallelepipedic structure, a field observation; the vertissólicos
  classes read it with the horizonte vértico.
- **Caráter concrecionário and litoplíntico** (B22, R15 a), new: a “cn”
  layer or the new site field `petroplinthite_present` (the BDsolos
  “Presença Petroplintita”), and an F layer or a petroplinthic layer of
  any thickness; the petroplínticos classes read them with the horizons.
- **Caráter plíntico** (B24): plinthite of 15 % or more in a layer too
  thin for the horizonte plíntico counts too.
- **Caráter retrátil** (B25, R20 a): a field observation only, the new
  horizon field `retractile_present`; the COLE or slickensides proxy is
  gone.
- **Caráter coeso** (B2, R16 a): subsurface horizons only, textura média
  or finer, the consistence a field observation (absent where not
  recorded), the ranges read as the other field terms.

Measured on the 4,674 complete BDsolos profiles against 0.9.450:

|                                        | 0.9.450 | 0.9.452 |
|----------------------------------------|---------|---------|
| Order agreement                        | 2,959   | 2,956   |
| Subordem agreement (labels of SiBCS 5) | 1,313   | 1,304   |
| Grade A                                | 766     | 839     |

- 654 complete names change; no fixture changes.
- Order: three Nitossolos with no CEC recorded become Argissolos (all
  three agreed): item (d) of the B nítico is undecided for them, and the
  key goes on to the next class with grade C.
- Subordem: 20 Cambissolos Háplicos become Flúvicos (13 of them labelled
  Háplicos) and 14 Neossolos Regolíticos become Flúvicos (8 gained), by
  the “e/ou” of the caráter flúvico; 6 Neossolos Litólicos become
  Regolíticos (5 agreed) now that a Cr is no fragmentary contact.
- Labels reached: ácricos 0 to 37 of 40 (213 names); petroplínticos 3 to
  36 of 129 (64 names); flúvicos 4 to 16 of 81; dúricos 0 to 3 of 3;
  vertissólicos 15 to 34 names; alumínicos 366 to 303 names (labels
  reached 63 to 60 of 79); fragmentários 24 to 1.

## soilKey 0.9.451

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains scenario Z: Y plus slickensides, COLE, the ammonium oxalate Al, Fe
and Si, and the bases, CEC and acidity at pH 8.2, so that base
saturation by sum of cations reaches the key. No package code changes.

- 56.3 % of the orders right on the 26,726 pedons (kappa 0.48, balanced
  accuracy 45.5 %), against 54.0 % for Y and 60.0 % for the lab +
  morphology
  - climate scenario H; 73.6 % where the true order is decidable.
- The slickensides unlock the Vertisols (0 to 49 %), and base saturation
  by sum of cations takes the Ultisols from 42 to 58 %, both the values
  of H. The Spodosols go from 19 to 26 %.
- What is left to H is the Andisols (0 %; phosphate retention and
  volcanic glass are not in the panel), the Mollisols (37 % against 46
  %) and the Histosols.
- A rebuild of the panel and a rerun of every scenario against a fixed
  copy of the package gave the same results; the scripts read
  `SOILKEY_PKG` to choose that copy.

## soilKey 0.9.450

The fifth change of the SiBCS 5th edition (2018) audit: the diagnostic
horizons (audit A1 to A26; readings R6 a, R8 a, R13 a, R14 a, R15 a,
decided by Hugo Rodrigues on 27 November 2026).

- **A húmico** (A1 to A3, R8 a). The A is the run of its sub-horizons
  from the surface, AB, AC and AE included (`.sibcs_surface_a()`): the
  carbon times the thickness of each is summed and the clay is their
  weighted mean, as Tabela 1 sums A1, A2 and AB (pp. 51-52); only the
  layers starting within 5 cm were read. Its thickness is that of the A
  chernozêmico (`.sibcs_a_thickness()`), not a flat 18 cm, and its
  carbon, the weighted mean of the A, is below the 80 g/kg of the
  hístico.
- **A chernozêmico** (A5): with 400 g/kg or more of CaCO3 equivalent the
  moist value may reach 5, the dry value is not asked, and the carbon is
  25 g/kg or more in the upper 18 cm (p. 50).
- **A antrópico** (A6): artefacts recorded in the A, and an A
  sub-horizon of 20 cm or more with 30 mg/kg or more of Mehlich-1
  phosphorus (p. 53). It was the WRB hortic horizon (a carbon minimum
  the text does not have, the layers within 5 cm only, the Mehlich-3
  phosphorus). The BDsolos loader now puts its “Fósforo assimilável”,
  extracted with Mehlich-1, in the new `p_mehlich1_mg_kg`, and no longer
  in `p_mehlich3_mg_kg`.
- **A fraco and A moderado** (A7): under 5 cm is said of the whole
  surface horizon; item (a) is three-valued; the A moderado is undecided
  where another surface horizon is.
- **B textural thickness** (R6 a): 15 cm where the A and B exceed 150 cm
  or the A or E right above is areia or areia franca, 7.5 cm otherwise.
- **B incipiente** (A10, A11): item (c), texture francoarenosa or finer;
  the exclusions are the horizons of this system (B nítico, B espódico,
  B plânico, duripã, petrocálcico, fragipã, plíntico), not the WRB
  tests.
- **B nítico** (A12): the relação textural of footnote 4 (p. 56), with
  its control section and BC excluded, in place of the mean clay of the
  B layers over that of the A.
- **B espódico** (A14, R13 a): a Bh, Bhs or Bs below any E, with 0.5 %
  of organic carbon or more.
- **Fragipã** (A16, R14 a): a horizon designated “x”, of 15 cm, unless
  its dry consistence is recorded and is not hard; no bulk-density limit
  (the WRB fragic horizon still counts). Not shown either way, it is
  absent.
- **Horizonte concrecionário** (A17, R15 a): coarse fragments of 50 % or
  more in a layer designated “c”, of 30 cm.
- **Horizonte cálcico** (A18): 15 cm of adjoining layers, enriched as a
  whole over the layer right below.
- **Sulfúrico, duripã, plíntico, E álbico** (A23 to A26) follow the text
  in place of the WRB thionic, duric, plinthic and albic horizons: the
  sulfúrico takes jarosite, sulfate or sulfidic materials right below
  it; the duripã is a silica-cemented pan; the plíntico asks 15 % of
  plinthite in 15 cm and no iron criteria; the E álbico has the colours
  of items (a) to (d), p. 66.

Measured on the 4,674 complete BDsolos profiles against 0.9.449:

|                                        | 0.9.449 | 0.9.450 |
|----------------------------------------|---------|---------|
| Order agreement                        | 2,956   | 2,959   |
| Subordem agreement (labels of SiBCS 5) | 1,317   | 1,313   |
| Grade A                                | 443     | 766     |

- 166 names change; 59 orders, agreement among them 14 to 17.
- Espodossolos +7, all agreeing with their labels (R13 a). Seven
  profiles become Plintossolos by the horizonte concrecionário, 3 of
  them agreeing (2 agreed under their former order). Names with húmicos
  or espesso-húmicos +64 -11 (A1); fragipânicos +22 (R14 a).
- The B nítico by the ratio of footnote 4 moves 6 Argissolos to
  Nitossolos and 3 Nitossolos to Argissolos; agreement among them falls
  from 7 to 2. The text is clear, and the cost is the one the audit
  announced.
- 22 Cambissolos become undecided orders: their B has no texture
  recorded, or is areia franca (item c of the B incipiente).
- The grade A rises because the fragipã is absent, not undecided, where
  no horizon is designated “x”.
- Fixture `make_andosol_canonical`: Cambissolos Húmicos Distróficos
  típicos to Cambissolos Háplicos Ta Distróficos típicos; its A has a
  mean carbon of 80 g/kg, not below the hístico (A3, as the audit
  foresaw).

## soilKey 0.9.449

The fourth change of the SiBCS 5th edition (2018) audit: the BDsolos
loader (audit L1 to L9) and the contrast of the mottles in the caráter
redóxico (B23), decided by Hugo Rodrigues on 27 November 2026 (reading
R35 a for the litter layers, R17 a for the sum of bases).

- **CaCO3 and calhaus in %** (L1, L9). “Equivalente de Carbonato de
  Cálcio” is in g/kg though its header names no unit; it was stored as
  it came, so 15 g/kg passed the 150 g/kg of the caráter carbonático.
  “Calhaus (g/Kg)”, the fragments of 2 to 20 cm, goes to the new
  `cobbles_stones_wt_pct`.
- **Electrical conductivity** (L2): “Condutividade Elétrica” goes to
  `ec_dS_m` (1,171 horizons), which the caráter salino and sálico read.
- **Consistence** (L3): the dry consistence goes to `rupture_resistance`
  and both are put in the classes of the schema (“Muito dura” very hard,
  “Friável” friable), a range by its weaker class. The dry one went to a
  column the schema does not have and the moist one stayed in
  Portuguese, so the caráter coeso never held.
- **Ca + Mg and valor S** (L4, R17 a): read into the new `ca_mg_cmol`
  and `sum_bases_cmol`. The sum of bases of the caráter êutrico,
  luvissólico and alítico (`.sibcs_sum_bases()`) is Ca + Mg + K + Na, or
  Ca + Mg determined together + K + Na, or the valor S reported, or V x
  T / 100. The caráter luvissólico summed the cations recorded and took
  the others as zero.
- **Second and third structure** (L5): in a B horizon whose first
  structure is not blocky, prismatic, columnar, wedge-shaped or
  parallelepipedic, a later occurrence that is gives the structure
  (form, grade and size).
- **Mottles** (L6, B23): a range (“Pouca a comum”) is read by its lower
  end; the contrast goes to `mottle_contrast` (faint, distinct,
  prominent, one per mottle). The caráter redóxico asks mottles at least
  common and distinct, or abundant of any contrast (pp. 36-37); where
  the mottles are common and their contrast is not recorded it is
  undecided.
- **Litter layers measured upward** (L7, R35 a): an O written “3-0” lies
  from -3 to 0 cm (206 horizons in 186 profiles); the horizonte hístico
  counts the top of the soil from it.
- **Phosphorus** (L8): decimal commas kept and “\<1” read as the limit
  (horizons with P 15,925 to 23,665). The field still bears the name
  `p_mehlich3_mg_kg` for a Mehlich-1 determination; that goes with the A
  antrópico (A6) in the change of the horizons.

Measured on the 4,674 complete BDsolos profiles against 0.9.447 (0.9.448
changes no package code):

|                                        | 0.9.447 | 0.9.448 |
|----------------------------------------|---------|---------|
| Order agreement                        | 2,957   | 2,956   |
| Subordem agreement (labels of SiBCS 5) | 1,311   | 1,317   |
| Grade A                                | 391     | 443     |

- 159 names change (170 records). Coesos +84 (Distrocoesos 45,
  Eutrocoesos 13, with latossólicos, arênicos, abrúpticos below them);
  Sálicos and salinos +40; Carbonáticos -25.
- Five orders change. The two Chernossolos Rêndzicos whose CaCO3 is 48
  to 78 g/kg become Neossolos Regolíticos (their labels do not follow
  their data, audit section 6); a Latossolo becomes a Nitossolo, as
  labelled, by its blocky second structure; two Plintossolos by label
  move between Argissolos, Planossolos and Gleissolos.
- Seven undecided orders list Luvissolos and Argissolos among the
  candidates, where the B now has a blocky structure with no grade
  recorded.
- The 44 canonical profiles do not change.

## soilKey 0.9.448

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains scenario Y: X plus the exchangeable Na and ESP from the lab and
the lab horizon designations, read with designation inference. No
package code changes.

- 54.0 % of the orders right on the 26,726 pedons (kappa 0.45), against
  43.4 % for X and 60.0 % for the lab + morphology + climate scenario H;
  72.1 % where the true order is decidable.
- The designations unlock the Aridisols (0 to 66 %), and the Alfisols
  (62 to 80 %) and Entisols (49 to 69 %) reach the values of H. The
  Ultisols go from 33 to 42 % and the Spodosols from 0 to 19 %.
- What is left to H is the Vertisols (no slickensides, 0 %), 1,238
  Ultisols keyed as Alfisols, 3,421 Mollisols left undecided, and the
  Andisols and Spodosols, which need the oxalate extracts.

## soilKey 0.9.447

The third change of the SiBCS 5th edition (2018) audit: the colour
subordens, the Brunos, and the reading of the BDsolos labels at the
subordem level (audit C6, C7, N1, N2; readings R3 a, R4 a, R29 a,
decided by Hugo Rodrigues on 27 November 2026).

- **Colour subordens read as the text says** (C6). The moist hue is
  placed on a continuous scale (`.sibcs_hue_score()`), so every Munsell
  hue is read (3.5YR, 4YR, 6YR…) and the red hues 10R to 2.5R no longer
  rank as yellower than 10YR, which let them pass “7,5YR ou mais
  amarelo”. The colour is taken in the maior parte of the first 100 cm
  of the B, BA included (`.sibcs_b_first_100()`,
  `.sibcs_maior_parte()`), BA excluded for the Nitossolos Vermelhos
  (p. 234); until 0.9.446 one B layer decided. The maior parte is taken
  on the thickness whose colour is recorded (reading R3 a); with no
  colour in the section the test is undecided. This applies to the
  Argissolos Acinzentados, Amarelos and Vermelhos, the Latossolos
  Amarelos and Vermelhos, the Nitossolos Vermelhos and the Luvissolos
  Crômicos (caráter crômico, p. 34).
- **Argissolos Bruno-Acinzentados** (p. 115): value 3 to 4 (it was 4 or
  less), and the darkening of the upper part of the B is tested: moist
  value or chroma below the sub-horizon right below, and dry value or
  chroma below one of the sub-horizons above. Dry colour is rarely
  recorded, so the class is mostly undecided: 171 complete profiles were
  named so, none now.
- **Latossolos and Nitossolos Brunos** (C7; pp. 195, 234): caráter
  retrátil, and an A húmico or organic carbon above 10 g/kg down to 70
  cm (40 cm for the Nitossolos), and the brunada colour (7,5YR or
  yellower with value 4 or less and chroma 6 or less, or 5YR with value
  4 or less and chroma under 6) predominant in the upper half of the B
  (reading R4 a). Until 0.9.446 the colour alone, of any B layer, on the
  broken hue scale. No BDsolos profile records the caráter retrátil, so
  none is a Bruno (201 were). The other two paths work: 31 complete
  Latossolos and Nitossolos have the colour and the A húmico or the
  carbon, 12 of them with a Brunos label.
- **Labels at the subordem level** (N1, N2, R29 a).
  `normalise_febr_sibcs(level = "subordem")` gives a subordem only when
  the label writes one of SiBCS 5, in the form
  [`classify_sibcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs.md)
  names it (“ARGISSOLO VERMELHO-AMARELO.” and “ARGISSOLO VERMELHO
  AMARELO” are both “Argissolos Vermelho-Amarelos”; the full stop stayed
  in the name and the space made Vermelhos before). Old names, labels
  whose stated attributes move them to another order, and labels with
  the order alone give `NA`, so they are left out of the subordem score:
  Anexo I correlates the old names with orders only (p. 342).

Measured on the 4,674 complete BDsolos profiles against 0.9.445:

|                                             | 0.9.445 | 0.9.447        |
|---------------------------------------------|---------|----------------|
| Order agreement                             | 2,957   | 2,957          |
| Subordem labels scored                      | 4,612   | 2,955          |
| Subordem agreement, labels scored as before | 1,097   | 1,349          |
| Subordem agreement, labels of SiBCS 5 only  | 1,081   | 1,311 (44.4 %) |
| Named “cor a determinar”                    | 73      | 111            |

- 821 names change, none at the order. Of the 1,657 labels no longer
  scored, 1,300 are old names by their first word and 357 write a modern
  order with no subordem of SiBCS 5 (“Latossolos Roxos”, “Cambissolos
  Eutróficos”, “Luvissolos Hipocrômicos”…).
- On the labels of SiBCS 5, 289 profiles gain the subordem and 59 lose
  it; Argissolos 155 to 244 of 681, Latossolos 390 to 520 of 1,018,
  Nitossolos 25 to 38 of 125, Luvissolos 32 to 30 of 57. Of the losses,
  25 now stop at “cor a determinar”: no colour is recorded in the first
  100 cm of the B, where the catch-all used to take them.
- Fixtures:
  [`make_alisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_alisol_canonical.md)
  goes from Argissolos Bruno-Acinzentados Ta Alumínicos típicos to
  Argissolos Amarelos Ta Alumínicos típicos.

## soilKey 0.9.446

The KSSL key-ceiling benchmark (`inst/benchmarks/kssl_key_ceiling/`)
gains three scenarios that add back, on top of the SOLUS100 properties,
what the USDA key reads and SOLUS does not map. No package code changes.

- **V, base saturation and colour.** NH4OAc base saturation and the
  moist and dry Munsell colour: 10.5 % of the orders right on the 26,726
  pedons, against 9.9 % with the SOLUS properties alone. The mollic
  epipedon still stays undecided without structure and consistence.
- **W, structure and consistence.** 26.7 %. The Mollisols recall goes
  from 0 to 41 % and the Inceptisols from 8 to 77 %; the cambic horizon
  also takes 1,176 Entisols.
- **X, clay films.** 43.4 %, above the no-information rate (27.6 %). The
  argillic horizon brings the Alfisols from 0 to 62 % and the Ultisols
  from 5 to 33 %. The gap to the lab + morphology + climate scenario
  (60.0 %) is mostly the designations, the base saturation by sum of
  cations, the exchangeable Na, the oxalate extracts and slickensides.

## soilKey 0.9.445

The second change of the SiBCS 2018 audit (decision G2, Hugo,
2026-11-27): the rule for data that are not recorded now holds in the
SiBCS diagnostics. A field observation that is not recorded is absent. A
measurement, a colour, a structure or a boundary that is not recorded is
undecided. On the 4,674 complete BDsolos profiles with a readable label,
order agreement goes from 2,980 to 2,957 and subordem agreement from
1,104 to 1,097. Grade A rises from 150 to 391, since the many field
observations that were undecided (plinthite, redox features,
cementation) are now absent.

- **Field observations not recorded are absent** (audit B21, A6).
  - The caráter plíntico, redóxico, dúrico and plácico, and the
    horizonte plíntico, were undecided wherever plinthite, redox
    features or cementation were not recorded: the caráter plíntico on
    every complete profile. The horizonte plíntico is absent in a
    profile with no plinthite recorded, whatever iron data the WRB 2022
    criteria ask for.
  - The A antrópico needs the artefacts the text makes obligatory
    (p. 53). Up to 0.9.444, an A with no artefacts recorded deferred to
    the WRB hortic test.
- **A CaCO3 not determined is no carbonate** (Hugo, 2026-11-27).
  - The surveys determine the CaCO3 equivalent only where the soil
    effervesces, and only 95 of the complete profiles have it in any
    layer.
  - The caráter carbonático and hipocarbonático, and the horizonte
    cálcico of a profile with no CaCO3 determined, are absent, not
    undecided.
- **Measurements, colours, structures and boundaries not recorded are
  undecided** (audit A4, A8, A9, A13, A19, B13, E14, reading R7 (a)).
  - The mudança textural abrupta needs the jump within 7.5 cm. Where the
    distinctness of the transition is not recorded, it is undecided;
    until now the jump alone passed. This also affects item (g) of the B
    textural and the B plânico.
  - B textural: a ratio that cannot be computed for want of clay is
    undecided, and so is item (i) where a cerosidade is recorded with no
    clay, structure type or grade. A cerosidade that is not recorded
    stays absent. The three items are combined three-valued.
  - B plânico: a first B whose colour is not recorded, or whose
    transition is undecided, leaves the horizon undecided. A structure
    that is not recorded still passes (decision of 12 October, reading
    R9).
  - Hístico: undecided where O or H layers without carbon could make the
    thickness.
  - A chernozêmico: a carbon, V, moist colour, dry value or structure
    grade that is not recorded leaves a sub-horizon undecided. Up to
    0.9.444 the colours and the grade passed, and a sub-horizon lacking
    carbon or V was skipped. The A proeminente and A húmico follow the
    same rule for their colour, carbon and V.
  - B nítico: a structure type, a structure grade or a cerosidade grade
    that is not recorded is undecided. Until now the type failed and the
    grades passed.
  - The Organossolos Fíbricos, Hêmicos and Sápricos are undecided where
    an H or O layer has neither the fibre content nor the von Post
    index.
- **The four exclusions of the Neossolos step are three-valued**: glei,
  plíntico, vértico, and A chernozêmico with carbonático or cálcico.
- **Where the names change.** 37 complete profiles change order:
  - 18 Chernossolos, now Cambissolos or Luvissolos, because their dry
    value is not recorded (R7 (a)). 15 of them carried a Chernossolos
    label.
  - 12 Planossolos, now Argissolos or Gleissolos, because the
    distinctness of their transition is not recorded. 8 of them carried
    a Planossolos label.
  - 3 Nitossolos, 3 Neossolos and 1 Argissolo.
- **Canonical profiles.**
  - The canonical Nitossolo now records the grade of its cerosidade
    (moderate and strong), which item (c) of the B nítico asks for.
  - The Anthrosol no longer lists the Chernossolos among its candidate
    orders, since its CaCO3 is not determined.

## soilKey 0.9.444

The first change of the SiBCS 2018 audit (decision G1, Hugo,
2026-11-27): undecided tests are now read at every level of the SiBCS
key, as they are in the USDA key and the FAO legends. On the 4,674
complete BDsolos profiles with a readable label, order agreement goes
from 2,998 to 2,980 and subordem agreement from 1,105 to 1,104. Grade A
falls from 4,595 to 150: almost every name was reached past an undecided
test.

- **Undecided tests are listed and lower the grade.**
  [`classify_sibcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs.md)
  lists every class tested before the assigned one whose result is
  undecided, at the order, subordem, grande grupo and subgrupo levels,
  in `$ambiguities` with its `level`. `$missing_data` collects what was
  missing at every level. A name reached past such a test gets grade C
  at most, with a warning. Up to 0.9.443 only the order level was read,
  and the grade came from the provenance of the data alone.
- **No class is reached by elimination unless the text makes it a
  residual.**
  - A class is assigned only when its test passes. The engine used to
    fall back to the last class of the list, so five profiles that
    failed every order became Argissolos with their own test FALSE.
  - When no order passes, the name lists the undecided orders as the
    candidates: “\[Ordem indeterminada no SiBCS: …, ou não
    classificado\]”. It is “\[Não classificado no SiBCS\]” when every
    order fails, and `rsg_or_order` is `NA`.
  - The Tb great groups of the Cambissolos, Gleissolos and Neossolos
    Flúvicos now test Tb, not “anything left after Ta” (15 classes).
  - The Planossolos Háplicos Eutróficos, the Plintossolos Argilúvicos
    and Háplicos Eutróficos, and the Plintossolos Pétricos
    Concrecionários now test their own criteria (pp. 253, 262-263)
    instead of a default.
  - 32 complete profiles now stop at the subordem.
- **The Neossolos, Luvissolos and Chernossolos steps are three-valued**
  (audit C4, C15, C16). An undecided B leaves the Neossolos step
  undecided; Ta and V undecided leave the Luvissolos step undecided; the
  three paths of the Chernossolos step are evaluated in three values.
  515 complete profiles leave the Neossolos for a list of candidates.
  Only 15 of them carry a Neossolos label; most are profiles with a
  described B (B1, B21, Bt) whose B tests all failed or could not be
  decided, 204 of them labelled Argissolos and 107 Latossolos.
- **B latossólico.** It is undecided only where the B layers that lack
  the CEC or the clay could make its 50 cm. Up to 0.9.443 a CEC missing
  in any layer, an A or a C included, left it undecided in a profile
  described with no B at all.
- **B espódico** (audit A15). It is undecided for lack of oxalate only
  where a B layer has the colours of item (b) (p. 65). Items (b)(1) and
  (b)(2) are field observations, absent when not recorded. Up to 0.9.443
  the WRB spodic test asked for oxalate on every profile.
- **Horizonte vértico** (reading R10 (a)). The cracks are not asked
  where slickensides or wedge-shaped units are recorded. A COLE that is
  not recorded no longer leaves the horizon undecided, since the text
  uses it only for soils without apparent cracks. The horizon is
  undecided only where a layer with those features has no clay content
  recorded. Up to 0.9.443 it was undecided on 4,649 complete profiles.
  The canonical Vertisol has cracks of 0.5 to 0.8 cm recorded, under the
  1 cm of p. 73, so it has no horizonte vértico in this system.
- **Canonical profiles.** 39 of the 44 go from grade A to C. Two change
  name: the Anthrosol and the Vertisol, both Neossolos Regolíticos up to
  0.9.443, now list their candidate orders (Neossolos, Espodossolos, and
  Chernossolos for the Anthrosol). In each, a B with the colours of item
  2.  has no oxalate, and in the Anthrosol the CaCO3 is not recorded.
- **[`benchmark_bdsolos()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_bdsolos.md)**
  scores a SiBCS result with no order as a prediction of its own,
  `<undecided>`, which never agrees. A profile left undecided stays in
  `n_compared` instead of leaving the denominator.

## soilKey 0.9.443

A benchmark of the USDA key on the KSSL/NASIS pedons joins
`inst/benchmarks/kssl_key_ceiling/`: the scripts, a README and the
summary tables of a run on 26,726 pedons of the conterminous USA. No
package code changes.

- **Eleven information scenarios.** From KSSL lab data alone (35.9 % of
  the orders right) through NASIS morphology and designation inference
  (56.5 %) to moisture and temperature regimes from PRISM climate (60.0
  % with Hargreaves PET) or read off the record (61.3 %, an oracle upper
  bound). The no-information rate is 27.6 %.
- **The properties SOLUS100 maps.** Fed only clay, silt, sand, organic
  C, pH, CEC, ECEC, CaCO3, gypsum, EC, SAR, bulk density and coarse
  fragments (the pedon’s own lab values, so a perfect map) plus the
  climate regimes, the key gets 9.9 % of the orders right, at the
  profile’s horizons or at the SOLUS depth slices alike. 82 % of the
  pedons leave their true order undecided: base saturation, colour,
  structure, clay films, exchangeable Na and oxalate extracts are not
  mapped. Adding the horizon designations brings it to 31.3 %.
- Every wrong order is traced to pre-emption by an earlier order, failed
  criteria or missing data, with the attributes that block each order
  (`05_diagnose.R`).

## soilKey 0.9.442

The KSSL GeoPackage loader
([`load_kssl_pedons_gpkg()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_kssl_pedons_gpkg.md),
and through it
[`load_kssl_pedons_with_nasis()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_kssl_pedons_with_nasis.md))
reads lab fields that USDA tests already used but the loader never
filled. A benchmark of the USDA key on 26,726 KSSL pedons in CONUS found
them missing: the Ultisols recall rose from 38 % to about 57 % once they
were read.

- **Salinity and gypsum.** `electrical_conductivity_satx` goes to
  `ec_dS_m`, `corrected_gypsum_lt_2_mm` to `caso4_pct` and
  `gypsum_lt_20_mm` to `gypsum_lt20mm_pct` (salic and gypsic horizons,
  gypseous substitutes).
- **The exchange complex at pH 8.2.** `sum_of_cations_cec_pH_8_2` goes
  to `cec_ph82_cmol` and `acidity_bacl2_tea_ph_8_2` to
  `extractable_acidity_ph82_cmol`, so the base saturation by sum of
  cations of the Ultisols and Alfisols is read as the key gives it, not
  from the NH4OAc stand-in.
- **NH4OAc base saturation where KSSL leaves it blank.** With the four
  bases and the CEC at pH 7 measured, `bs_pct` is their ratio, capped at
  100 % (the lab’s own calculation). In a calcareous layer (CaCO3 \> 0)
  with no bases, `bs_pct` is 100 %, the convention KSSL follows in about
  90 % of the calcareous layers that do carry a base saturation. These
  cells are recorded as `inferred_prior` in the provenance, with the
  reason.
- The horizon assembly moved to the internal `.kssl_lab_horizons()`,
  which the tests read directly (`test-v09442-kssl-lab-fields.R`).

## soilKey 0.9.441

Three follow-ups of the audit of the FAO-Unesco legends: the ISIS reader
keeps ISRIC’s FAO-Unesco names, a result with no major soil group
follows decision G1 on the evidence grade, and a test with alternative
routes lists only what its undecided routes need.

- **ISRIC’s FAO-Unesco names from
  [`read_isis()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_isis.md).**
  The ISIS query now asks for `faoClassifications`, and
  [`isis_profile_to_pedon()`](https://hugomachadorodrigues.github.io/soilKey/reference/isis_profile_to_pedon.md)
  keeps the labels as ISIS writes them: the Legend of 1974 (publication
  year 1974) in `site$reference_fao74`, the Revised Legend (which ISIS
  stores under 1997, the year of ISRIC’s reprint) in
  `site$reference_fao88`. Up to 0.9.440 the PedonRecords carried ISRIC’s
  WRB and USDA names but not its FAO names, so the FAO benchmark had to
  query ISIS itself. The benchmark script (`inst/benchmarks/fao_isis.R`)
  takes the PedonRecords:
  `fao_isis_benchmark(pedons = read_isis(all = TRUE))`, with exported
  functions only. On the 974 profiles of the cache it gives exactly the
  tables of the raw cache (records, scores, status, phases, confusion),
  and so does a live `read_isis(all = TRUE)` of 2026-11-26; the records
  of the cache are now listed in the order of their year in both runs
  (ISIS gives the two labels of a profile in either order). The
  descriptions of both attributes in `inst/schemas/site-attributes.yaml`
  and `inst/ATTRIBUTES.md` say who writes them. No key reads them.
- **The grade of a result with no major soil group** (G1, option a).
  When no gate of either key passes and some are left undecided, the
  result names the candidates (“\[Undecided in …: …, or not
  classified\]”) and now has evidence grade C at most, with a warning:
  the soil keys to one of them or is not classified, and the data do not
  decide which, as a name reached past an undecided test holds only if
  the test fails (`.fao_grade()`). Up to 0.9.440 it kept the grade of
  the data (A), as the canonical Durisol in 1988 did. When every gate
  failed (“\[Not classified …\]”), every gate was decided on the data
  and the grade of the data stands, as it does for a USDA or WRB name
  reached with no test left undecided (soilKey’s reading, recorded in
  both readings files).
- **The missing data of a test with alternative routes.** A test that
  passes by one of several routes and stays undecided listed the
  attributes of every route, including routes that had already passed or
  failed: the Ferric Acrisols of the canonical Luvisol with a base
  saturation of 35 % in its Bt (1974) stayed undecided only for the
  NH4Cl CEC, and listed the mottle attributes of a mottle route that had
  failed. A new helper, `.fao_route_missing()`, keeps the attributes of
  a route only where that route is itself undecided in a layer where the
  test is. It is used by the ferric properties, the amorphous complex,
  the hydromorphic properties and the high salinity of 1974, and by the
  geric, gleyic, stagnic and salic properties of 1988 (the salic
  properties now ask for the pH only where the EC leaves the second
  route open). No result changes, only the lists in `$missing_data` and
  `$ambiguities`. No other system uses these tests.
- **ISIS reference profiles** (`inst/benchmarks/fao_isis.R`): agreement,
  classes, provisional and stand-in counts and phases are unchanged
  against 0.9.440 (1988 groupings 241 of 706, units 158; 1974 groupings
  339 of 796, units 203; firm, provisional and stand-in counts as in
  0.9.440). The fall-throughs with candidates left undecided, 125 labels
  of 1974 and 217 of 1988, go from grade A to C; the 9 labels of 1974
  that are not classified keep grade A. The benchmark reads neither the
  grade nor the missing data, so its tables do not change.
- **Canonical fixtures**: no name changes. Seven FAO results with no
  group and candidates left undecided go from grade A to C (the Durisol,
  the Fluvisol and the Planossolo in both editions, the Technosol in
  1974); the missing data of 1974 lose the mottle attributes of the
  ferric properties (Acrisol, Alisol, Argissolo, Lixisol, Nitisol,
  Nitossolo, Planossolo) and those of 1988 the pH of the salic
  properties where the EC alone is missing (36 canonicals), and the
  mottle colours of the stagnic properties of the Stagnic Phaeozems
  where the reduction alone is undecided (the Chernozem and the
  Chernossolo). No attribute is added anywhere. The USDA, WRB and SiBCS
  results of the 44 canonicals are unchanged (name, grade, missing data,
  ambiguities, warnings).
- Tests: `test-v09441-fao-followups.R`. `test-v09435-fao-grade.R`: the
  canonical Durisol of 1974, a fall-through with candidates, now has
  grade C (it asserted A).

## soilKey 0.9.440

The units, the readings text and the crosswalk of the Revised Legend
(1988) take the readings Hugo decided, option (a) of R10 and R17 (FAO
audit, 2026-11-24), with the defects D3 to D5 fixed as the text reads
them, and Hugo’s decision of 2026-11-25 on carbonate recorded only in a
form that is not soft: the last of the six PRs of the audit.

- **Cambic Podzols: a thin or a discontinuous albic E** (p. 81; ch. VI
  p. 56; D2, R10 (a)). The key says thin and discontinuous; ch. VI says
  thin or discontinuous and gives the Haplic Podzols as the complement,
  a continuous albic E thicker than 2 cm. soilKey reads “or”, the key’s
  “and” a slip (`podzol_cambic_fao88()`, the evidence now
  `albic_thin_or_discontinuous`; the note of PZb in
  `inst/rules/fao1988/units/pz_podzols.yaml`). The near miss of
  `make_fao_example("PZb")` (an albic E 3 cm thick and broken) keyed PZb
  under this reading, so it is now an E 3 cm thick and continuous
  (`boundary_topography` smooth), and misses again.
- **The deleted Solodic Planosols and Placic Podzols in the crosswalk**
  (pp. 123-124; D6, R17 (a)). Appendix 4 prints them as deleted, with no
  target. Their rows stay deleted and now carry soilKey’s alternatives
  in brackets, as the Plinthic Gleysols, the Plinthic Luvisols and the
  units of the Xerosols do (`also`, `also_when` in
  `inst/rules/fao1988/crosswalk.yaml`): Ws to the Solonetz where the B
  is natric, else to the Planosols with a sodic phase; Pp to the Podzols
  with a placic phase. The edition line of a 1974 result in Ws or Pp
  shows them (“\[or SN Solonetz: a natric B; PL Planosols: a sodic
  phase\]”), and a 1988 result that stops at SN, PL or PZ names the
  deleted unit among its 1974 classes. The conditions have their
  Portuguese (`inst/i18n/fao_crosswalk_pt.yaml`). Display only: the
  crosswalk never classifies (Q8).
- **The text of three readings and notes**, no code change: the comment
  of `clay_increase_or_lamellae_fao88()` gives the 3 points of p. 80 (it
  said 10; D3); the reading of the rubbed colours (Q24) says the Chromic
  units read the rubbed colour, the moist colour standing in, as
  pp. 88-89 print and the code reads them (it said the moist colour,
  against the reading of the colours of the Rhodic, Xanthic and Chromic
  units; D4; in both readings files); the crosswalk note and the reading
  of Gc to GLk cite p. 79 for the calcic horizon of the key and ch. VI
  p. 44 for the “calcic or gypsic” of the definition (D5).
- **Carbonate recorded only in a form that is not soft** (74 p. 31;
  p. 40; Hugo, 2026-11-25; amends R13 and R14 of 0.9.439). Secondary
  carbonate recorded only as hard concretions or nodules, or as
  crystals, is no soft powdery lime: absent, flagged
  `secondary_carbonate_form_not_soft`, where R13 left it undecided
  (`.f88_spl_v()`, both editions). A field observation recorded as
  something else is not soft powdery lime. Secondary carbonate of 5 % or
  more with no form at all stays undecided (R13). The form is carried in
  a new horizon column, `carbonate_form_not_soft` (“hard”, “crystals”),
  that only this test reads: `secondary_carbonates_form` is read by
  USDA, CST, CPCS, HSCS and KIDPR tests that would change with it. The
  ISIS reader sets it where every calcareous inclusion of a layer is
  recorded hard (`concretionsMineralHardness` H) or as crystals
  (`inclusionsType` T), flagged in the provenance; hardness B (both), or
  no hardness and no crystal type, leaves it unset.
  `inst/ATTRIBUTES.md`, `inst/schemas/horizon-attributes.yaml` and
  `inst/schemas/pedon-schema.json` document the column.
- The readings are recorded in `inst/rules/fao1988/readings.yaml` (R10
  and R17; version 0.9.440) and the decision of 2026-11-25 in both
  readings files. R18 (ISRIC’s phase-like subunits kept apart and
  unscored) is the reading of the labels since 0.9.392 and needs no
  code.
- **ISIS reference profiles** (`inst/benchmarks/fao_isis.R`): R10, R17
  and D3 to D5 change nothing (R10 moves no ISIS profile; the crosswalk
  is not read). The decision of 2026-11-25 sets
  `carbonate_form_not_soft` on 70 layers of 35 profiles (34 layers of 19
  profiles with 5 % or more) and moves 4 labels, none in class or
  agreement: ZW006 (VRk, 1988) and ID025 (VRe) lose VRk as an undecided
  unit before VRe, and CU011 (1974) Bk before Be, so the three names
  become firm; KE052 (1988, fall-through) loses CL from its candidates.
  Firm units 1988 234 to 236 (agree 94 to 95), 1974 274 to 275 (107 to
  108). At the end of the audit: 1988 groupings 241 of 706 (34.1 %; 227
  in 0.9.434), units 158 (146), fall-throughs 217 (229), firm groupings
  345 (193 agree) and firm units 236 (95); 1974 groupings 339 of 796
  (42.6 %; 320), units 203 (174), fall-throughs 134 (135), firm
  groupings 334 (184) and firm units 275 (108). Phases unchanged.
- **Canonical fixtures, examples and near misses**: no name, grade or
  phase changes in either edition (44 canonicals, 310 examples, 193 near
  misses); every example keys to itself and every near miss elsewhere.
- Tests: `test-v09440-fao88-units.R`. `test-v09385-fao88-units.R`: the
  comment of the PZb near miss follows R10 (its assertions stand).
  `test-v09439-fao-readers.R`: a hard calcareous inclusion of 5 % or
  more is now absent soft powdery lime (was undecided under R13); an
  inclusion with no hardness keeps R13.

## soilKey 0.9.439

The readers shared by both FAO-Unesco legends and the ISIS reader take
the readings Hugo decided, option (a) of R12, R13, R14 and R16 (FAO
audit, 2026-11-24), with the defects E4 and E7 of the ISIS reader fixed:
the fifth of the six PRs of the audit.

- **Exchangeable bases as a lower bound of the NH4Cl CEC and the ECEC**
  (74 pp. 28, 47; p. 31 item 3; E6, R12 (a)). Where neither the NH4Cl
  CEC nor the ECEC (nor, in 1988, the KCl acidity or Al) is recorded,
  the sum of the bases is a lower bound of it, read as the EC 1:2.5 is
  read: only where it already settles the test, so the test fails,
  flagged `bases_lower_bound_of_nh4cl_cec` or
  `bases_lower_bound_of_ecec`; below the limit the layer stays undecided
  (`.fao_bases_bound()`, `.fao_cec_clay(bound =)`,
  `.fao_ecec_clay(bound =)`, `.f74_nh4cl()`). It serves the ferralic and
  ferric properties of 1974 (below 24), the Acric Ferralsols (1.5 or
  less) and the ECEC route of the ferralic B of 1988 (12 or less). The
  oxic B of 1974 and the geric properties of 1988 keep their reading.
  [`make_retisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_retisol_canonical.md)
  becomes Eutric Nitosols in 1974 (grade A; was Albic Luvisols, C, past
  an undecided N): the bases rule out the ferric properties of its
  argillic B.
- **Secondary carbonate recorded without its form** (74 p. 31; p. 40;
  E5, R13 (a)). 5 % or more of secondary carbonate with no form, no
  coatings and no soft nodules recorded leaves the soft nodules of the
  soft powdery lime undecided, flagged
  `secondary_carbonate_without_form` (was absent; `.f88_spl_v()`, shared
  by the 1974 reader). In 1988 the Chernozem canonical gains CH and the
  Kastanozem canonical CL as undecided groupings before their names
  (Haplic Phaeozems, Eutric Cambisols), both grade C as before (G1).
- **Soft calcareous inclusions in the ISIS reader** (E4, R14 (a)). A
  calcareous inclusion recorded soft and not a crystal, or a soft
  segregation with no hardness recorded, is read as soft nodules of lime
  at the middle of its abundance class (`carbonate_soft_pct`), flagged
  in the provenance; each inclusion reads its own type and hardness
  (`inclusionsType2` is now read). Up to 0.9.438 every calcareous
  inclusion was secondary carbonate with no form, so the soft powdery
  lime read them as absent. Other calcareous inclusions fall under R13.
- **Duplicate rows in the ISIS reader** (E7). A named row with no data
  at exactly the depths of one unnamed row with data gives that row its
  designation and is dropped, with a note (`.isis_guard_layers()`). Only
  FR009 in the cache (5 pairs).
- **The cerrado phase from the ISIS text** (74 p. 7; B5, R16 (a)). Where
  `landuseRemarks` or `vegetationClassification` names cerrado, the
  site’s vegetation is `"cerrado"`, the field the phase reads
  (`.isis_cerrado()`; both fields are now in the ISIS query). The stony
  1974. and anthraquic (1988) phases stay absent.
- The readings are recorded in `inst/rules/fao1974/readings.yaml` and
  `inst/rules/fao1988/readings.yaml` (version 0.9.439).
- **ISIS reference profiles** (`inst/benchmarks/fao_isis.R`): 76 labels
  change (R12 46, R14 19, R13 9, R12 with R13 1, E7 1). 1988 groupings
  237 to 241 of 706 (BW001 to LVx, KE028 LVx to LXh, KE065 to SNh, PE025
  PHc to CHh), units 155 to 158 (BW001, KE028, AU039 VRe to VRk),
  fall-throughs 221 to 217. 1974 groupings 339 (BW001 and IN006 Lc to Ne
  gained; DE001 and RO006 Lo to Ne lost), units 202 to 203,
  fall-throughs 135 to 134 (FR009 to Lg, E7), provisional units 332 to
  297 and firm units 244 to 274 (R12: the Ferric, Acric and Ferralic
  units no longer undecided). R14 also moves NA008, NA002 and AU023 to
  Lk and CU008 Hh to Kk in 1974, TR007 to VRk, NA002 to LVk, US014 to
  SNk and BJ003, CN009 to CLh in 1988; R13 leaves 9 labels provisional.
  Cerrado phase present on 4 of the 7 labelled profiles (BR015, BR024,
  BR025, BR026), none unlabelled; other phases unchanged.
- **Canonical fixtures, examples and near misses**: in 1974 the Retisol
  becomes Eutric Nitosols (above), the Luvisol stays Orthic Luvisols
  with grade C to A (units:Lf decided), and the Cambisol, Cambissolo and
  Vertisol lose units:Bf from their undecided list (still Eutric
  Cambisols, C past Z); in 1988 the Chernozem, Chernossolo (CH) and
  Kastanozem (CL) gain an undecided grouping. No example or near miss
  changes.
- Tests: `test-v09439-fao-readers.R`. `test-v09435-fao-grade.R`: the
  1974 case of an undecided unit before the name reads the Podzol
  canonical, since the Luvisol one is now firm (R12).

## soilKey 0.9.438

The diagnostics and key of the Revised Legend (1988) follow the text
where the audit of the FAO legends found them off (C4, C5) and take the
readings Hugo decided, option (a) of R6 to R9, R11 and R15 (FAO audit,
2026-11-24), the fourth of its six PRs; the 1988 key-level predicates
carry their stand-ins (the G1 gap of 1988).

- **Depth windows over overlapping layers** (pp. 25-42, 75-89; C4). The
  tests read layer by layer over a window (“throughout”, “in some part”,
  “within X cm”) read a window the union of its layers fills, overlaps
  counted once (`.fao_window()$filled`, `.fao_in_window()`,
  `.fao_within()`, and the “within X cm” of
  `continuous_hard_rock_fao88()`). Only a thickness-weighted mean over
  overlapping layers stays undecided, as the reading of 2026-11-09 says
  (`.fao_weighted()`). Up to 0.9.437 every such test was undecided when
  layers overlapped, even when every layer passed (NA004: 100 % base
  saturation in every layer, Phaeozems undecided). The readers are
  shared, so the Legend of 1974 reads the same (see the benchmark
  below).
- **Sandy loam or finer** (pp. 28-31, 78, 80; C5, R15 (a)). Laboratory
  clay and silt first; where they leave a layer undecided, the field
  texture class (`texture_class_usda`), as soilKey’s USDA key reads it,
  flagged `texture_from_field_class` (`.fao_sandy_loam_or_finer()`,
  `.fao_coarser_than_sandy_loam()`; the argic, cambic and ferralic B,
  the Arenosols and Gleysols gates, the Cumulic units). The oxic B of
  1974, the only 1974 reader of it, keeps the laboratory data
  (`field_class = FALSE`): no 1974 change.
- **Soft powdery lime** (pp. 40, 84, 86; C2, R6 (a)). A field feature:
  none below the deepest layer described (`soft_powdery_lime_fao88()`,
  `.fao_within(field = TRUE)`), flagged `absent_below_the_description`,
  as plinthite is read. No class changes; CL, CH and KS are undecided
  less often.
- **Plinthite in the Gleysols gate** (pp. 39, 78; C3, R7 (a)). The same
  field-feature reading as the Plinthosols gate
  (`plinthite_fao88(field = TRUE)`, `key.yaml`): CI005 and CN002 CMg to
  GLe.
- **Argic B across a lithological discontinuity** (p. 28, items 3 and 6;
  C6, R8 (a)). A layer with clay skins (as the argic B reads them) is
  compared across the discontinuity (`.fao_clay_increase(skins =)`,
  `.f88_argic_core()`), flagged
  `clay_increase_across_discontinuity_with_clay_skins`; without them the
  pair stays undecided and item 6 fails the B, as before. The 1974
  argillic B keeps every such pair undecided.
- **The colour route for a mottled E** (pp. 37, 82; C7, R9 (a)). An E
  with mottles of higher chroma in a matrix of moist value 4 or more and
  chroma 2 or less takes the colour route for reduction in the stagnic
  properties, flagged `reduction_from_colour_pattern_mottled_e`
  (`.f88_stagnic_v()`); a plainly bleached E stays excluded.
  [`make_planosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_planosol_canonical.md)
  becomes Eutric Planosols (was Stagnic Luvisols); UY001 to PLe.
- **Boundaries not recorded at the Nitisols gate** (p. 86; E8, R11 (a)).
  Undecided, needing `boundary_distinctness` (`nitisols_gate_fao88()`);
  the abrupt textural change, argic item 6 and the Planosols gate keep
  `.fao_boundary_sharp()` (absent). CA006, DE019 and ES012 gain NT as a
  candidate;
  [`make_nitisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_nitisol_canonical.md)
  stays Haplic Alisols, now grade C past an undecided NT.
- **Stand-ins of the 1988 key-level predicates** (G1 (a)).
  `.f88_key_result(stand_in =)` as `.f74_key_result()`:
  `only_horizons_fao88()` and `upper_b_fao88()` carry the stand-ins of
  the spodic B they read (found absent or present), the Anthrosols gate
  that of the fimic A, the Podzol units that of the spodic B. NL032,
  NL033, NL034, FI004, PE001 and the Podzol canonicals were already
  grade C through `spodic_b_fao88()` (0.9.435).
- The readings are recorded in `inst/rules/fao1988/readings.yaml`
  (version 0.9.438).
- **ISIS reference profiles** (`inst/benchmarks/fao_isis.R`): 1988
  groupings 227 to 237 of 706 (32.2 % to 33.6 %; 11 gained, CN002 lost),
  units 146 to 155, fall-throughs 229 to 221; provisional groupings 154
  to 131, stand-in groupings 5 to 15 (G1). 19 labels of 1988 change
  class: C4 NA004 to PHh, ML006 RGe to ARh, FR004 CMv to VRe, NI011 LVx
  to PHl; C5 PE002 RGe to ACh; R7 CI005 and CN002 CMg to GLe; R8 CN030
  to CMo, CN034 to CMe, FR006 to LVh, IT010 to CMx, NG008 to ACp, IT011
  to CMv, BR029 to ACh (all fall-throughs before), AU029 LXa to ACh; R9
  UY001 LVj to PLe, MZ008 SNh to SNj, KE019 ALh to ALj, US019 LVa to
  LVj. R6 changes no class (59 labels lose an undecided CL, CH, KS or
  Calcic unit; CL 107 to 69 fall-through candidates); C4 takes PT out of
  the candidates (34 to 15), C5 AR (91 to 25). 1974 (C4 only, the shared
  readers): groupings 338 to 339 and units 201 to 202 (FR004 Hh to Vc),
  CN040 Lo to Ne, ES011 undecided to not classified, provisional
  groupings 236 to 232. Phases unchanged in both editions.
- **Canonical fixtures, the 1988 examples and near misses**: in 1988 the
  Planosol becomes Eutric Planosols (grade A; was Stagnic Luvisols, C,
  past an undecided PL) and the Nitisol stays Haplic Alisols, grade A to
  C (NT undecided). Nothing else changes: the 1974 names, grades and
  phases of the 44 canonicals, and the 1988 examples and near misses.
- Tests: `test-v09438-fao88-key.R`. `test-v09382-fao88-horizons.R` (the
  argic B across a discontinuity with clay skins now passes; without
  them item 6 fails it) and `test-v09435-fao-grade.R` (the Planosol
  canonical is Eutric Planosols in 1988) follow R8 and R9.

## soilKey 0.9.437

The units and phases of the Legend of 1974 take three readings Hugo
decided, option (a) of R1, R4 and R5 with the defect B3 (FAO audit,
2026-11-24), the third of its six PRs. The petroferric phase of the
Revised Legend (1988) follows too: its text (p. 68) says what the 1974
text says, and the two editions share the reader.

- **Unit gates read the B the group gate accepted** (74 pp. 32, 47-53;
  R1 (a)). The units that read the B of their group (Fh, Fa, Fr, Fx; Dd;
  Nh, Nd; Lc; Bd, Bc, Bf; Ph, Pf; the upper B of Ah) take the oxic,
  argillic, cambic or spodic B the group gate accepted (`.f74_gate_b()`,
  argument `gate_b: true` in `inst/rules/fao1974/units/`): the upper
  unit the 1974 reader decided or, when a USDA or WRB reader stood in,
  the layers the stand-in accepted; the ferralic properties of the
  Cambisols and the high organic matter of the Acrisols read the same B.
  The answer on that B stands, and the stand-ins it rests on travel with
  the unit (grade C, as 0.9.435 grades a stand-in). Up to 0.9.436 a B
  the group took from a stand-in was undecided again at the unit, and
  the soil fell to the residual unit (Fo, Be, Lo, Ao). The gate of the
  Acrisols still reads the 1974 B, so no group changes.
- **Luvic units with a calcic or gypsic horizon above the B** (74 pp.
  35-36, 49-51; R4 (a)). In Cl, Kl, Xl and Yl the calcic or gypsic
  horizon may only underlie the argillic B (`luvic_b_fao74()`): one
  starting above it sends the soil on to the Calcic or Gypsic unit; one
  undecided there leaves the Luvic unit undecided (KE063 Luvic to Calcic
  Yermosol).
- **Petroferric phase** (74 p. 6, p. 68; B3, R5 (a)). The indurated
  layer with little or no organic matter: a layer recorded weaker than
  strongly cemented, a layer of the spodic B, a thin iron (placic) pan
  and a layer designated with h are no longer petroferric
  (`.f88ph_petroferric()`, both editions). No organic carbon limit (the
  text gives none).
- The readings are recorded in `inst/rules/fao1974/readings.yaml` (R1,
  R4, R5; version 0.9.437) and the petroferric one in
  `inst/rules/fao1988/readings.yaml`; the `reads` of the petroferric
  phase in both `phases.yaml`.
- **ISIS reference profiles** (`inst/benchmarks/fao_isis.R`): 1974 units
  183 to 201 of 796 (24 gained, 6 lost: ZW008, CR009, MY001, CO002,
  ID044, ID004, Orthic Ferralsols of the labels now Humic or Xanthic);
  63 labels change unit (61 by R1 on a stand-in B, PL013 by R1 on a
  decided B below an undecided one, KE063 by R4); groupings unchanged
  (338); 1988 groupings and units unchanged. Petroferric phase present
  on 27 to 10 profiles in 1974 and 24 to 10 in 1988; the two labelled
  ones found (BF001, ML007 in 1974; ML007, NG027 in 1988) stay found;
  all those dropped are unlabelled.
- **Canonical fixtures and the 1974 examples and near misses**: no
  change (names, grades, phases).
- Tests: `test-v09437-fao74-units.R`. `test-v09386-fao88-phases.R`: a
  Bsm (a cemented spodic B) is no longer petroferric; the designation
  path is tested on a Bvm.

## soilKey 0.9.436

The diagnostics of the Legend of 1974 follow the text where the audit of
the FAO legends found them off (A2 to A6) and take two readings Hugo
decided, option (a) of R2 and R3 (FAO audit, 2026-11-24), the second of
its six PRs. The Revised Legend (1988) does not change: the two readers
shared with it (histic H, calcic horizon) branch on the edition.

- **Oxic B** (74 p. 27; A2). Its thickness (30 cm) and its mostly
  gradual or diffuse internal boundaries are not monotone: a run of
  candidate layers that passes alone may fail with the layer below it
  across a clear boundary. Every contiguous sub-run is now tested
  (`.f74_subrun_units()`), one unit per run, the uppermost first. Up to
  0.9.435 only the whole run was tested (KE029’s BAoc 13-98 cm failed
  with the Boc below it).
- **Histic H** (74 pp. 21, 24; A3). The thin surface layer and the
  plough layer paths read the layers of the H horizon (saturated), not
  every organic layer: a well-drained forest floor (O) is no histic H,
  so no hydromorphic property and no Gleysol. A plough layer designated
  O that is not read as an H does not count.
- **Calcic horizon** (74 p. 27; A4). 5 % more CaCO3 equivalent than the
  C horizon (the first layer designated C below; with none, the layer
  right below, flagged `no_c_horizon_layer_below_compared`), as the
  gypsic horizon of 1974 reads it. The rule of 1988 (than a deeper
  horizon) was used.
- **Stand-ins of the 1974 horizons** (reading 35, “a decided 1974 answer
  is never replaced”; A5). A USDA or WRB stand-in that passes now keeps
  only its layers inside the units the 1974 reader left undecided; a
  layer the 1974 reader decided is not that horizon stays so. The answer
  no longer changes with the depth asked (RO002 had a calcic horizon
  within 125 cm but none within 90 cm).
- **Hydromorphic properties, items 3 and 4** (74 pp. 29-30; A6). The hue
  and the colour tests are not read on H and O layers (designated so, or
  organic by p. 21); the histic H has its own item. GB009’s 2 cm litter
  of hue N no longer makes the soil hydromorphic.
- **Cambic B against an argillic B** (74 pp. 25, 26, 32; R2 (a)). In
  item 4, more clay, a stronger chroma or a redder hue than a layer
  below that belongs to an argillic or natric B is no evidence of
  alteration; the removal of carbonates and the colours of reduction
  still count. Only a layer decided outside them is a reference: a layer
  of an undecided one is not either, since an undecided comparison would
  leave the cambic B to its WRB stand-in (IT002 stayed a Cambisol that
  way). A BA over a Bt no longer makes the soil a Cambisol (KE016 Ferric
  Luvisol, IT015, US011, TH012).
- **Hydromorphic colours on a dark A** (74 p. 30; R3 (a)). Branch 4.5
  (other soils) does not read a layer designated A of moist value below
  3.5, as branches 4.3 and 4.4 read the colours below such an A: a
  humus-dark A with a few mottles no longer makes Humic Andosols or a
  Humic Cambisol Gleysols (RW001, CR012, ZA012).
- The readings of A3, R2 and R3 (with A6) are recorded in
  `inst/rules/fao1974/readings.yaml` (version 0.9.436).
- **ISIS reference profiles** (`inst/benchmarks/fao_isis.R`): 1974
  grouping agreement 320 to 338 of 796 (40.2 % to 42.5 %; 21 gained, 3
  lost: IT010, IT012 and RO010, Cambisols of the labels), units 174 to
  183 (10 gained, IT012 lost); 52 labels change. Fall-throughs 128 to
  127, not classified 7 to 8 (ID027, a Humic Andosol whose litter was
  its histic H). 1988 unchanged.
- **Canonical fixtures and the 1974 examples and near misses**: no
  change (names, units, provisional tests and grades).
- Tests: `test-v09436-fao74-diagnostics.R`.
  `test-v09387-fao74-horizons.R` (an oxic B over an abrupt boundary now
  passes on its upper 30 cm; a stand-in passing only outside the
  undecided Bt is not taken) and `test-v09389-fao74-key.R` (the cambic B
  above an argillic B is now altered against a Bw, not against the Bt)
  follow A2, A5 and R2.

## soilKey 0.9.435

The evidence grade and the ambiguities of the FAO-Unesco legends (1974
and 1988) follow the rule of the USDA key (0.9.415): Hugo’s decision G1
(a) of the audit of the FAO legends (2026-11-24), the first of its six
PRs. No name changes.

- **Undecided tests are recorded at both levels.** Every major soil
  group
  1974. or grouping (1988) and every soil unit tested before the one
        assigned whose result is NA is now in `$ambiguities`, with its
        `level` (`"major_groups"` or `"units"`). Up to 0.9.434 only the
        groupings were read, and only those with a missing attribute; an
        undecided unit reached `provisional_because` but never
        `$ambiguities`. A soil that no gate takes lists its candidates
        the same way.
- **A name reached past an undecided test has grade C.** It holds only
  if the undecided tests fail, so it is inferred by elimination: the
  evidence grade falls from A or B to C and a warning names the tests
  (it replaces the line “Provisional: n class(es) …” of the FAO
  results). Up to 0.9.434 the grade came from the provenance of the data
  alone, so every FAO result was A.
- **A name resting on a stand-in has grade C.** When a test the name
  rests on was decided by a USDA or WRB reader standing in for an FAO
  criterion the data leave undecided (`evidence$stand_in`,
  `evidence$lower_grade`), the grade is at most C and a warning names
  the reader, as the readings of both legends already said (“a lower
  grade”). A test the name rests on is a test of the assigned group or
  unit that decided it: each test of an `all_of` or `none_of` block, and
  of the alternatives of an `any_of` block only when every passing one
  rests on a stand-in.
- **The 1974 key keeps the stand-ins of the horizons it reads** (A1 of
  the audit). The key-level predicates wrote an empty `stand_in`
  whatever the horizon results held, so a gate decided through a
  stand-in was reported firm. `only_horizons_fao74()` (“no diagnostic
  horizons other than”), `mollic_chroma_fao74()`,
  `rendzinas_gate_fao74()`, `umbric_thickness_fao74()`,
  `nitosols_gate_fao74()`, `podzoluvisols_gate_fao74()`,
  `lime_by_texture_fao74()`, `aridic_lime_fao74()` and `thionic_fao74()`
  now carry the stand-ins of the results that decided them
  (`.f74_key_result(stand_in = )`).
- **ISIS reference profiles** (`inst/benchmarks/fao_isis.R`): every
  grouping and unit is identical to 0.9.434 in both editions. Of the 661
  profiles named in 1974, 414 now have grade C (361 reached past an
  undecided test, 53 more on a stand-in alone) and 247 keep A; of the
  477 named in 1988, 264 have grade C and 213 keep A. The labels whose
  grouping rests on a stand-in go from 129 to 174 in 1974 (5 in 1988).
  Fall-throughs keep their grade.
- **Canonical fixtures**: names unchanged; 31 of the 40 named in 1974
  and 25 of the 41 named in 1988 now carry grade C.
- Tests: `test-v09435-fao-grade.R`; `test-v09384-fao88-groupings.R` and
  `test-v09385-fao88-units.R` now expect the new warning and grade C
  where they expected the “Provisional” line.

## soilKey 0.9.434

The USDA family of organic soils (Histosols and Histels) follows the KST
13th edition (ch. 17, pp. 370-372): particle-size classes of the Terric
subgroups, mineralogy classes (ferrihumic; coprogenous, diatomaceous and
marly; the key of mineral soils for the Terric subgroups), reaction
classes (kalkic, euic, dysic) and the soil depth classes of Histosols
(micro, shallow), named in the order of p. 370 (USDA audit, wave 5,
fourth and last family PR; readings F16 to F18 of the author,
2026-11-23). New file `R/familia-usda-organic.R`; the families of
mineral soils do not change.

- **Particle size** (p. 370): only the Terric subgroups of Histosols and
  Histels, by weighted average over the control section of the mineral
  layer (its upper 30 cm or its part within the control section of
  Histosols and Histels, whichever is thicker): fragmental, “sandy or
  sandy-skeletal”, loamy-skeletal, clayey-skeletal, clayey, loamy. No
  strongly contrasting classes. The sandy textures, the coarse fragments
  and the clay from the 1500 kPa water are read as in the mineral key
  (F5, F7, F8, F11). Up to 0.9.433 the class was left out (“not keyed”).
- **Mineralogy** (pp. 371-372): key A to D. Ferrihumic for Histosols
  other than Folists, Sphagnofibrists and Sphagnic subgroups with
  ferrihumic soil material (bog iron, new horizon column
  `ferrihumic_material`) within the control section of Histosols; then
  coprogenous, diatomaceous or marly for other Histosols with 5 cm or
  more of that limnic material in the control section (the master L with
  the suffix co, di or ma, or a `layer_origin` naming it); then the key
  of mineral soils (pp. 364-366) over the particle-size control section
  for Terric Histels and Terric Histosols (F17); else no class.
- **Reaction** (p. 372): kalkic for Histosols that effervesce throughout
  the surface tier (effervescence read as for the calcareous class,
  F12); euic with pH (0.01 M CaCl2) 4.5 or more in one or more layers of
  organic soil material within the control section of Histosols; dysic
  otherwise. The recorded `ph_cacl2` is read, with the evidence noting
  that the KST asks for undried samples (F16). Up to 0.9.433 Histosols
  had no reaction class and Histels were “not used”.
- **Temperature** (p. 372): Histosols take the classes of mineral soils
  and Histels those of Gelisols, from the 0.9.433 code (unchanged).
- **Soil depth** (p. 372): Histosols, from the soil surface to a
  root-limiting layer (those of the particle-size control section
  without the fragipan) or a layer with a pumiceous, cindery or
  fragmental substitute class (fine earth under 10 percent of the
  volume): micro under 18 cm; shallow from 18 to under 50 cm, not in
  Folists; used in all subgroups, Lithic ones too. Histels keep the
  class of p. 369 (0.9.433). `.root_limiting_usda()` gains
  `fragipan = TRUE`.
- **Order of the terms** (p. 370): particle-size, mineralogy, reaction,
  temperature, depth. An undecided term caps the evidence grade at C
  (F20): the canonical Histosol is now “loamy Terric Cryohemists” with
  grade C under `include_family = TRUE` (reaction and mineralogy
  undecided: no pH in CaCl2, no effervescence and no mineralogical
  analysis recorded); without the family it is unchanged (grade A).
- **Tests**: new `test-v09434-family-organic.R`.
  `test-v09433-family-classes.R` no longer expects grade A for the
  canonical Histosol with the family, nor “not used” for the reaction of
  Histels.
- **Further readings** (F39 to F46, accepted by the author, 2026-11-24):
  - F39, ferrihumic in Wassists (p. 371): the key names Histosols except
    Folists, Sphagnofibrists and Sphagnic subgroups, so Wassists may
    take it, while the text above the key names Fibrists, Hemists and
    Saprists. The key is followed.
  - F40, ferrihumic soil material: read from the surveyor’s
    identification (`ferrihumic_material`); not recorded, absent. Its
    criteria (saturation, iron concretions with 10 percent free iron
    oxide, colour) are not assembled from other columns.
  - F41, limnic classes (p. 371): key B applies to every other Histosol
    (Folists too), not only to the Limnic subgroups of the heading; the
    5 cm is the summed thickness of each kind within the control
    section; a limnic layer whose kind is not recorded leaves the class
    undecided (the three kinds exhaust limnic materials).
  - F42, Terric mineralogy: organic soils have no substitute classes, so
    section B of the mineral key is not reached; the section follows the
    class of p. 370 (clayey and clayey-skeletal: D; others: E;
    fragmental skips the iron, gibbsite, magnesium and glauconite items
    of C).
  - F43, depth of Histosols (p. 372): “between 18 and 50 cm” read as 18
    to under 50 cm (as the “less than 50” of p. 369); the substitute
    classes read as a mineral layer with more than 90 percent coarse
    fragments and cohesive artifacts; no Lithic exclusion; the fragipan
    is not root-limiting.
  - F44, depth of Histels: the order of p. 370 says depth classes are
    used only with Histosols, but p. 372 gives Histels the depth classes
    of mineral soils (p. 369 names them). Histels keep “shallow”.
  - F45, the Terric mineral layer: the shallowest run of adjoining
    mineral layers that meets the Terric test of the taxon (Histosols:
    30 cm or more with its top in the control section, below the surface
    tier; Histels: 30 cm or more within 100 cm); the control section
    ends at its base; layers of unknown kind (organic or mineral) that
    could move its bounds leave the class undecided.
  - F46, dysic: needs the pH of every organic layer in the control
    section of Histosols; a part of that section with no layer described
    (no contact recorded and a description that ends above 130 or
    160 cm) leaves euic or dysic undecided, as F18 reads “in all parts”.

## soilKey 0.9.433

The USDA family names its cation-exchange activity, calcareous and
reaction, soil temperature and soil depth classes with the taxon gates
and control sections of the KST 13th edition (ch. 17, pp. 366-370), adds
the rupture-resistance (ortstein), coatings on sands and permanent
cracks classes, and enters the name as a level below the subgroup (USDA
audit, wave 5, third of four family PRs; readings F12 to F15, F18 and
F20 of the author, 2026-11-23). New file `R/familia-usda-classes.R`.

- **Cation-exchange activity** (pp. 366-367): CEC (NH4OAc pH 7) /
  silicate clay over the particle-size control section; superactive 0.60
  or more, active 0.40 to 0.60, semiactive 0.24 to 0.40, subactive below
  0.24. Used only with the mixed or siliceous mineralogy of the clayey,
  clayey-skeletal, coarse-loamy, coarse-silty, fine, fine-loamy,
  fine-silty, loamy, loamy-skeletal and very-fine classes; never in
  Histosols, Histels, Oxisols, the kandi and kanhap great groups and
  subgroups, Psamments, the psamm great groups or Psammentic subgroups.
  In a strongly contrasting family the part that uses a class names it,
  the more clayey when both do. The clay \< 10 cut-off is gone. The clay
  estimate 2.5 x (1500 kPa water - organic carbon) applies as in the
  particle-size classes (F11).
- **Calcareous and reaction** (pp. 367-368): key A to D, allic (Oxisols,
  a layer 30 cm or more thick in the control section with more than 2
  cmol(+) KCl-extractable Al per kg), calcareous (effervescence in all
  parts), acid (pH in CaCl2 below 5.0 throughout), nonacid. Calcareous
  in Entisols, Gelisols, Aquands, Aquepts, Aquolls and the Gelic
  suborders and great groups, acid and nonacid in the same taxa without
  the Aquolls, each with the exclusions of p. 368; one term per taxon.
  Control sections: calcareous 25-50 cm from the mineral soil surface
  (Gelisols other than Histels, Gelic taxa and Wassents: the surface to
  25 cm or a root-limiting layer; a root-limiting layer within 25 cm:
  the 2.5 cm above it; at 26-50 cm: 25 cm to the layer); acid, nonacid
  and allic: the particle-size control section (Gelisols and Gelic taxa:
  the surface to 25 cm or a root-limiting layer).
- **Soil temperature** (pp. 368-369): Gelisols and Gelic taxa take
  hypergelic, pergelic or subgelic by `site$mean_annual_soil_temp_C`;
  other soils the class of the recorded regime. There is no cryic class;
  frigid is omitted in the cryic taxa (implied above the family).
- **Soil depth** (p. 369): only “shallow” (“very-shallow” is gone):
  Oxisols less than 100 cm to a root-limiting layer, other mineral soils
  and Folistels less than 50 cm from the mineral soil surface, other
  Histels less than 50 cm; not in Lithic subgroups or soils with a
  fragipan. The root-limiting layers are those of the particle-size
  control section.
- **Rupture-resistance** (p. 369): “ortstein” in Spodosols with an
  ortstein horizon. **Coatings** (pp. 369-370): Quartzipsamments,
  “coated” when silt + 2 x clay averages more than 5 over the control
  section, else “uncoated”. **Permanent cracks** (p. 370): Fluvaquents
  and Humaquepts, “cracked” with permanent cracks 2 mm or more wide at
  intervals under 50 cm throughout 50 cm of the control section (base of
  a plow layer or 25 cm to 100 cm).
- **Order of the terms** (p. 355): particle-size, human-altered or
  -transported material, mineralogy, CEC activity, reaction,
  temperature, depth, rupture-resistance, coatings, cracks.
- **Readings of the author** (USDA audit, wave 5, 2026-11-23): F12,
  effervescence not recorded but CaCO3 measured: CaCO3 above 0 in every
  part is calcareous; neither recorded, undecided. F13, the clay-size
  carbonate subtracted in the CEC activity (new `caco3_clay_pct`) is
  zero where the layer has no carbonate (CaCO3 measured 0, or not
  measured with no effervescence or pH(H2O) below 7, as N6), and
  undecided where CaCO3 is above 0 and it is not recorded. F14, the
  temperature class from the recorded regime; the gelic classes
  undecided without the mean annual soil temperature. F15, a
  root-limiting contact not recorded is absent (no depth class); an
  ortstein (cemented spodic layer, suffix m) whose lateral continuity is
  not recorded (`horizon_continuity` “continuous”) is not root-limiting,
  which also reaches the particle-size control section. F18,
  “throughout” and “in all parts” are undecided when a part lacks data;
  the weighted means (CEC activity, coatings) use the measured parts
  only when they cover half the control section. F20, the family enters
  the name only when a subgroup was assigned, with only its decided
  terms; an undecided term (value NULL with data missing) is listed in
  `$ambiguities` with `level = "family"` and caps the evidence grade at
  C; a term the taxon does not use (reason “not used: …”, nothing
  missing) is not undecided. Permanent cracks not recorded (new
  `cracks_permanent`) are absent.
- **Further readings** (F31 to F38, accepted by the author, 2026-11-23):
  - CEC activity (p. 366): the ratio is the weighted CEC over the
    weighted silicate clay of the layers that record both (a ratio of
    averages, not an average of layer ratios); the carbonate clay is
    subtracted also from the clay estimated from the 1500 kPa water.
  - CEC activity, contrasting families (p. 367): “most clay” is read
    from the class names (very-fine; then fine, clayey and
    clayey-skeletal; then fine-loamy and fine-silty; then loamy and
    loamy-skeletal; then coarse-loamy and coarse-silty), the weighted
    silicate clay deciding a tie; each part takes its own mineralogy
    where the mineralogy names parts. An undecided mineralogy leaves the
    class undecided (mixed, the last class of sections D and E, is not
    ruled out).
  - Calcareous (p. 368): an effervescence extent recorded “local” fails
    “in all parts”; a layer with pH (CaCl2) below 5.0 holds no
    carbonates (the pH(H2O) \< 7 of N6 is not applied, per F12). Acid:
    only the pH in CaCl2 is read; the “about pH 5.5 in H2O” of the key
    is not used as a stand-in. A part of the control section with no
    layer described leaves “in all parts” and “throughout” undecided.
  - Exclusions (p. 368): “that have no particle-size class” qualifies
    the whole of item 5 (a psamm taxon with an ashy class is not
    excluded); “sandy … or fragmental families” are those exact classes
    (a contrasting “sandy over loamy” is not); an anhydritic,
    carbonatic, gypsic or hypergypsic part of a contrasting mineralogy
    excludes; an undecided mineralogy leaves the exclusion undecided
    unless the key tested those classes FALSE (so a soil with no
    mineralogical analysis, where anhydritic stays open, has an
    undecided reaction class). The argillic or natric horizon of item 2
    (Cryaquolls, Duraquolls) is three-valued.
  - Taxa: the Gelic suborders and great groups are the names containing
    “gel” (Gelands, Haplogelods, Gelaquepts …); the cryic taxa the names
    containing “cry” and the Cryic subgroups.
  - Temperature (pp. 368-369): hypergelic -10 C or lower, pergelic above
    -10 to -4 C, subgelic above -4 to +1 C; a Gelic taxon warmer than +1
    C goes on to the recorded regime. A hypergelic, pergelic or subgelic
    regime recorded stands when the temperature is not. A cryic or gelic
    regime recorded outside the taxa that imply it is undecided (frigid
    or isofrigid needs the summer-winter difference). Only frigid is
    omitted in the cryic taxa; isofrigid is kept.
  - Depth (p. 369): Histels other than Folistels are measured from the
    soil surface; the Lithic exclusion applies to them too. The
    Histosols are left to the fourth PR.
  - Ortstein (pp. 27, 369): spodic materials are the layers of the
    spodic horizon or a B horizon with the suffix h or s; “50 percent or
    more cemented” is read from the suffix m, `pan_type` “ortstein” or a
    recorded `cementation_class`, unless `duripan_pct` records less than
    50. 
  - Cracks (p. 370): the control section from the top of the profile;
    width from `cracks_width_cm` (0.2 or more), spacing from
    `polygonal_cracks_spacing_cm` (under 50); with permanence recorded,
    a width or spacing not recorded leaves the class undecided.
  - F20: without a subgroup the family is still computed in
    `$trace$family`, but adds nothing to the name, `$ambiguities` or the
    grade; the missing columns of family terms are not added to
    `$missing_data`.
- **Effect on the 44 canonical profiles** (`include_family = TRUE`): the
  CEC activity term (given in 38) is gone from all (none records a
  mineralogical analysis, so the mineralogy is undecided, or the taxon
  excludes it); “calcareous” is gone from the Calcisol, Gypsisol,
  Kastanozem and the two Vertisols (taxa that do not use it); “cryic” is
  gone (no such class: omitted in the cryic taxa, undecided in the
  Alisol, Typic Paleudults with a cryic regime); “very-shallow” and
  “shallow” are gone from the Lithic Cryorthents and Lithic Humustepts;
  the Arenosol (Xeric Quartzipsamments) gains “coated”. Grades: the
  Andosol (Hydric Melanudands) and the Cryosol (Fluventic Haplorthels)
  fall from A to C (undecided family terms); the Histosol (Terric
  Cryohemists) keeps A; the other 41 were C already.
- `test-v09104-usda-family.R` (the CEC activity and reaction fixtures
  now record a taxon and a mineralogy that keys mixed) and
  `test-report.R` (the Ferralsol family loses “subactive”: Oxisols take
  no CEC activity class) and `test-v09370-cst2001-readers.R` (a
  permagelic regime, read as gelic, is no family class: undecided
  outside the Gelic taxa, pergelic in a Gelisol at -5 C) are updated;
  new `tests/testthat/test-v09433-family-classes.R`.
  `inst/ATTRIBUTES.md` and `inst/schemas/pedon-schema.json` are
  regenerated.

## soilKey 0.9.432

The USDA family names its mineralogy class by the key of the KST 13th
edition (ch. 17, pp. 363-366) over the control section of the
particle-size classes, in place of an invented key on Kr, Ki and CEC /
clay, and names the human-altered and human-transported material classes
(pp. 362-363) (USDA audit, wave 5, second of four family PRs; readings
F1 to F4 and F19 of the author, 2026-11-23).

- **Mineralogy control section** (p. 364): that of the particle-size
  classes
  ([`family_control_section_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/family_control_section_usda.md)).
  The criteria are depth-weighted averages (`.wavg_clip_usda()`, reading
  F18); isotic reads more than half the thickness.
- **Sections** (pp. 364-366). A, Oxisols and the kandi and kanhap great
  groups of Alfisols and Ultisols: ferritic, gibbsitic, sesquic,
  ferruginous, allitic, kaolinitic, halloysitic, mixed. B, a substitute
  class other than fragmental: hypergypsic, opaline, amorphic,
  ferrihydritic, glassy, mixed. C, any other mineral soil: anhydritic,
  gypsic, carbonatic, and except fragmental ferritic, gibbsitic,
  magnesic, glauconitic; no mixed, so a soil that fails C goes on to D
  (clayey, clayey-skeletal, fine and very-fine classes: parasesquic,
  halloysitic, kaolinitic, smectitic, illitic, vermiculitic, isotic,
  mixed) or E (micaceous, parasesquic, isotic, siliceous, mixed).
  “mixed” is reached only when every earlier class of the section is
  ruled out. Quartzipsamments have no mineralogy term (footnote,
  p. 364): value NULL, reason “not named in this taxon”, nothing
  missing.
- **Strongly contrasting classes** (p. 364, R6): each named part of the
  pair the particle-size class names gets its own mineralogy, over the
  part clipped to the control section; identical results are written
  once (“mixed over mixed” never). `family_particle_size_usda()` now
  exposes the parts (`evidence$contrast_parts`) and the class it reached
  where the taxon does not name it (`evidence$class_reached`). An
  undecided contrast leaves the mineralogy undecided.
- **Human-altered and human-transported material classes**
  (pp. 362-363), new dimension `human_material`, named after the
  particle-size class (p. 355). Used only in mineral soils where such
  material extends from the soil surface to 50 cm or a root-limiting
  layer, whichever is shallower, or in the Anthraltic, Anthraquic,
  Anthrodensic, Anthropic, Anthroportic, Haploplaggic and Plaggic
  subgroups; elsewhere NULL with “not used in this taxon”. Control
  section: the surface to 200 cm, the base of the deepest such layer or
  a lithic or paralithic contact. Key A1 to A12: methanogenic,
  asphaltic, concretic, gypsifactic, combustic, ashifactic,
  pyrocarbonic, artifactic, pauciartifactic, dredgic, spolic, araric.
- **Readings of the author** (USDA audit, wave 5, 2026-11-23): F1, no
  clay mineralogy, no Fe by dithionite and no gibbsite leave the class
  undecided (value NULL, the columns the soil’s section needs in
  `$missing`); whatever the data allow is decided: Fe2O3 (Fe by
  dithionite x 1.43) above 40 gives ferritic; Fe2O3 plus gibbsite
  (fine-earth basis, `gibbsite_pct` x `clay_pct` / 100) above 10 gives
  parasesquic; free carbonates or 1500 kPa water / clay below 0.6 rule
  isotic out. F2, new `mineralogy_analysed`: TRUE, a mineral the
  analysis of the layer does not list (anhydrite, opaline silica,
  glauconite, Mg-silicates, the clay minerals, gibbsite, boehmite, mica,
  resistant minerals, volcanic glass) is a measured zero; FALSE or NA,
  the classes that need it are undecided. F3, Kr, Ki and CEC / clay are
  only an opt-in suggestion: new argument `suggest_mineralogy = FALSE`
  of
  [`classify_usda_family()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda_family.md)
  and
  [`classify_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md);
  a suggestion sets `evidence$suggestion = TRUE`, keeps the real missing
  columns, and
  [`classify_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md)
  warns and caps the evidence grade at C. F4, siliceous needs
  `resistant_minerals_pct` above 90; a quartz-dominated
  `sand_mineralogy` (“quartzosa”) is only a suggestion under the same
  opt-in. F19, human-transported material with no record of artifacts or
  transported material is absent; every class of the human-material key
  is a field record, not recorded, absent.
- **Further readings** (F25 to F30, accepted by the author, 2026-11-23):
  carbonates not measured are none for carbonatic (more than 40 %) where
  the layer has no field record of free carbonates, else undecided; free
  carbonates (isotic) are read from `caco3_pct`, `effervescence_class`,
  `effervescence_extent`, `secondary_carbonates_pct` or the suffix k,
  else undecided; gypsum follows the reading of 0.9.431 (the higher of
  `caso4_pct` and `gypsum_lt20mm_pct`; not recorded, none without a
  field record of gypsum); carbonates plus gypsum is `caco3_pct` plus
  that gypsum; the total iron (`fe_total_pct`, as Fe2O3) bounds the
  Fe2O3 by dithionite and can rule ferritic out; “other nonexpanding 2:1
  layer minerals” of the kaolinitic class exclude illite (new
  `kaolin_other_pct`), or illitic could never be reached with less than
  10 % smectite; “more X than any other single kind of clay mineral”
  compares the recorded clay minerals (the dickite group and the
  unlisted minerals as caps), and where they cannot decide, a
  `clay_mineralogy` word recorded over half the unit names the dominant
  one; clay-fraction shares are averaged by thickness; organic layers
  are left out of the averages; where the particle-size class is
  undecided, every section the unit may belong to is run (B if a layer
  may be a substitute; D or E by the weighted clay) and a class is named
  only when they agree; Histosols and Histels, Terric subgroups
  included, are not keyed yet (p. 371; NULL, nothing missing). For the
  human-material classes: “a horizon or layer X cm or more thick” is a
  run of adjacent layers that each meet the criterion inside the control
  section; human-altered layers are those whose `layer_origin` or
  `anthropic_material` names altered material, deep ploughing, trenching
  or excavation, or that record araric fragments; `soil_gas_ch4_co2_pct`
  is not read as methanogenic evidence (CO2 is in all soil air); dredgic
  reads `htm_finely_stratified`, or dredged material with a
  `stratification_pattern` recorded. The opt-in stand-ins map to classes
  of the 13th edition (it has no oxidic class): CaCO3 above 40,
  carbonatic (C); Kr below 0.75, parasesquic (D, E); CEC / clay 0.60 or
  more with 18 % clay, smectitic (D); Ki 2.2 or less, kaolinitic (A, D);
  else mixed.
- **New horizon columns**
  ([`horizon_column_spec()`](https://hugomachadorodrigues.github.io/soilKey/reference/horizon_column_spec.md),
  documented in `inst/schemas/horizon-attributes.yaml`):
  `mineralogy_analysed`; `illite_pct`, `vermiculite_pct`,
  `allophane_pct`, `kaolin_other_pct` (% of the clay, pp. 364, 366);
  `anhydrite_pct`, `opaline_pct`, `glauconite_pct`, `mg_silicates_pct`,
  `boehmite_pct` (% by weight, p. 365); `mica_grains_pct` (grain count
  0.02-0.25 mm) and `resistant_minerals_pct` (0.02-2 mm, p. 366);
  `methanogenic_evidence`, `artefacts_asphalt_pct`,
  `artefacts_concrete_pct`, `artefacts_synthetic_gypsum_pct`,
  `artefacts_coal_combustion_pct`, `fly_ash_grains_pct`,
  `pyrolysis_grains_pct`, `htm_finely_stratified` and
  `araric_fragments_pct` (p. 363).
- `family_label_usda()` places the human-material class between the
  particle-size and the mineralogy classes (p. 355). The CEC-activity
  class is still given whatever the mineralogy (its use, p. 366, is a
  later PR).
- **Effect on the 44 canonical profiles** (family names): the mineralogy
  term (41 profiles had one: mixed, smectitic or carbonatic from the old
  key) is no longer given in any: none records a mineralogical analysis,
  so section C cannot rule anhydritic out (F2), and the Oxisols record
  no gibbsite (F1); the Arenosol (Quartzipsamments) is no longer “mixed”
  by definition. The Technosol (Anthroportic Ustorthents) and the
  Anthrosol (Pachic Hapludolls, artifacts recorded from the surface to
  80 cm, read as human-transported material by `.usda_htm_layers()`
  since 0.9.419) gain “spolic”. No name above the family and no evidence
  grade changes.
- New `tests/testthat/test-v09432-family-mineralogy.R`;
  `test-v09104-usda-family.R` (the old Kr and CEC / clay classes are now
  opt-in suggestions) and `test-report.R` (the Ferralsol family loses
  “mixed”) are updated. `inst/ATTRIBUTES.md` and
  `inst/schemas/pedon-schema.json` are regenerated.

## soilKey 0.9.431

The USDA family names its particle-size class over the control section
of the KST 13th edition (ch. 17, pp. 355-362) instead of a fixed 25-100
cm window, with the substitute classes and the strongly contrasting
classes (USDA audit, wave 5, first of four family PRs; readings F5 to
F11 and F18 of the author, 2026-11-23).

- **Control section** (pp. 357-358). New exported
  `family_control_section_usda(pedon, order_code, great_group, subgroup)`
  walks the key, cases A to G: a root-limiting layer within 36 cm (A);
  Andisols (B); Alfisols, Ultisols and the Aridisols and Mollisols with
  an argillic, kandic or natric horizon starting within 100 cm and
  ending at 25 cm or deeper, or in Arenic or Grossarenic subgroups (C,
  items 1 to 4: a strongly contrasting class below the horizon, a
  fragipan above or within 50 cm of it, else its upper 50 cm); the same
  orders in Lamellic subgroups or with that horizon at 100 cm or deeper
  (D); an argillic or natric horizon ending above 25 cm (E); Wassents
  (F); all others, from the Ap horizon or 25 cm to 100 cm or a
  root-limiting layer (G). It returns the bounds, the case and the
  evidence; an undecided deciding test gives NA bounds with the missing
  columns. The root-limiting layers (duripan, fragipan, petrocalcic,
  petrogypsic and placic horizons, a cemented layer with the suffix m,
  densic, lithic, paralithic, petroferric and manufactured-layer
  contacts) are field observations: not recorded, absent.
- **Classes** (pp. 358-360). Key A (pumiceous, cindery, fragmental), key
  B (ashy, medial and hydrous with their -pumiceous and -skeletal forms,
  diatomaceous, gypseous-skeletal, coarse- and fine-gypseous) and key C
  (sandy-, loamy- and clayey-skeletal, sandy, loamy, coarse- and
  fine-loamy, coarse- and fine-silty, clayey, fine, very-fine). The
  class is that of the depth-weighted material of the control section,
  each horizon clipped to the window (new `.wavg_clip_usda()`; the SiBCS
  helper dropped a horizon that began above the window); a substitute is
  named by the thickest part (p. 358). The generalized loamy and clayey
  classes are used only in shallow families, Lithic, Arenic and
  Grossarenic subgroups and the parts of a contrasting pair
  (pp. 356-357, 360).
- **Strongly contrasting classes** (pp. 361-362). The closed list of 71
  pairs is data in `R/familia-usda-particle-size.R`, with their
  conditions (25 % clay, 15 % gypsum, 35 % fine earth, less than 50 %
  fine sand or coarser, the 1500 kPa water of the ashy and medial
  parts). Both parts 12.5 cm or more thick, a substitute part 10 cm or
  more inside the control section, a transition under 12.5 cm; more than
  one pair adds “, aniso”, named for the pair with the largest
  difference in clay.
- **Not named** (p. 356): Psamments, Psammaquents, Psammowassents,
  Psammoturbels, Psammorthels, and the Psammentic subgroups that are
  sandy, unless ashy; Histosols and Histels outside the Terric subgroups
  (p. 370). The value is NULL with the reason “not named in this taxon”
  and nothing missing. The six classes of the Terric Histosols and
  Histels (p. 370) are not keyed yet (NULL, with that reason).
- **Readings of the author** (USDA audit, wave 5, 2026-11-23): F5, sand
  not recorded leaves the class undecided wherever it is needed (no
  “loamy” fallback; 35 % clay or more decides without it). F6, loamy
  versus silty by the particles 0.1-75 mm (15 %): with
  very_fine_sand_pct the sand 0.1-2 mm is sand minus very fine sand;
  without it, bounds (floor: coarse sand 0.2-2 mm plus gravel and
  cobbles by weight; ceiling: all the sand plus gravel and cobbles),
  silty below 15 at the ceiling, loamy at 15 or more at the floor, else
  undecided. F7, very fine sand counts as silt unless the texture is
  loamy fine sand or coarser: sandy needs the sand or loamy sand of the
  texture triangle (silt + 2 clay \< 30, no clay-and-sand shortcut) and
  a sand grade other than very fine (texture_class_usda, sand_grade,
  very_fine_sand_pct \< 50, fine_sand_pct \< 50 or sand minus coarse
  sand \< 50), else undecided. F8, coarse fragments not recorded are
  absent; artifacts count as rock fragments only when recorded cohesive
  and persistent. F9, the transition zone of a pair from
  boundary_distinctness: abrupt or clear passes, diffuse fails, gradual
  or not recorded leaves the contrast undecided. F10, in Vertisols
  clayey is more than 30 % clay and the fine-loamy, fine-silty and loamy
  classes are not used. F11, the clay of p. 358 is 2.5 x (1500 kPa
  water - organic carbon) where the ratio of water to clay is 0.25 or
  less or 0.6 or more in half the control section; water not measured,
  the measured clay, as the evidence notes. F18, a weighted average uses
  the measured parts only when they cover half the control section or
  more; else undecided.
- **Further readings** (F21 to F24 accepted by the author, 2026-11-23;
  the rest follow the text): andic soil properties, volcanic glass and
  the share of pumice not recorded are absent unless the profile or the
  taxon has a volcanic record (Andisols, Andic and Vitrandic subgroups,
  glass, pyroclastic fragments, an andic layer), then undecided; gypsum
  in the fraction \< 20 mm falls back to caso4_pct where the layer has
  no coarse fragments or no field record of gypsum; the shallow family
  is less than 50 cm (100 cm in Oxisols) to a root-limiting layer
  outside Lithic subgroups and soils with a fragipan (p. 369); case C
  reads the argillic, kandic or natric horizon of the soil itself and
  applies the Lamellic exclusion to the four orders; a Vertisol layer
  with 18 to 30 % clay outside the generalized soils falls through the
  key to “fine”.
- **classify_usda()** hands the order code, great group and subgroup it
  assigned to
  [`classify_usda_family()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda_family.md)
  (new arguments `great_group` and `subgroup`), which passes them to the
  particle-size class. The other family dimensions still read 25-100 cm
  (later PRs).
- **New horizon columns**
  ([`horizon_column_spec()`](https://hugomachadorodrigues.github.io/soilKey/reference/horizon_column_spec.md),
  documented in `inst/schemas/horizon-attributes.yaml`):
  `very_fine_sand_pct` (0.05-0.1 mm, % of the fine earth, pp. 355, 360),
  `artefacts_cohesive_persistent` (p. 356), `gypsum_lt20mm_pct`
  (p. 359), `pumice_fragments_share_pct` (pp. 358-359), `tephra_wt_pct`
  (p. 358) and `liquid_limit_pct` (p. 359). The 0.2-2 mm and 0.05-0.2 mm
  sands, gravel and cobbles by weight reuse `coarse_sand_pct`,
  `fine_sand_pct`, `gravel_wt_pct` and `cobbles_wt_pct`.
- **Effect on the 44 canonical profiles** (family names): the
  particle-size class is unchanged in 15, new in 2 (Leptosol
  loamy-skeletal, Neossolo loamy), changed in 4 (Nitisol and Nitossolo
  very-fine to fine, Retisol and Solonetz fine-loamy to fine, over the
  clay-enriched horizon of case C4) and no longer given in 23: 17 by F6
  (no very fine or coarse sand recorded, so loamy versus silty is open),
  4 by an undecided contrast or substitute (Andosol, Podzol,
  Espodossolo, Gypsisol), the Arenosol (Quartzipsamments, not named) and
  the Organossolo (Terric Haplohemists, organic classes not keyed). No
  name above the family changes.
- New `tests/testthat/test-v09431-family-particle-size.R`;
  `test-v09104-usda-family.R` records the very fine sand of its sandy
  fixture (F7 leaves it undecided otherwise). `inst/ATTRIBUTES.md` and
  `inst/schemas/pedon-schema.json` are regenerated.

## soilKey 0.9.430

- **Spodic Cryopsamments** (USDA audit N20, 2026-11-23). The KST 13th
  edition asks the Spodic Cryopsamments for a horizon 5 cm or more thick
  with spodic-like cementation, oxalate Al plus half Fe, or ODOE, at any
  depth; the Spodic Psammaquents, Aquodic and Spodic Quartzipsamments
  and Spodic Udipsamments ask for it below an Ap horizon or at 18 cm or
  more. The rules gave the depth limit to all of them; `entisols.yaml`
  now calls `spodic_subgroup_usda(psamments = FALSE)` for the
  Cryopsamments. The note of 0.9.427 that the Spodic Psamments still
  lacked `psamments: true` was out of date: 0.9.425 had already set it.
- No ISIS profile and no canonical profile is a Cryopsamment, so no name
  changes. New `tests/testthat/test-v09430-spodic-cryopsamments.R`; the
  Spodic Psamments test of 0.9.425 now expects the Cryopsamments to
  differ.

## soilKey 0.9.429

The canonical profiles record their soil moisture and temperature
regimes, and a Mollisol with an aridic regime that borders on ustic or
xeric is an Ustoll or a Xeroll (USDA audit, wave 4; decisions N16 to N18
of the author, 2026-11-23).

- **Regimes of the canonical profiles.** 40 of the 44 canonical profiles
  had no moisture regime and none had a temperature regime, so every
  USDA name that needs one was undecided or fell through to the Ud-
  default. The builders (`make_*_canonical()`) now record
  `soil_moisture_regime` and `soil_temperature_regime` read from the
  NRCS global soil moisture and soil temperature regime maps (USDA-NRCS
  1997, 2-minute grid) at each profile’s coordinates; where a coordinate
  falls on the sea (Arenosol, Calcisol, Lixisol, Histosol) the nearest
  land cell is read. The map is followed also where an aridic regime had
  been recorded in 0.9.315: Calcisol, Durisol and Gypsisol are xeric,
  Solonchak ustic. The Cryosol is unchanged (already a Gelisol with
  grade A). The SiBCS profiles that copy a WRB profile inherit its
  regimes; the others take them through `.build_sibcs_pedon(smr, str)`.
  The Kastanozem records the NASIS subclass “ustic aridic”: an aridic
  regime bordering on ustic, as its summer rainfall makes it (KST 13,
  p. 66).
- **Xerolls and Ustolls** (KST 13, Mollisol suborders) also take an
  aridic regime that borders on xeric or ustic. New
  `smr_aridic_bordering_usda()` (`R/diagnostics-usda-smr-bordering.R`)
  reads `site$soil_moisture_subclass` with the NASIS names (“xeric
  aridic”, “ustic aridic”: the last word is the regime, the first its
  neighbour). An aridic regime recorded without a subclass leaves both
  suborders undecided, listed as ambiguities with grade C; before, such
  a Mollisol was Udolls with no ambiguity.
- **Effect on the canonical profiles** (17 systems): USDA changes in 27
  of 44, e.g. Acrisol and Alisol Typic Paleudults (were the order only),
  Podzol Typic Haplocryods, Histosol Terric Cryohemists (grade A),
  Chernozem Cumulic Haploxerolls, Kastanozem Aridic Haplustolls (was
  Typic Hapludolls), Vertisol Chromic Haplusterts, Calcisol Typic
  Calcixerepts, Gypsisol Gypsic Haploxerepts, Solonchak Fluventic
  Haplustepts; the Andosol takes grade A. CST 2001 changes in 15, CSSC 3
  in 14 (the Chernozem is an Orthic Black Chernozem), CPCS 1967 in 10,
  FAO 1974 in 8 (the Calcisol and Gypsisol are Calcic Cambisols, no
  longer Yermosols) and KIDPR 2008 in 2.
- **Effect on ISIS:** none. No name, grade or ambiguity of the 974 ISIS
  profiles changes (agreement with the ISIS names stays order 216/357,
  suborder 174/355, great group 124/355, subgroup 72/340; grade A on
  33).
- The materialised fixtures in `inst/extdata/*_canonical.rds` are
  rebuilt with `data-raw/build_fixtures.R`; they had not been rebuilt
  since 0.9.204 and lacked the horizon columns added since.
- New `tests/testthat/test-v09429-canonical-regimes.R`.
- Tests that assumed the canonical profiles record no regime now remove
  the regimes themselves (`test-coverage.R`,
  `test-v09415-usda-undecided-regimes.R`,
  `test-v09306-app-ambiguities-moisture.R`) or expect the new names
  (`test-usda-colour-subgroups.R`, `test-report.R`,
  `test-v09325-followup-decisions.R`, `test-v09419-usda-inceptisols.R`,
  `test-v09425-subgroups-inceptent.R`).

## soilKey 0.9.428

The Vertic subgroups of the USDA key read a COLE not recorded from the
field record (reading accepted by the author, 2026-11-23). Every Vertic
subgroup of the KST 13th edition (e.g. Vertic Hapludalfs, p. 92; Vertic
Argiudolls, p. 260) passes on cracks with slickensides or wedge-shaped
peds, or on a linear extensibility of 6.0 cm or more. The linear
extensibility needs COLE, which most profile records lack, so the test
was undecided and the name took grade C.

- Cracks and slickensides are field observations, absent when not
  recorded. A soil with a linear extensibility of 6 cm or more cracks
  and forms slickensides, so a profile that records neither has no
  Vertic subgroup: the test is now FALSE, with the note
  `linear_extensibility_from_field` in its evidence. A recorded COLE
  still decides, and a profile that records any crack or slickenside
  (not recorded as absent) keeps the test undecided until COLE is
  measured.
- New file `R/subgroups-usda-vertic-field.R`
  (`.usda_vertic_field_signs()`, `.usda_vertic_field_reading()`),
  applied to `sg_alfisols_vertic_usda()`, `sg_aridisols_vertic_usda()`,
  `sg_incept_vertic_usda()`, `sg_mollisol_vertic_usda()` and
  `sg_ultisol_vertic_usda()`; the record reading of each is kept as
  `.<name>_record()`. `vertic_subgroup_usda()` (Gelisols) was already
  never undecided.
- Effect on the 974 ISIS profiles: no name changes; profiles with an
  undecided Vertic test before the assigned subgroup fall from 520 to
  42, names at grade A rise from 29 to 33. Grade C stays on most names
  for other measured properties not recorded (above all the Andisol
  tests at order level, Oxyaquic, Vitrandic and Andic subgroups).
- Tests of 0.9.422 to 0.9.426 that expected an undecided Vertic test for
  a profile with no crack, no slickenside and no COLE now expect FALSE;
  the canonical fixtures keep their names.

## soilKey 0.9.427

Subgroups of the Spodosols, Histosols and Gelisols rebuilt from the KST
13th edition (wave 3; Ch. 14, pp. 311-320; Ch. 10, pp. 199-205; Ch. 9,
pp. 189-198). The three lists already had every KST subgroup in KST
order (121, 75 and 129 names; none added, removed or reordered); what
changed is the test each subgroup reads. The new tests live in
`R/subgroups-usda-spodhistgel.R` (`sg_spodosols_*`, `sg_histosols_*`,
`sg_gelisols_*`); no helper shared with other orders changes. Each new
test is three-valued: a field observation not recorded is absent, a
measurement not recorded leaves it undecided where it could change the
answer.

- **Spodosols** (the test entry of 81 of the 121 subgroups changed; a
  few only spell out a default argument). Lithic from the mineral soil
  surface (before, from the top of the profile). Andic: 25 cm of andic
  soil properties within 75 cm of the mineral soil surface or of an
  organic layer with andic properties (before, the 18 cm Andic subgroups
  of the mineral orders). Aquic and Aquandic of the Cryods, Gelods and
  Orthods: redox features and aquic conditions within 75 cm (before
  100). Arenic and Grossarenic: the texture of every layer from the
  mineral soil surface to the spodic horizon read by
  `.usda_texture_grades()`, undecided where not recorded (before, layers
  without clay or sand were skipped). Alfic, Ultic and Argic: argillic
  or kandic horizon within 200 cm, three-valued, the Alfic base
  saturation by sum of cations (NH4OAc where not recorded); Arenic Ultic
  Alorthods: argillic or kandic horizon below the spodic horizon
  (p. 317). Turbic Gelods: gelic materials within 200 cm (before,
  permafrost alone passed). Fragic and Fragiaquic Haplorthods: fragic
  soil properties from the suffix x or the fragipan records, starting
  within 100 cm. Lamellic: two or more lamella layers below the spodic
  horizon, within 200 cm and above any argillic horizon. Duric Alaquods
  and Duric Cryaquods: `cemented_horizon_usda()` (90 % of each pedon,
  read laterally). The four Haploplaggic subgroups call
  `haploplaggic_subgroup_usda()` (they were switched off). Every Entic
  subgroup passes its great group’s rule to `entic_subgroup_usda()`
  explicitly (cryaquod, haplocryod, alorthod, orthod).

- **Histosols** (55 of 75 test entries changed). Lithic: within 50 cm of
  the soil surface (Folists) or at the bottom of the control section,
  130 cm or 160 cm under a moss surface (before, 130 cm always). Hydric:
  a water layer within the control section, below the surface tier.
  Limnic: 5 cm of limnic layers (master L) within the control section; a
  lacustrine layer origin no longer counts. Terric: one layer of mineral
  soil material 30 cm thick whose top is in the control section below
  the surface tier (before, all mineral layers starting above 100 cm,
  summed). Fluvaquentic: less than 50 cm of human-transported material
  and mineral layers inside the organic materials (one 5 cm thick, or
  two), below the surface tier (before, the organic-carbon test of the
  mineral orders). Sphagnic Cryofibrists: the Sphagnum share of the
  surface tier (`sphagnum_fibres_pct`; not recorded, not Sphagnum), no
  longer the rubbed fibre content. Hemic Sphagnofibrists and Hemic
  Haplofibrists count hemic and sapric materials, Hemic Haplosaprists
  fibric and hemic ones. Fibric and Sapric Wassists: the predominance of
  the suborders (p. 199), Fibric Frasiwassists with no sulfidic
  materials within 100 cm (before, the 25 cm rule). Halic: one layer 30
  cm thick with EC 30 dS/m or more starting in the control section
  (before, any layers summed).

- **Gelisols** (78 of 129 test entries changed). Lithic and Glacic from
  the soil surface in the Histels, Histoturbels and Historthels and from
  the mineral soil surface elsewhere, as the KST words each. Terric
  Histels: one mineral layer with 30 cm within 100 cm. Limnic Histels as
  in the Histosols. Thapto-Humic: buried O and dark A layers (20 cm, 1 %
  organic carbon), undecided where colour or carbon of a buried A layer
  is not recorded. Fluvaquentic Histels: mineral layers inside the
  organic materials within 100 cm; Fluvaquentic and Fluventic Orthels:
  slope under 25 % (not recorded, read as met), less than 50 cm of
  human-transported material, the organic-carbon criteria of the
  Fluvents (`.usda_fluvent_oc()`), and for Fluvaquentic Historthels and
  Haplorthels redox features with aquic conditions within 75 cm (the
  Fluvaquentic Aquorthels do not ask for it). Hemic and Sapric
  Glacistels and Sphagnic Fibristels by the kinds of organic material to
  50

  900. Cumulic: a mollic or umbric epipedon 40 cm thick finer than loamy
       fine sand (before, the A horizons summed). Aquic: redox features
       and aquic conditions within 100 cm (75 cm in the Haplorthels) of
       the mineral soil surface. Sulfuric: a sulfuric horizon or
       sulfidic materials within 100 cm.

- **Histel great groups** (`great-groups/gelisols.yaml`, p. 189):
  Fibristels and Hemistels by the kind of organic soil material that is
  thickest to 50 cm or a contact (`sg_gelisols_histel_kind_usda()`), no
  longer the SiBCS `fibrico`/`hemico` classes.

- Measured on ISIS (357 profiles with a 1999 USDA name): order 216,
  suborder 174, great group 124, subgroup 73, unchanged. One profile
  changes name: NL051 Terric Haplohemists -\> Fibric Haplohemists (its
  mineral layer starts at 142 cm, below the control section; its fibric
  1Hi horizon gives 30 cm of fibric material at 100-130 cm). Canonical
  fixture: histosol Typic Haplohemists -\> Terric Haplohemists (the C
  horizon at 100-150 cm starts within the control section, below the
  surface tier; up to v0.9.426 a Terric layer had to start above 100
  cm).

- `tests/testthat/test-v09264-key-engine.R`: the check that a system
  added after the registry must suffix its predicates used the USDA
  rules, whose only unsuffixed predicates were the SiBCS fibrico, hemico
  and saprico; it now uses the SiBCS rules and asserts that the USDA
  rules are clean.

- Still open in the lists: Spodic Psamments and Psammaquents call
  `spodic_subgroup_usda()` without `{ psamments: true }` (entisols.yaml,
  wave 3 Entisols task).

- The subgroup tests added in 0.9.423 to 0.9.425 (`sg_ultisol_*`,
  `sg_oxisol_*`, `sg_ultox_*`, `sg_mollisol_*`, `sg_incept_*`,
  `sg_ent_*`; 107 functions) now end in `_usda`, as every predicate of a
  system must, so `.validate_rules("usda")` finds no unsuffixed name.
  Names only; no answer changes.

## soilKey 0.9.426

Subgroups of the Aridisols, Vertisols and Andisols rebuilt from the Keys
to Soil Taxonomy, 13th edition (audit items R3 to R6; wave 3). Every
great group of the three orders now lists exactly the KST subgroups, in
KST order, with the KST codes (Typic last, as the default), and compound
subgroups come before their parts. The tests are in the new
`R/subgroups-usda-aridvertand.R` (names `sg_aridisols_*`,
`sg_vertisols_*`, `sg_andisols_*`, and the general
`sg_usda_within_usda()` and `sg_usda_duripan_weak_usda()`),
three-valued: field observations not recorded are absent, measurements
not recorded leave the test undecided. No helper used by another order
changed.

- **Aridisols** (Ch. 7, pp. 137-163): 155 entries become 270; 145 added,
  30 removed (names the KST does not have, e.g. Sodic Calciargids,
  Lithic Petrocambids, Aquic Haplocambids), the kept ones reordered in
  12 great groups. New: the Xeric and Ustic subgroups and their
  compounds (Lithic Xeric, Xerertic, Durinodic Xeric, Vitrixerandic…),
  Arenic, Durinodic, Thapto-Humic, Fluventic, Anthropic, Abruptic,
  Argidic, Cambidic, Natrargidic, Glossic, Haplic, Anhydritic. Sodic
  reads an ESP of 15 or more through a horizon 25 cm thick within 100 cm
  (not the natric horizon); Petronodic reads 20 % nodules or concretions
  through 15 cm within 100 cm (not 15 % CaCO3 with 5 % coarse
  fragments); Vertic reads cracks with slickensides or a linear
  extensibility of 6 cm (COLE not measured: undecided); Aquic reads
  saturation for a month (`water_saturation_days`) or irrigation with
  redox features. “Borders on ustic (xeric)” reads the moisture regime
  record: a record naming both regimes passes, a record of one regime is
  its typic part, none leaves it undecided.
- **Vertisols** (Ch. 16, pp. 343-354): 171 entries become 158; 22 added
  (the Udic and Ustic subgroups, Aeric, Sulfaqueptic, Haplic
  Durixererts, the Haplustert compounds), 35 removed (Salic, Calcic,
  Sodic and Aquic names the KST does not have in those great groups),
  the kept ones reordered in 17 great groups. Halic: 15 dS/m through 15
  cm within 100 cm (was 30 dS/m in 30 cm); Sodic: ESP 15 in any horizon
  within 100 cm (was the natric horizon); Entic: a layer 25 cm thick
  with less than 27 % clay (was the Spodosol entic test, which never
  passed, F16); Chromic three-valued, with the chroma clause only where
  the KST has it; Leptic with the duripan and petrocalcic horizon only
  where the KST names them. The crack patterns of the Aridic, Ustic,
  Xeric and Udic subgroups read `site$cracks_open_days` where recorded,
  else the recorded regimes they stand for (p. 343 note; L32): an aquic
  regime leaves them undecided.
- **Andisols** (Ch. 6, pp. 117-136): 211 entries become 218; 29 added
  (the Alfic, Anthraquic, Eutric, Oxic, Dystric and Xeric subgroups,
  Acrudoxic and Hydric compounds, Folistic, Placic…), 22 removed, the
  kept ones reordered in 16 great groups, the Hapludands and Fulvudands
  among them. Acrudoxic (bases plus KCl Al under 2.0 cmol/kg in 30 cm
  between 25 and 100 cm), Alic and its negation in the Eutric subgroups
  of the Dur- and Fulvi- great groups, Eutric (bases over 25 cmol/kg),
  Dystric (under 15), Pachic (6 % organic carbon with mollic colours
  through 50 cm; the Fulvi- wording by the weighted and minimum carbon),
  Vitric (1500 kPa water retention, not the glass content), Aquic (50 to
  100 cm), Duric (20 % cemented, 15 cm), Spodic by the USDA spodic,
  albic and cambic horizons, Thaptic from 40 cm in the Melanaquands,
  Fulvudands and Melanudands.
- Canonical fixtures: the Andosol becomes Hydric Melanudands (was Vitric
  Melanudands: its 1500 kPa water retention of 110 % is Hydric, the KST
  Vitric reads that retention, not the glass); the Calcisol, with an
  aridic regime recorded, becomes Typic Haplocalcids (was Petronodic
  Haplocalcids: it records no nodules). USDA subgroup coverage 2049 to
  2245 of 2715.
- On the 357 ISIS profiles with a 1999 USDA name, soilKey agrees on the
  subgroup in 75 (was 73); order 216, suborder 174 and great group 124
  are unchanged. 23 ISIS names change, all within their great group:
  UY006 Chromic Hapluderts and US026 Natrargidic Natridurids now agree
  with ISIS; BJ003, KE063, ML005, NA011, ZM011, PK001, GB004, CN010,
  PH005, NL010, IN010, IN011, OM003, CU013, CN011, AU039, CU001, AU006,
  CU009, CU021 and NI009 change subgroup. Of the 69 ISIS profiles named
  in these three orders, 46 now have an undecided subgroup before the
  assigned one (grade C; was 30), mostly Vertic (COLE not measured, 19)
  and Aquic (no saturation record, 16).

## soilKey 0.9.425

Inceptisol and Entisol subgroups rebuilt from the KST 13th edition (wave
3 of the Soil Taxonomy audit; findings F16, F17 and F10; Ch. 11,
pp. 207-246, and Ch. 8, pp. 165-188). Every test is three-valued: TRUE
or FALSE where the recorded data decide it, NA with the missing data
listed where they do not. A field observation not recorded is absent
(redox features, cracks, slickensides, artifacts, x and lamellar
designations, cementation, worm holes, fluidity); a measurement not
recorded is undecided (colour, base saturation, CEC, CaCO3, COLE, ESP,
saturation days).

- **Subgroup lists** (`inst/rules/usda/subgroups/inceptisols.yaml`,
  `entisols.yaml`): each great group carries exactly the KST list, in
  KST order, Typic last; codes are the great-group code plus the letter
  of the KST position. Inceptisols: 274 names before, 349 now (87 added,
  12 not in the KST removed: Halic and Lithic Sulfaquepts, Lithic
  Petraquepts, Sodic Halaquepts, Andic Cryaquepts, Aeric Vermaquepts,
  Lithic Humaquepts, Lithic Epiaquepts, Petrocalcic Calcicryepts, Aquic
  Durustepts, Aquic Humustepts, Halic Sulfudepts; 22 great groups
  reordered). Entisols: 167 before, 239 now (82 added, 10 removed:
  Sulfic Frasiwassents, Fluventic Haplowassents, Halic Sulfaquents,
  Histic Gelaquents, Lithic and Histic Cryaquents, Aeric Psammaquents,
  Lithic Epiaquents, Lithic Gelorthents, Andic Udorthents; 15 great
  groups reordered). Compound subgroups come before their parts, as the
  KST orders them. Coverage of the KST subgroup catalogue: 2049 to 2218.
- **New tests** (`R/subgroups-usda-inceptent.R`; `sg_incept_*`, shared
  by both lists, and `sg_ent_*`): Vertic (cracks with slickensides, or a
  linear extensibility of 6 cm from COLE, undecided where COLE is not
  measured); Aquic by the depth and the kind of redox feature of each
  great group (75, 60 or 30 cm; depletions of chroma 2 or less, or
  distinct or prominent concentrations; above the duripan; the
  gley-colour branch of the Fluvents); Andic, Vitrandic, Aquandic and
  the glass test of the Psamments (above the duripan in the Dur- great
  groups); the Spodic Psamments and Psammaquents with the depth rule of
  p. 184 (below an Ap horizon and 18 cm); Thapto-Humic and Thapto-Histic
  from the buried layers; Fluventic and Fluvaquentic (slope,
  human-transported material, organic carbon; the boundaries of the
  Gelepts); the dark surface (15 or 18 cm, unmixed or mixed); the
  epipedons of the Humic, Cumulic (60 or 50 cm) and Pachic subgroups;
  base saturation (Humic Aquepts, Eutric, Dystric); the eight Aeric
  colour rules; fragic properties; lamellae; Psammentic, Arenic, Oxic,
  Dystric (no free carbonates), Rendollic, Entic, Calcic (secondary
  carbonates; the particle-size depths of the Haploxerepts), Sodic (ESP
  15 or 7, 25 cm in the Anthro- Sodic subgroups), Duric, Durinodic,
  Plinthic, Sulfic, the fluidity of the Hydraquentic, Haplic, Fluic and
  Grossic subgroups, Anthrodensic, Anthroportic, Anthraltic, Anthraquic,
  Haploplaggic, Vermic, Rhodic, Ustoxic and Udoxic. The moisture
  intergrades (Aridic, Udic, Torrertic, Udertic, Torrifluventic,
  Haplocalcidic, the Ustic and Xeric Torri- subgroups, the Ustic
  Cryepts) are decided only where the recorded regime class settles
  them, and are undecided otherwise. Ruptic subgroups: illuvial parts in
  the cambic horizon are not recorded, so absent.
- **Udorthents** (p. 178): Anthrodensic Sodic, Anthrodensic, Anthropic,
  Anthroportic and Vermic join; Oxyaquic reads saturation within 150 cm
  (`oxyaquic_subgroup_usda(max_depth_cm = 150)`, as in the other
  Orthents, Torrifluvents, Ustifluvents and Xerofluvents); Andic
  Udorthents, not in the KST, is gone.
- Canonical fixtures: Cambisol becomes Dystric Fluventic Eutrudepts (was
  Typic Eutrudepts: no free carbonates, 0.2 % organic carbon at 125 cm);
  Fluvisol Mollic Udifluvents (was Typic: dark upper 15 cm); Gleysol
  Fluvaquentic Endoaquepts (was Aeric); Stagnosol Fluvaquentic
  Epiaquepts (was Aeric); Plinthosol Fluventic Dystrudepts, Solonchak
  Fluventic Eutrudepts and Umbrisol Fluventic Humudepts (were Typic);
  Technosol Anthropic Udorthents (was Typic: its Au horizon meets the
  anthropic epipedon, which the KST keys before Anthroportic).
- On the 357 ISIS profiles with a 1999 USDA name, soilKey agrees on the
  order in 216 (unchanged), suborder 174 (174), great group 124 (124),
  subgroup 71 (73); 130 names change, all at the subgroup level. NZ001
  (Fragic, a Cx horizon), NZ002 (Aquic, redox in a 2.5Y 6/2 matrix) and
  NO003 (Fluventic, a buried Ahb) leave Typic Dystrudepts; NL030 becomes
  Typic Eutrudepts, as in ISIS. 31 profiles become Fluventic, mostly by
  0.2 % organic carbon at 125 cm; 33 Aquic; 10 Andic become Aquandic.

## soilKey 0.9.424

Mollisol subgroups rebuilt from the Keys to Soil Taxonomy, 13th edition
(Hugo, 2026-11-20; audit R3 to R6 and E26). Every great group of the
Mollisols now lists exactly the subgroups of its key in chapter 12 (pp.
248-294), in the order of the key, Typic last, and each subgroup tests
the criteria the KST gives in that great group. The tests are
three-valued: field observations not recorded (redox features, cracks,
slickensides, worm holes, visible salts, buried horizons, tongues of
albic material, cementation) are absent; measurements (organic carbon,
COLE, base saturation, CEC), colour, structure and texture not recorded
are undecided.

- `inst/rules/usda/subgroups/mollisols.yaml`: 391 subgroups in 37 great
  groups (was 285): 132 added, 26 removed that the 13th edition does not
  have (Aquic and Vertic Natralbolls, Aquic and Pachic Argialbolls,
  Lithic Cryaquolls, Lithic Argiaquolls, Lithic Epiaquolls, Pachic
  Argiaquolls, Calcic Endoaquolls, Salic Natraquolls, Vertic
  Calciaquolls, Aquic Haprendolls, Vertic Duricryolls, Vertic and Aquic
  Natricryolls, Vertic Palecryolls, Argic Durixerolls, Lithic
  Palexerolls, Petrocalcic Calcixerolls, Argic and Vertic Durustolls,
  Lithic Paleustolls, Calcic Haplustolls, Aquic Natrudolls, Petrocalcic
  Calciudolls, Pachic Vermudolls), and the remaining ones put in KST
  order in 25 great groups, so the compound subgroups (Aquic Cumulic,
  Pachic Vertic, Aridic Lithic, Fluvaquentic Vertic …) come before their
  parts. The KST codes are kept, including those past Z (IFFZa to IFFZi,
  IGGZa to IGGZf).
- New file `R/subgroups-usda-mollisols.R` with the Mollisol readings,
  each citing its KST page: `sg_mollisol_vertic_usda()` (cracks and
  slickensides or wedge-shaped peds, or a linear extensibility of 6 cm;
  above the duripan in the Durixerolls and Duraquolls; where no crack is
  recorded the slickensides stand for them, as for the Vertisol order,
  L30), `sg_mollisol_aquic_usda()` (the six aquic wordings of the
  chapter: the 40/75 cm colour test of the Udolls, depletions within 75
  or 100 cm, concentrations, distinct concentrations, the Natrustolls
  and above the duripan), `sg_mollisol_mollic_usda()` (Pachic, Cumulic,
  Haplic and Entic thickness, with the frigid 40 cm and the Cumulic
  frigid alternatives), `sg_mollisol_fluventic_usda()` (slope,
  human-transported material, 0.3 % organic carbon at 125 cm or in all
  horizons within 125 cm, irregular decrease),
  `sg_mollisol_thapto_humic_usda()`, `sg_mollisol_thapto_histic_usda()`,
  `sg_mollisol_duric_usda()`, `sg_mollisol_calcic_usda()` (within 100
  cm; calcic or secondary carbonates by particle-size class at
  150/90/110 cm; 100/50/60 cm in the Paleustolls; within or below the
  mollic; above the duripan; the Calcic Paleudolls),
  `sg_mollisol_alfic_usda()`, `sg_mollisol_ultic_usda()` (base
  saturation 75 % or less, L18), `sg_mollisol_abruptic_usda()`,
  `sg_mollisol_haplic_palexeroll_usda()`, `sg_mollisol_glossic_usda()`,
  `sg_mollisol_leptic_usda()`, `sg_mollisol_arenic_usda()` (the Mollisol
  wording, no spodic horizon, audit R5),
  `sg_mollisol_psammentic_usda()`, `sg_mollisol_lamellic_usda()`,
  `sg_mollisol_oxic_usda()`, `sg_mollisol_entic_usda()`,
  `sg_mollisol_vermic_usda()`, `sg_mollisol_moisture_usda()`,
  `sg_mollisol_duripan_usda()`, `sg_mollisol_aeric_usda()`,
  `sg_mollisol_ruptic_lithic_usda()`,
  `sg_mollisol_htm_petrocalcic_usda()`, `sg_mollisol_anthraquic_usda()`,
  `sg_mollisol_aquandic_usda()`. The shared helpers used by other orders
  are unchanged.
- Moisture intergrades (Aridic, Torr-, -idic, Udic, Udertic, Udorthentic
  Ustolls and Xerolls): read from the recorded regime and, where
  recorded, a subdivision of it in `site$soil_moisture_subclass`
  (“aridic ustic”, “udic ustic”, “typic xeric”, “dry xeric”); with only
  the suborder’s own ustic or xeric regime recorded they are undecided.
  Ustic Cryolls pass with an ustic or aridic regime, Xeric Argialbolls
  with a xeric or aridic one.
- Canonical fixtures: Phaeozem, Chernozem and Chernossolo become Cumulic
  Hapludolls (were Pachic Hapludolls): a mollic epipedon of 60 cm or
  more and 0.3 % or more organic carbon at 125 cm (KST p. 264). With an
  ustic regime the Phaeozem is Cumulic Haplustolls (was Pachic
  Haplustolls).
- On the 357 ISIS profiles with a 1999 USDA name, soilKey agrees on the
  order in 216 (was 216), suborder 174 (174), great group 124 (124),
  subgroup 72 (73); 17 names change, all within their great group: NA004
  Pachic to Cumulic Haplustolls (0.46 % organic carbon at 125 cm; ISIS
  Pachic Haplustoll), KE037 and SK002 to Cumulic and Fluventic
  Hapludolls, EC018 to Cumulic Haplustolls, RO005, DE013 and EC016 to
  Fluventic, KE049 and CN041 to Cumulic Endoaquolls, RW002 to Andic
  Argiudolls (ISIS: Typic Melanudand), NL006 to Thapto-Humic Hapludolls,
  NL007 and DE008 to Aquic and Aquic Pachic Hapludolls; and the four
  names the 13th edition does not have: BW005 Typic Natralbolls, ID013
  Typic Argiaquolls, US016 Aquic Haplustolls, PE024 Thapto-Humic
  Haplustolls.

## soilKey 0.9.423

The subgroups of the Ultisols and Oxisols rebuilt from Keys to Soil
Taxonomy, 13th edition (Hugo, 2026-11-22; audit items R3 to R6, O7, F16,
F17, G7). For every great group,
`inst/rules/usda/subgroups/ultisols.yaml` and `oxisols.yaml` list
exactly the subgroups of the KST, in its order, with its codes (HCGA,
EEBM …), Typic last; each test reads the criteria of its subgroup. The
new tests are in `R/subgroups-usda-ultox.R` (`sg_oxisol_*`,
`sg_ultisol_*`, and `sg_ultox_contact_usda()` and
`sg_ultox_plinthic_usda()`, which both orders call); the helpers other
orders share are called, not changed. All are three-valued: a field
observation not recorded is absent (redox features, plinthite,
slickensides, cracks, lamellae, fragic properties, a discontinuous
contact); a measurement not recorded leaves the test undecided (colour,
texture, the linear extensibility, base saturation, CEC, oxalate
extractions, bulk density, days of saturation, a regime or its
subclass).

- **Oxisols** (KST 13th ed., pp. 295-309): 190 entries to 213, 23 added
  (Inceptic, Humic Inceptic and Aqueptic; Kandiudalfic and
  Kandiustalfic; Plinthaquic in every Ustox, Perox and Udox great group
  that has it; Eutric Acrudox and Acrustox), none removed, 13 great
  groups reordered so the compounds come before their parts (audit O7).
  Aquic: redox depletions of moist value 4 or more and chroma 2 or less
  within 125 cm (a mottle colour so recorded, or such a matrix colour
  where mottles or a g designation show it depleted), not the generic
  aquic conditions within 100
  900. Xanthic: half the thickness between 25 and 125 cm with hue 7.5YR
       or yellower and value 6 or more (it took half of the layers by
       count). Anionic: delta pH of 0 or more through 18 cm of adjoining
       layers within 125
  901. Inceptic: the lower boundary of the oxic horizon within 125 cm,
       shown by a layer or a contact below it (undecided where the
       profile ends inside the oxic horizon). Eutric: 35 % base
       saturation (NH4OAc) in every horizon to 125 cm. Aeric: a horizon
       10 cm thick, chroma 3 or more, directly below the epipedon.
       Lithic and Petroferric: a contact within 125 cm.
- **Ultisols** (KST 13th ed., pp. 321-341): 192 entries to 215, 54
  added, 31 removed (names the KST does not have: Lithic Plinthaquults,
  Umbric Albaquults, Aquic Plinthudults, Andic Hapludults, Humic
  Haplustults, Aquic Paleustults …), 18 great groups reordered. Arenic
  and Grossarenic read the Ultisol definition (audit F16; the Spodosol
  helper they called needed a spodic horizon and never passed): a
  texture of loamy fine sand or coarser from the mineral soil surface to
  the argillic or kandic horizon, whichever the great group names, at 50
  to 100 cm, 100 cm or more, or 50 cm or more. Aquic: depletions of the
  great group’s zone (the upper 25 cm of the argillic or kandic horizon
  in the Humults and Xerults; 75 cm in the Kandi-, Kanhapl- and Pale-
  Udults and Ustults; 100 cm with concentrations or depletions in the
  Hapludults; 40 cm in the Plinthaquic and Glossaquic Fragiudults; the
  upper 12.5 cm of the argillic horizon within 75 cm in the
  Haplustults), with redox concentrations where the KST asks for them
  (audit R6: it was always the aquic conditions within 100 cm). Vertic:
  slickensides or wedge-shaped peds 15 cm thick within 125 cm (where no
  cracks are recorded the slickensides stand for them, reading L30), or
  a linear extensibility of 6 cm (COLE x thickness), undecided where
  COLE is not recorded. Fragic: fragic soil properties (an x designation
  or a surveyor’s fragipan), not the fragipan (R6). Aeric: chroma 3 or
  more between the A horizon or 25 cm and 75 cm (or the fragipan).
  Umbric: a mollic or umbric epipedon. Kandic Plinthaquults and
  Kanhaplic Haplustults: a CEC under 24 cmol(+)/kg clay in half the
  argillic horizon (its upper 100 cm). Rhodic: the upper 75 or 50 cm of
  the kandic or argillic horizon, with the dry value (undecided without
  it, reading L26). Humic Hapludults and Fragiudults: moist value 3 or
  less and dry value 5 or less in an Ap 18 cm thick or the upper 18 cm
  mixed (a dry value not recorded is moist + 1 only for a moist value of
  2 or less, as in the mollic epipedon, reading L27). Inceptic
  Hapludults, Psammentic, Lamellic, Ombroaquic, Spodic and Anthraquic
  Paleudults, Glossic and Glossaquic Fragiudults, Haplic Plinthustults
  (the negation of the Pale- core), Lithic-Ruptic-Entic and Lithic
  Ruptic-Inceptic, Ustandic, Ustic and Xeric Humults, Acrudoxic,
  Acrustoxic and Acraquoxic (the ECEC per kg clay of v0.9.420), Sombric
  Kandiudults: as the KST words them. Udic, Aridic and Udandic
  Kandiustults and Kanhaplustults need the side of the ustic regime,
  read from `site$soil_moisture_subclass` (“udic ustic” …); not
  recorded, undecided.
- **ISIS (974 profiles):** 30 names change, all at the subgroup level.
  Against the ISIS 1999 names (`cmp.R`): order 216 of 357, suborder 174,
  great group 124, unchanged; subgroup 73 to 75 of 340. ZM004 (Inceptic
  Haplustox), ID032 (Inceptic Hapludox), CO001 (Ustic Palehumults) and
  IN003 (Kanhaplic Haplustults) now agree with ISIS; US009
  (Kandiustalfic Eutrustox, ISIS Rhodic) and ZW011 (Haplic
  Plinthustults, ISIS Typic) no longer do. Kandic horizons within 150 cm
  make BR004, BR007, MZ003, ZW001 and US009 Kandiustalfic Eutrustox and
  CN043, US003 Kandiudalfic Eutrudox. Of the 152 Ultisol and Oxisol
  names, 92 now have an undecided subgroup before the name (75 before):
  Oxyaquic (no days of saturation) 43, Humic 34, Andic 15, Vertic (no
  COLE) 10, Aquic 9, Udic and Aridic (no subclass) 7 each.
- **Canonical fixtures:** no name changes
  ([`make_ferralsol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_ferralsol_canonical.md)
  and
  [`make_latossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_latossolo_canonical.md)
  stay Typic Hapludox,
  [`make_nitossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_nitossolo_canonical.md)
  Rhodic Kandiudox).
  [`make_argissolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_argissolo_canonical.md)
  records no regime and stays “Ultisols”; with a udic regime set (as
  `test-coverage.R` does) it is Typic Kandiudults, no longer Rhodic: its
  kandic horizon starts with the BA (5YR, value 4), and Rhodic needs
  every subhorizon of the upper 75 cm red and dark (p. 333).
- **Tests:** `test-v09423-subgroups-ultox.R` (the KST lists of every
  great group, compounds before their parts, and the tests above);
  `test-v09309-ke009.R` now expects Kandiustalfic Eutrustox (a kandic
  horizon within 150 cm, p. 306), `test-coverage.R` Typic Kandiudults
  (above), and `test-usda-intergrade-subgroups.R`,
  `test-v09147-usda-subgroup-coverage.R` and
  `test-v09149-usda-humic-colour.R` 2126 registered subgroups (2049
  before).

## soilKey 0.9.422

The Alfisol subgroups rebuilt from Keys to Soil Taxonomy, 13th edition
(Ch. 5, pp. 73-117; Hugo, 2026-11-20; audit items R3 to R6, G7, F16,
F17). Each great group has the subgroup list of the KST, in the order of
its key, Typic last, and each subgroup reads its own criteria,
three-valued: TRUE or FALSE where the recorded data decide, NA with the
missing data listed where they do not (an undecided subgroup before the
one assigned gives grade C).

- **Lists** (`inst/rules/usda/subgroups/alfisols.yaml`): 356 subgroups
  in 39 great groups, the names and codes of the KST code list (was 275
  entries): 107 added, 26 removed that the KST does not have
  (e.g. Lithic and Vertic Cryaqualfs, Lithic Paleustalfs, Mollic
  Rhodudalfs; Cryaqualfs, Duraqualfs, Durustalfs, Plinth- and Rhodudalfs
  have only Typic, “provisionally”), and the order of 24 great groups
  corrected, so the compound subgroups (Aquic Arenic, Aeric Vertic,
  Fragiaquic, Arenic Oxyaquic…) come before their parts and are
  reachable. The subgroup codes are the great-group code of the rules
  followed by the letters of the KST code (e.g. JEJZa).
- **New tests** (`R/subgroups-usda-alfisols.R`, `sg_alfisols_*()`), each
  with the Alfisol text; the helpers of other orders are unchanged:
  - Aquic: redox depletions of chroma 2 or less (a g designation, a
    reduced matrix, mottles of chroma 2 or less, or redox features in a
    matrix of chroma 2 or less; reading N10) in the zone of the great
    group: within 75 cm (100 Palecryalfs, 60 Ferrudalfs, 40 Fragiudalfs
    and Fragixeralfs), in the upper 25 cm of the argillic (kandic,
    natric) horizon, or there if it starts within 50 cm and else within
    75 cm (Udalfs, p. 92). It took aquic conditions within 100 cm
    everywhere.
  - Arenic, Grossarenic: loamy fine sand or coarser from the surface to
    the argillic or kandic horizon at 50 cm or more, 50 to 100 cm, or
    100 cm or more, as each great group says. The shared helper read the
    spodic horizon and never passed in an Alfisol (F16).
  - Vertic: cracks and 15 cm of slickensides or wedge-shaped peds within
    125 cm, the slickensides standing for cracks not recorded (reading
    L30), or a linear extensibility of 6 cm, which is undecided where
    COLE is not recorded and the cracks do not decide (it was read as
    0). Chromic: the mixed Ap or upper 18 cm, moist value 4, dry value 6
    or chroma 4.
  - Aeric (Aqualfs): the colours below the A horizon of each great
    group, the dry chroma where the text says “moist and dry” (Epi-,
    Kandiaqualfs; the 10YR branch of Endo- and Glossaqualfs), 40 %
    chroma 3 between the A and 75 cm (Albaqualfs), chroma above the
    fragipan (Fragiaqualfs). It was an ochric epipedon.
  - Mollic, Umbric, Udollic: the mixed upper 18 cm of
    `mollic_epipedon_usda()` (all requirements but thickness, or the
    colour only, as each says; the umbric with base saturation below 50
    %); the dark colour (moist value 3, dry 5) of the Humic, Mollic and
    Umbric Cryalfs and Fragixeralfs and the Aquollic Hapludalfs; value 3
    and 0.7 % organic carbon of the Mollic Xeralfs. Mollic was the full
    mollic epipedon.
  - Fragic: fragic soil properties as recorded (an x designation, a
    fragipan pan), 15 cm (it was a firm rupture resistance, the fragipan
    test).
  - Ultic: base saturation below 60 % at 125 cm below the argillic top,
    180 cm or a contact (Udalfs), below 75 % throughout (Ustalfs,
    Palexeralfs), or in one subhorizon of the upper 75 cm
    (Haploxeralfs); Eutric, Mollic, Xerollic and Ustollic Cryalfs: 50 %
    in all parts to 180 cm, a profile sampled shallower read to its
    deepest layer as an inference (L19).
  - Psammentic, Inceptic (35 cm or less, no contact within 100 cm;
    undecided where the profile or a gap ends the horizon), Lamellic
    (two or more lamellae designated, or 5 cm), Kanhaplic and Kandic
    (CEC under 24 per kg clay in half the argillic horizon), Rhodic
    (upper 75 or 50 cm of the argillic or kandic horizon, dry value;
    L26), Glossic and the tongues of albic materials (E/B, B/E
    designations), Haplic Glossudalfs (glossic horizon under 50 cm),
    Albic and Natric sodium tests, Albaquic and Abruptic clay increases,
    Haplic Durixeralfs and Palexeralfs, Vermic (25 %), Leptic, Salidic,
    Calcidic, Anthraquic.
  - Moisture intergrades: Xeric, and “dry 45 days” (a recorded ustic,
    xeric or aridic regime; undecided on udic) in the Cryalfs; the
    Aridic, Udic, Torrertic, Udertic and Calcidic subgroups of the
    Ustalfs pass when the recorded regime names the intergrade (“aridic
    ustic”, “udic ustic”) and are undecided on “ustic” alone.
- Canonical fixtures:
  [`make_retisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_retisol_canonical.md)
  becomes Aeric Albaqualfs (was Typic Albaqualfs: its Btg, 35 to 90 cm,
  has chroma 4).
- ISIS (974 profiles): 70 names change, all Alfisol subgroups (44 Typic
  and 16 Aeric become another subgroup or Typic; most often Aquic,
  Mollic, Ultic, Vertic, Inceptic, Kanhaplic). Against the ISIS 1999
  names (`cmp.R`): order 216 of 357, suborder 174, great group 124
  (unchanged), subgroup 71 of 340 (was 73). IT015 becomes Mollic
  Haploxeralfs, as in ISIS; ES002 and UY001 become Vertic Palexeralfs
  and Chromic Vertic Albaqualfs (15 cm or more of slickensides or
  wedge-shaped peds, cracks not recorded, L30), PL006 Haplic Glossudalfs
  (a B/E horizon of 13 cm), where ISIS has Typic. Of the 203 Alfisol
  names, 187 have an undecided subgroup before the one assigned (grade
  C): mostly Vertic (COLE not recorded, 162), Vitrandic and Andic
  (volcanic glass, oxalate extracts), Oxyaquic (saturation, L17) and the
  ustic intergrades.

## soilKey 0.9.421

Mollisols and Vertisols after the Soil Taxonomy audit (Hugo, 2026-11-20;
audit section 2.5, items M1 to M9, readings L19 and L27 to L33). Each
test touched is three-valued: TRUE or FALSE where the data recorded
decide it, NA with the missing data listed where they do not.

- **Mollic epipedon** (KST 13th ed., pp. 14-16;
  `mollic_epipedon_usda()`, now in `R/diagnostics-mollisols-usda.R`).
  The upper 18 cm of the mineral soil (less above a contact, petrocalcic
  horizon or duripan) are mixed by a thickness-weighted average whatever
  the designations; the layers below join the epipedon one by one while
  they meet the requirements. Before, only A horizons starting within 5
  cm counted, each alone. Colour: the carbonate rules of item 4 (15-40 %
  CaCO3 with value and chroma 3 or less; 40 % or more with moist value 5
  or less) and 2.5 % organic carbon at moist value 4 or 5 (6a); the
  C-horizon rule (6b) from the moist colours. A dry value not recorded
  is the moist value + 1 only where the moist value is 2 or less, and
  the test is undecided otherwise (L27); the dry-chroma and the
  organic-carbon (1.5 %) stand-ins for colour are gone. Base saturation
  not measured is undecided; the pH and Al-saturation proxies are gone
  (L28). Structure (items 1-3) fails only where the layer is massive and
  harder than moderately hard when dry; FAO “hard” counts as moderately
  hard (L33). Thickness (item 7): 25 cm (loamy fine sand or coarser; no
  diagnostic horizon below and irregular carbon; limits at 75 cm or
  deeper), 10 cm directly above a contact, one-third of the depth to the
  deeper of the carbonate limit and the lower boundary of the argillic
  or cambic horizon (L29) between 18 and 25 cm, or 18 cm. A CaCO3
  equivalent not measured is nil where no effervescence is recorded or
  the pH(H2O) is below 7. The shared WRB `test_mollic_*` helpers and the
  umbric epipedon are unchanged.
- **Mollisols** (pp. 69-70, item I; `mollisol_qualifying_usda()`, now
  called by the order). Item I.1.b (the albic alternative) and item I.2,
  base saturation of 50 % or more to 125 cm below an argillic, kandic or
  natric horizon, 180 cm or a contact. A profile sampled shallower is
  read at its deepest horizon sampled; `evidence$inferences` and a
  warning say “base saturation read at X cm, the deepest horizon
  sampled, as a stand-in for Y cm”, and the name has grade C (L19).
  [`classify_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md)
  lowers the grade for any such inference of a test on the path to the
  name.
- **Pachic** follows the new thickness (50 cm, finer than loamy fine
  sand).
- **Albolls, Aquolls, Rendolls** (pp. 247-248): the criteria of the key.
  Albolls: argillic or natric, the albic horizon as worded, redox
  concentrations, a temperature regime warmer than cryic. Aquolls: aquic
  conditions in the 40-50 cm layer (or above a contact) and sodium, a
  histic epipedon, a calcic horizon within 40 cm, or the colour sets of
  item 5. Rendolls: mollic under 50 cm, no argillic or calcic horizon,
  40 % CaCO3 within or below it, udic or cryic (no contact asked for).
- **Calci-, Pale-, Vermi- Mollisols** (pp. 249, 254, 259, 267-268, 284):
  `calci_mollisol_usda()`, `pale_mollisol_usda()`,
  `vermic_mollisol_usda()`, with the criteria of each suborder in place
  of the calcic horizon and the Paleargid stand-in. Entic Durustolls
  read “no argillic horizon above the duripan”
  (`entic_durustoll_usda()`), not the Spodosol entic test.
- **Vertisols** (p. 69, item F; `vertisol_qualifying_usda()`): a layer
  of 25 cm or more (adjoining horizons) within 100 cm with slickensides
  or wedge-shaped peds; 30 % clay in the upper 18 cm (or the Ap) and in
  every horizon reaching into 18-50 cm (L31); cracks, where none are
  recorded the slickensides standing for them, as the trace notes (L30).
  The linear extensibility path is not part of the order key. The field
  texture class bounds the clay where it is not measured.
  `vertic_horizon(reading = "usda")`, which the SiBCS vertic horizon
  uses, is unchanged.
- **Vertisol suborders and great groups** (pp. 343-350). Aquerts by the
  chroma of item FA; Xererts need a thermic, mesic or frigid regime as
  well as the xeric regime, which stands in for the crack pattern, as
  the recorded regimes do for Torrerts and Usterts (L32). Dystr- by EC
  \< 4 and pH (CaCl2) 4.5 or less, not the base saturation
  (`dystric_vertisol_usda()`; `dystric_subgroup_usda()` stays for the
  Dystr- Inceptisols); Dur- by the duripan; Humicryerts by 10 kg/m2
  organic carbon; Sulfaquerts also by sulfidic materials.
- Canonical fixtures: Phaeozem and Anthrosol become Pachic Hapludolls
  (were Typic Hapludolls); Chernozem and Chernossolo become Pachic
  Hapludolls (were Typic Vermudolls: the transition zone has less than
  25 % worm holes).
- On the 357 ISIS profiles with a 1999 USDA name, soilKey agrees on the
  order in 203 (was 201), suborder 158 (158), great group 105 (104),
  subgroup 48 (48); 103 names change. ISIS Vertisols named Vertisols 27
  of 30 (was 22; IN010, IT011, TH002, TR016, TR018 join; IN012 stays out
  by the 18-50 cm clay); ISIS Mollisols named Mollisols 15 of 31 (was
  19): 15 now have the Mollisol test undecided, mostly by a dry colour
  not recorded at moist value 3 (L27; inferring the dry value always
  would give 23). TR007 and US028 become Alfisols, as in ISIS; KE067
  becomes Pachic Argiustolls (ISIS: Vertic Argiustoll); UY008 becomes
  Typic Hapluderts.

## soilKey 0.9.420

The Alfisols, Ultisols and Oxisols after the Soil Taxonomy audit (Hugo,
2026-11-20; audit section 2.4, items U1 to U3, O1 to O5, G1 to G5, and
readings L18 to L26). The argillic, kandic and oxic horizons follow the
text of Keys to Soil Taxonomy (13th ed.); the Ultisol and Alfisol order
gates and the Pale-, Kandi-, Kanhapl-, Plinth-, Rhod- and Ferr- great
groups read the KST key.

- **The argillic horizon is the KST one** (`argillic_usda()`, pp. 20-21;
  item G1). It was the WRB argic horizon: its texture test, the WRB
  thresholds (6 / 1.4 / 20) where no clay films were recorded, a clay
  increase always, and clay films anywhere in the profile. Now the clay
  increase of the KST (3 % / 1.2 times / 8 %) from the eluvial horizon
  within 30 cm; no increase is needed under a plow layer (Ap) directly
  above or across a lithologic discontinuity (a change of material
  number, Arabic or Roman); 7.5 cm or one-tenth of the overlying
  horizons (15 cm if sandy or made of lamellae); evidence of clay
  illuviation in the horizon itself (clay films, clay bridges, thin
  sections, a t designation, a NASIS argillic horizon). With none of
  these recorded the horizon is undecided (reading L22). No texture test
  and no fluvic exclusion: neither is in the KST. O, A, E, C and R
  horizons and the layer at the mineral soil surface are not part of it.
- **The kandic horizon** (pp. 26-27; reading L23) mixes the upper 18 cm:
  a layer starting above 18 cm is compared, below 18 cm, with the
  weighted clay of the upper 18 cm. Its 5 cm alternative needs an abrupt
  textural change (p. 31), not only an FAO “abrupt” boundary; it is a
  subsurface horizon. No kandic horizon starts below 125 cm unless the
  upper 100 cm are sandy.
- **The oxic horizon is the KST one**
  ([`oxic_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/oxic_usda.md),
  p. 28; item O2), not the WRB ferralic horizon: a subsurface run of
  layers 30 cm thick, sandy loam or finer, apparent CEC of 16 or less
  per kg clay, rock structure under 5 %, not andic; the clay increase at
  its upper boundary is below the kandic limits unless the boundary is
  diffuse (criterion 5). Weatherable minerals are never recorded in most
  data and are then treated as met, as the evidence says (reading L21).
- **The apparent clay** of the oxic (3 x) and kandic (2.5 x) horizons
  and of the Alfisol Pale- test uses the water at 1500 kPa only where it
  is measured by mass (reading L25): ISIS gives it by volume, and its
  reader’s conversion is not used.
- **Rounding** (KST endnote 1, p. 70; reading L24): values are rounded
  to the precision of the limit, half to even, in the clay increases,
  the CEC per kg clay, the base saturation, the clay of the Oxisol order
  (BR004, 39.9 % clay, is a Rhodic Eutrustox, as in ISIS) and the ECEC
  of the Acric taxa.
- **Ultisols** (p. 69; items U1, U2, G5): the USDA argillic or kandic
  horizon (it was the WRB argic one), no fragipan, and a base saturation
  by sum of cations below 35 % at the shallowest of 125 cm below the
  horizon’s upper boundary, 180 cm, or a contact (with a sandy epipedon,
  the deeper of 125 cm below the boundary, at most 200 cm, and 180 cm);
  or a fragipan with its own depth. It took the mean over the argic
  layers and, with no base saturation, a low one inferred from Al
  saturation or pH, which the KST does not have (removed with
  `.bs_low_inferred()` and `.argillic_bs_mean()`). The sum of cations is
  computed where the acidity or CEC at pH 8.2 is recorded; elsewhere the
  NH4OAc base saturation stands in, and the evidence says so (reading
  L18). A profile that ends above that depth takes its deepest sampled
  horizon, recorded as an inference:
  [`classify_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md)
  lowers the grade to C and warns when a test on the path of the name
  carries one (reading L19).
- **Alfisols** (p. 70; item U3): an argillic, kandic or natric horizon,
  or a fragipan with clay films 1 mm thick; no base-saturation test.
  soilKey has no plaggen epipedon test, so that exclusion is not
  applied.
- **Great groups** (items G2, G3). Pale- and Kandi- read the KST: no
  contact within 150 cm and no clay decrease of 20 % from the maximum
  below it (skeletans or, in Palexerults, plinthite waive it), undecided
  on a profile that ends above 150 cm (reading L20); Paleudalfs and
  Paleustalfs add the colour of the lower half of the argillic horizon,
  Paleustalfs and Palexeralfs the petrocalcic and abrupt-increase
  routes, Palexeralfs a base at 150 cm, Palecryalfs the glossic route.
  Kandi- great groups need the same core; Kanhapl- (“other … with a
  kandic horizon”) is reachable. Plinth- great groups need plinthite in
  half the volume (it took 5 %). Rhod- great groups read the upper 100
  cm of the argillic horizon and the dry value (undecided without it,
  reading L26). Ferrudalfs need a glossic horizon and iron nodules (it
  took Fe-DCB of 4 %). The Aqualfs follow the order of the key
  (Plinthaqualfs after Cryaqualfs, Duraqualfs third).
- **Subgroups and suborders.** Ultic Alfisols need a base saturation
  below 75 % throughout the argillic horizon (item G4; 22 lost Ultic in
  the audit). Rhodic Oxisols need every horizon from 25 to 125 cm red
  and dark (item O3). Humic Oxisols and Humults no longer replace a
  missing bulk density by 1.0 or 1.2 g/cm3 (item O4): a mass the known
  layers reach is enough, and the test is undecided when the missing
  densities (up to 2.0 g/cm3) could reach it. Acric great groups read
  the oxic or kandic subhorizons with the apparent ECEC; the Acrudoxic
  subgroups (p. 331) take an ECEC of 1.5 or less per kg clay within 150
  cm (item O5).
- **Canonical fixtures.**
  [`make_ferralsol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_ferralsol_canonical.md)
  and
  [`make_latossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_latossolo_canonical.md)
  are Typic Hapludox (were Rhodic Hapludox: the Bw1 at 65-130 cm has a
  moist value of 4);
  [`make_luvisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_luvisol_canonical.md)
  is Typic Hapludalfs (was Typic Paleudalfs: its clay falls from 38 to
  25 % at 90 cm).
- **ISIS (974 profiles).** 321 names change. 64 Alfisols and 23 Ultisols
  become Entisols, with grade C, because their argillic horizon has no
  recorded evidence of illuviation (reading L22) and no cambic horizon
  passes; 26 Inceptisols become Alfisols and 9 Entisols Alfisols with
  the KST thresholds and waivers. Against the ISIS 1999 names (`cmp.R`):
  order 201 to 206 of 357, suborder 158 to 165, great group 104 to 115,
  subgroup 48 to 59. KE042, CO008, JM001, CN021, CN022, ZW011, IN003 and
  CN028 become Ultisols as in ISIS; CN001, GB002, GB003, GB010 and IT009
  become Alfisols; KE009, KE047, KE040 and BR012 lose Rhodic or Humic.
- **Clay films recorded as none decide** (reading N5, Hugo, 2026-11-21):
  a B horizon not designated t, with clay films recorded as none and no
  clay bridges or thin-section argillans recorded, shows no evidence of
  clay illuviation, so it is not part of an argillic horizon; until then
  it was undecided unless thin sections and COLE were recorded too.

## soilKey 0.9.419

Inceptisols, Entisols and Aridisols after the Soil Taxonomy audit (Hugo,
2026-11-20; audit section 2.3, items I1 to I12, the Oxyaquic fix R2, the
helper fixes F12 and F14, readings L13 to L17 as recommended). Every
test touched is three-valued: undecided (NA, with the missing
attributes) when the missing data could change the answer.

- **The cambic horizon is a USDA function of its own**,
  `cambic_horizon_usda()` (KST 13th ed., pp. 22-23), no longer the WRB
  reading (`.cambic_impl()`, unchanged for the WRB). Layer by layer: 15
  cm of adjoining layers; very fine sand, loamy very fine sand or finer
  (laboratory texture, else the field class through
  `.texture_class_reading()`; a laboratory sand or loamy sand, of no
  known sand grade, is read as coarser than the very fine grade unless
  the field class names VFS or LVFS); soil structure or the absence of
  rock structure (massive and single grain pass, structure not recorded
  is undecided); the evidence of alteration of item 4 (the wet colours
  of 4a, or 4b: higher chroma, value, redder hue or more clay than the
  underlying horizon or an overlying one, an A included as printed, L13,
  or the removal of carbonates or gypsum); not part of the epipedons and
  horizons of item 5; not an Ap. A layer designated A, E or C is not
  cambic (L14). Redox concentrations not recorded are absent.
- **Item K of the Key to Soil Orders in full** (p. 70): K.1 a to e
  (cambic within 100 cm reaching 25 cm; calcic, petrocalcic, gypsic,
  petrogypsic or placic horizon or duripan within 100 cm; fragipan,
  oxic, sombric or spodic horizon within 200 cm; sulfuric within 150 cm;
  cryic or gelic regime and a cambic horizon), K.2 (no sulfidic
  materials within 50 cm, a nonfluid or low-clay horizon between 20 and
  50 cm, and a folistic, histic, mollic, plaggen or umbric epipedon, a
  salic horizon or the sodium path), and not the Wassent condition.
  Fluidity not recorded is nonfluid (L16). Up to v0.9.418 only a cambic
  horizon counted, an undecided one as absent. Aridisol item G.1.c reads
  the same cambic horizon.
- **Entisols** (p. 165): Psamments are keyed before Fluvents (the YAML
  codes stay). Psamments: loamy fine sand or coarser and under 35 % rock
  fragments in all layers of the particle-size control section (was half
  the layers above 100 cm, laboratory only). Fluvents: 0.2 % organic
  carbon at 125 cm or an irregular decrease from 25 cm, a rise of more
  than 0.05 points (L15); no contact within 25 cm; under 50 cm of
  human-transported material; no recorded anthropogenic landform; slope
  under 25 % (not recorded, read as met, as in the Cumulic Mollisols);
  temperature warmer than cryic, or a slope under 5 % or under 15 %
  glass. The fluvic layer origin no longer makes a Fluvent by itself.
  Aquents (LB) read the colour criteria by texture class and the
  dipyridyl test; Fluvaquents (LBF) their own text; Sulfaquents sulfidic
  materials within 50 cm (was the sulfuric horizon).
- **Inceptisol suborders and great groups**: Aquepts (KA, p. 207) need
  aquic conditions with a histic epipedon, a sulfuric horizon, chroma 1
  or less (2 with redox concentrations) or a positive dipyridyl test, or
  the sodium path; Halaquepts (KAC) a salic horizon or ESP 15 in 25 cm
  within 50 cm (was EC 8 dS/m); Eutrudepts (KFF, p. 223) free carbonates
  throughout or base saturation 60 % between 25 and 75 cm (was anywhere
  above 75 cm, and a missing value made a Dystrudept).
- **Oxyaquic** (R2): saturation 20 consecutive or 30 cumulative days,
  read from `water_saturation_days` (or 30 days of flooding); with no
  record the subgroup is undecided (L17). Redox features belong to the
  Aquic subgroups. `oxyaquic_subgroup_usda()` gains `max_depth_cm`
  (default 100).
- **Duripan** (p. 23): cemented in more than 50 % with evidence of
  silica (q designation, a recorded duripan share or pan), not only
  indurated. **Petrocalcic** (p. 28): cemented by carbonates (k,
  calcrete or 15 % CaCO3); silica-only cement is not petrocalcic.
  **Gypsic** (p. 25): the USDA text, with visible secondary gypsum a
  field observation (gypsum_visible_pct or a y designation; not
  recorded, absent). **Sombric** (`sombric_horizon_usda()`, pp. 30-31):
  its six required characteristics; buried and gleyed layers are not
  sombric.
- **Plaggen and anthropic epipedons**: `plaggen_epipedon_usda()` (p. 17)
  and `anthropic_epipedon_usda()` (pp. 12-13), from the recorded
  human-transported material (caret designation, layer origin, anthropic
  material, artifacts); nothing recorded, absent. Used by the cambic
  exclusions, item K.2 and the Aridisol epipedon.
- **Helpers**: `psammentic_subgroup_usda()` no longer passes with no
  texture (`all(na.rm = TRUE)`, F12); `fluventic_usda()` reads the
  layers that overlap 25 to 125 cm (F14) and the organic carbon at 125
  cm.
- On the 357 ISIS profiles with a 1999 USDA name, soilKey agrees on the
  order in 209 (was 201), the suborder in 172 (158), the great group in
  119 (104) and the subgroup in 63 (48). Names that change: BW007 Typic
  Haplustepts, KE024 Typic Torriorthents, KE062 Typic Torripsamments,
  NL014 Aquic Udipsamments, JM006 and NO003 Typic Dystrudepts, NI011
  Typic Durustolls, US026 Typic Natridurids, BR020 Typic
  Quartzipsamments (all as ISIS); the Oxyaquic subgroups become Typic,
  graded C (KE041, ZA021, NL021, NZ001, NZ002, NZ004, NL036, NL005,
  CU010, US016, CO006, ID007, US015, US013, CU016); GB002 Typic
  Eutrudepts and NL007 Humic Eutrudepts (base saturation between 25 and
  75 cm); NL034 Typic Quartzipsamments and NA003 Typic Torripsamments
  (Psamments first); IE009 Typic Udifluvents; ZM001 Typic Humustepts;
  the Sombrihumults CO011, CO012, CO014, ID011, ID036 become
  Haplohumults or Palehumults (the sombric horizon now needs its pH and
  oxalate criteria).
- Canonical fixtures: Fluvisol Typic Udifluvents (was Typic Udorthents),
  Durisol Typic Haplocambids (Typic Torriorthents; its duripan share of
  35 % is not a duripan), Neossolo Litolico Lithic Humudepts (Lithic
  Udorthents: an umbric epipedon over rock is an Inceptisol by item
  K.2), Cryosol Fluventic Haplorthels (Typic: 0.5 % organic carbon at
  125 cm).
- **In an unplowed soil an A may be the cambic horizon** (reading N11,
  Hugo, 2026-11-21; KST p. 22): with no Ap in the profile, an A is read
  by the cambic criteria like a B. 8 of the 974 ISIS profiles change,
  mostly from Orthents or Fluvents to Inceptisols.

## soilKey 0.9.418

Spodosols, Histosols and Gelisols after the Soil Taxonomy audit (Hugo,
2026-11-20; audit section 2.2, items S1 to S13, fix A13 of the Andisols
audit, and readings L5 to L12 as recommended).

- **The spodic horizon is the KST’s own** (`spodic_horizon_usda()`, KST
  13th ed., pp. 31, 38-39); up to 0.9.417 it was the WRB
  [`spodic()`](https://hugomachadorodrigues.github.io/soilKey/reference/spodic.md).
  Spodic materials need pH 5.9 or less and 0.6 % organic carbon, and
  either one of the listed moist colours directly under an albic
  horizon, or a colour of the wider list with pedogenic cementation, 10
  % cracked coatings, Al + 1/2 Fe (oxalate) of 0.50 with half that or
  less in an overlying A or E horizon, or an ODOE of 0.25 with half that
  or less above. The horizon is 85 % spodic materials in 2.5 cm or more
  outside an Ap. A colour, pH, carbon, oxalate extract or ODOE not
  recorded leaves a layer undecided (ODOE: reading L5); cementation and
  cracked coatings are field observations, absent when not recorded, and
  any recorded cementation class counts (L6). The albic horizon is read
  from albic materials (p. 32) in an E horizon; a dry value under 5
  rules it out without the moist colour (L8).
- **Spodosols order, item C of the key (p. 68)**: the plaggen and
  argillic-or-kandic-above exclusions and items C1 to C3 (thickness,
  depth of the upper and lower boundaries, the frigid and cryic cases, a
  directly overlying albic horizon). Item C.3.d(2), no andic soil
  properties in 60 % of the upper 60 cm, is read by
  `.spodosol_no_andic_usda()` when that function exists (the Andisols
  work brings it); until then by a bound (no andic properties where Al +
  1/2 Fe is under 0.4 % or organic carbon is 25 % or more), and is
  otherwise undecided (L7).
- **Aquods** need, besides aquic conditions within 50 cm, a histic
  epipedon or aquic conditions in the albic or spodic horizon (p. 311;
  new `aquod_qualifying_usda()`). **Alorthods** read oxalate iron under
  0.10 % alone in 75 % of the thickness of the spodic horizon (p. 317);
  the Alaquods keep the Al \>= 3 Fe alternative. **Humods** let
  adjoining layers of 6 % carbon make the 10 cm.
- **Entic subgroups of Spodosols** follow the four KST definitions
  (Entic Cryaquods, Haplocryods, Alorthods, and the Haplorthods and
  Fragiorthods, pp. 312-320); `entic_subgroup_usda(rule = )`, and with
  no rule given (the subgroup lists pass none yet) the rule of the
  profile’s great group.
- **Dur- great groups of Spodosols** read the cemented horizon in 90 %
  of each pedon laterally (L9): the recorded share (`duripan_pct`) or a
  suffix m (95 %); a cemented layer with neither leaves them undecided
  (new `cemented_horizon_usda()`).
- **Placic horizon** (p. 30): a recorded thin iron pan, or recorded
  cementation in a Bsm-like layer; 1 mm or more, and under 25 mm only
  where it is or touches spodic materials. Up to 0.9.417 it needed a
  strong or indurated class and was always 0.1 to 2.5 cm.
- **Spodic subgroups** (Psamments, Inceptisols, Gelisols): all three
  items (cementation, Al + 1/2 Fe, ODOE), a horizon 5 cm thick, any
  overlying layer; `psamments = TRUE` adds the Psamments’ depth rule
  (p. 184). Without oxalate or ODOE data the test is undecided (L5), so
  many Psamments and Inceptisols carry it as an ambiguity.
- New `haploplaggic_subgroup_usda()` (a plaggen-like surface 25 to 50 cm
  thick, pp. 17, 313); the subgroup lists still carry `default: false`.
- **Gelisols** (p. 67): permafrost within 100 cm, or gelic materials
  (new `gelic_materials_usda()`: cryoturbation or segregated ice) within
  100 cm and permafrost within 200 cm; up to 0.9.417 the WRB cryic
  conditions. **Permafrost** also reads the frozen suffix f, as the WRB
  does (S10).
- **Histosols** (pp. 7, 67-68): organic soil material is 12 % organic
  carbon; without a measurement an O or H designation reads as organic
  and a measured carbon under 12 % overrides it (L10); 2O1 or 4O1 count.
  Items a to d of the key, the andic exclusion, and item d’s thickness
  over the control section (L11).
- **Folists** need fewer than 30 days of saturation and no drainage
  (p. 199): `water_saturation_days`, a drainage record, an H designation
  (saturated); otherwise undecided. The drainage class is not read
  (L12).
- **Fibrists, Saprists** read the subsurface tier (or the surface and
  subsurface tiers over a 40 cm mineral layer) with the KST fibre
  classes (fibric 3/4, sapric under 1/6), then the von Post index, then
  the suffix i, e, a; Fibrists also exclude sulfuric and sulfidic
  layers. The Fibric, Hemic and Sapric subgroup helpers read 25 cm below
  the surface tier in the control section.
- **Histic epipedon** (p. 14): 20 to 40 cm of organic soil material (60
  for moss or very light material) from the surface, or an Ap mixed to
  25 cm with 8 % carbon, and in both cases saturation for 30 days or
  drainage (fix A13: the Ap path had none). **Folistic epipedon**
  (p. 13): 15 cm of organic soil material or the same Ap, saturated
  under 30 days and not drained.
- **Canonical fixtures.**
  [`make_podzol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_podzol_canonical.md)
  and
  [`make_espodossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_espodossolo_canonical.md)
  become Entic Haplorthods (a sandy spodic horizon of 7.5YR 3/4: chroma
  4 in its upper 2.5 cm);
  [`make_histosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_histosol_canonical.md)
  becomes Typic Haplohemists (its drained mire is no Folist) and
  [`make_organossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_organossolo_canonical.md)
  Terric Haplohemists (no saturation record; Folists undecided).
- **ISIS** (357 profiles with a 1999 name): order 201 (unchanged),
  suborder 158, great group 104 to 105, subgroup 48 to 49; 22 of the 974
  names change. US017 becomes Typic Aquiturbels (as ISIS); US027, BE003
  Typic Durorthods (ortstein m); NO002 Typic Placorthods; MY052 Typic
  Haplorthods; NL033 (10YR 4.5/4, no spodic colour) and RO011 leave the
  Spodosols; FI004 and NL032 are undecided Spodosols (no moist colour;
  no albic or andic data) keyed on to Spodic Quartzipsamments; HU018,
  HU019, GL003, NL049, NL051, NL052 and CO013 become Histosols by their
  measured organic carbon (CO013 should go undecided with the Andisols’
  andic test); RU002, GB008, FR010, CL002, NL050 become Spodic
  Psamments; SY002 becomes Typic Hapludalfs (an undescribed layer under
  its Ap leaves the histic and folistic epipedons, hence the Aridisols’
  ochric test, undecided).

## soilKey 0.9.417

The Andisols and the andic tests of the USDA key, after the Soil
Taxonomy audit (Hugo, 2026-11-20; audit section 2.1, items A1 to A13,
readings L1 to L4). Every test touched is three-valued: a measurement
not recorded leaves it undecided (NA) and listed when it could change
the answer.

- **Andic soil properties** (KST 13th ed., p. 32) are tested per layer
  as the text has them: less than 25 % organic carbon, and item 2 (bulk
  density 0.90 or less, phosphate retention 85 % or more, Al + 1/2 Fe
  2.0 % or more) or item 3 (30 % or more of the fine earth 0.02 to 2.0
  mm, phosphate retention 25 % or more, Al + 1/2 Fe 0.4 % or more,
  volcanic glass 5 % or more, and 15.625 (Al + 1/2 Fe) + glass of 36.25
  or more). A value not recorded failed the layer up to 0.9.416; it now
  leaves it undecided. Phosphate retention not measured is undecided
  (L1). Where the bulk density is not measured, a pH in NaF of 9.5 or
  more in a carbonate-free layer stands in for it, named in `notes`
  (L2). Item 3a reads `particles_002_2mm_pct`, else sand 30 % or more
  passes and sand + silt under 30 % fails.
- **The Andisol window** (order key item D, p. 68) starts at the mineral
  soil surface or the top of an organic layer with andic soil properties
  and stops at 60 cm or at a shallower densic, lithic or paralithic
  contact, duripan or petrocalcic horizon; up to 0.9.416 it ran from the
  soil surface to 60 cm. The Vitrands (pp. 117-118) use the same window
  and denominator; their 1500 kPa value is `water_content_1500kpa`, and
  the undried criterion is tested where `water_content_1500kpa_undried`
  is recorded (L4).
- **Spodosols, item C.3.d** (p. 68): a spodic horizon with andic soil
  properties in 60 % of the Andisol window and no directly overlying
  albic horizon no longer makes a Spodosol; undecided andic properties
  leave the Spodosol undecided (new internal
  `.spodosol_no_andic_usda()`).
- **Udands in the order of pp. 125-126**: Placudands, Durudands,
  Melanudands (DHC), Hydrudands (DHD), Fulvudands, Hapludands. The Hydr-
  great groups (Hydrocryands, Hydrudands; pp. 121, 126) test 100 % by
  weighted average on undried samples over 35 cm (or 60 % of the depth
  to a contact), new `hydric_great_group_andisol_usda()`; up to 0.9.416
  they used the 70 % test of the Hydric subgroups. Only
  `water_content_1500kpa_undried` is read: a value of unknown sample
  state leaves the test undecided (L4).
- **The Fulv- great groups** (pp. 121, 126) test the depth, thickness
  and organic carbon of a melanic epipedon (6 % weighted, 4 % in each
  layer, 30 cm within 40 cm starting within 30 cm of the top).
- **The melanic epipedon** (p. 14) reads the andic soil properties of
  p. 32 (it had bulk density and phosphate retention only), no longer
  needs an A or O designation, and counts 30 cm within a 40 cm span.
  soilKey records no melanic index, which stays untested.
- **The Dur- great groups** (pp. 117, 121, 124, 125, 132) need a
  coherent, pedogenically cemented horizon within 100 cm in 75 % or more
  of each pedon (`duripan_pct`, the ISIS continuity share), new
  `duric_great_group_andisol_usda()`; they used the 90 % thickness rule
  of the Spodosol Duric subgroups.
- **Subgroup helpers.** Thaptic needs the lighter, poorer horizons above
  the buried dark layer (10 cm or more, value 1 unit higher, carbon 1 %
  lower) and the full mollic colours. The Ultic subgroups of the
  Andisols (new `ultic_andisol_usda()`) need base saturation under 35 %
  throughout the upper 50 cm of an argillic or kandic horizon within 125
  cm (p. 129). Humic takes the melanic epipedon too where the KST says
  “melanic, mollic, or umbric” (Durustands, Haplustands, Udivitrands,
  Ustivitrands, Vitrixerands; p. 134). Andic, Vitrandic and Aquandic
  subgroups of the other orders (e.g. p. 225) count only the part of a
  horizon within 75 cm of the mineral soil surface; the cinder branch of
  Vitrandic needs the cinders (`pyroclastic_fragments_pct` more than 66
  % of fragments over 35 %), not any coarse fragments; Aquandic takes
  the vitrandic branch too; a value not recorded leaves them undecided.
- Subgroup YAML (minimal): the Hydrudands and Melanudands lists swap
  codes (DHD, DHC), the Ultic subgroups call `ultic_andisol_usda`, and
  five Humic subgroups pass `melanic: true`. The lists themselves are
  rebuilt in a later release.
- Canonical fixtures: the Andosol becomes Vitric Melanudands (was
  Thaptic Hydrudands; Melanudands come first, and its 1500 kPa values
  are not on undried samples). No other fixture changes.
- ISIS, 357 profiles with a 1999 USDA name: 31 of the 32 Andisols are
  now undecided at the order (no phosphate retention or glass measured),
  KE035 fails on its own data; with Andisols undecided the key goes on
  and names the next order with grade C. Agreement: order 198 (was 201),
  suborder 156 (158), great group 104 (104), subgroup 48 (48). Fifteen
  names change: CO013 (Typic Haplohumods to Typic Sombrihumults, C.3.d),
  RO011, FI004 and NL033 leave the Spodosols (C.3.d undecided), SY002
  and SY003 leave the Aridisols (a melanic epipedon below 23 cm cannot
  be ruled out: no colour or carbon recorded), and KE034, KE038, KE039,
  EC020, JP002, ID021, ID019, US006 and EC002 take an Andic subgroup (pH
  NaF of 9.5 or more in place of the bulk density, not measured; reading
  L2). ID019 is an Andic Haploperox in ISIS.
- **A dried 1500 kPa value of 100 % or more counts for the Hydr- great
  groups** (reading N14, Hugo, 2026-11-21): drying lowers the retention
  of these soils, so such a value is a lower bound of the undried one;
  under 100 % it stays undecided (L4).

## soilKey 0.9.416

The ISIS reader after the Soil Taxonomy audit (Hugo, 2026-11-20; audit
section 2.7, items B1 to B5). The reader reads more of what ISIS
records; no key changes, apart from a field texture class read where the
laboratory texture is missing.

- **New horizon column `texture_class_usda`**: the texture class of the
  fine earth as estimated in the field, in the USDA class names the
  FAO (2006) guidelines adopt (S, LS, SL, L, SiL, Si, SCL, CL, SiCL, SC,
  SiC, C and the sand grades; codes or words). ISIS
  `textureClassesFao2006Small` is read into it. Where a layer has
  neither clay nor sand measured, the texture tests read it: the WRB
  argic, cambic and ferralic horizons (sandy loam or finer; the USDA
  cambic and argillic reach them through the same test), the Psamments
  (KST 13th ed., p. 165) and the Psammentic subgroups (loamy fine sand
  or coarser). A new internal helper, `.texture_class_reading()`, also
  gives “very fine sand, loamy very fine sand or finer” (the KST cambic,
  p. 22). FAO’s S (sand, unspecified) and US (unsorted sand) have no
  sand grade, so the tests that hinge on the grade stay undecided for
  them. Most of the ISIS profiles with no laboratory texture, until now
  all Entisols, now reach the cambic horizon and become Inceptisols.
- **Chroma 0.** ISIS codes no chroma 0, so “7.5YR 2/0” lost its chroma:
  a layer with a hue and a value and no chroma takes the chroma 0 of the
  colour written whole of the same hue (22 layers in KE067, KE066,
  ZW007, NL048, NL049, NL051, NL056, NL057), and the neutral hue N has
  chroma 0.
- **Base saturation without Ca.** Where Ca is not recorded and ISIS’s
  sum of bases is the sum of the Mg, K and Na recorded (48 calcareous
  layers of US013, US014, US015, US016, US022, US023, US024, US025,
  US026, and one of KE015), no base saturation and no ECEC are
  calculated; they stay undecided, and a note says so. No name changes
  with it, nor with 100 % in the calcareous layers.
- **Sand** is 100 - clay - silt where only those two are given, as silt
  already was. The USDA name changes in ES001, ES002, ES008, ES010,
  ES011, PE019, SE015 and SE017 (ES002 Ultic Haploxeralfs; ISRIC: Typic
  Palexeralf), the WRB name in BW002 and ES011.
- **ODOE**, the optical density of the oxalate extract
  (`opticalDensityOxalate`), into `odoe`.
- **Peat decomposition** (`organicMattterDecomprate`) of an O or H
  horizon into `von_post_index`, inside the range of its class: nil H1,
  slightly H3 (fibric), moderately H5 (hemic), highly H8 (sapric).
- **Duripan share.** A recorded duripan (`pansKind` D) is cemented in
  the middle of the FAO (2006) class of its continuity
  (`cementCompactContinuity`): broken 25 %, discontinuous 70 %,
  continuous 95 %; with no continuity recorded, the m of its designation
  reads 95 %. A q and m designation with no pan recorded stays unknown,
  as before. US011 becomes Typic Durixeralfs (ISRIC: Abruptic
  Durixeralf).
- Not read: ISIS records worm channels only as a kind of biological
  feature, with no volume, so `worm_holes_pct` stays unknown; its two
  silt fractions (fine and coarse silt, likely 2-20 and 20-50 um) serve
  no test, since the 0.02-2 mm fraction of the Soil Taxonomy is the one
  whose volcanic glass is counted and ISIS has no glass counts.
- On the 357 ISIS profiles with a 1999 USDA name, soilKey agrees on the
  order in 203 (was 198), the suborder in 146 (143), the great group in
  92 (88) and the subgroup in 41 (40); 103 names change. WRB 2022: 299
  Reference Soil Groups agree with ISRIC (was 298; ES011 becomes a
  Calcisol) and six names change (BW002 Sodic, KE066 and ZW007 by chroma
  0, US026 and NI010 by the duripan). No canonical fixture changes name
  in either key.

## soilKey 0.9.415

The USDA key: undecided tests and the soil regimes, after the Soil
Taxonomy audit (Hugo, 2026-11-20; decisions P1 (c), P2 (a), P3 (a),
reading L34 and R1).

- **Undecided tests are recorded at every level.** The key goes on past
  a test whose data are missing, as before, but every taxon tested
  before the one assigned at the order, suborder, great group and
  subgroup levels whose result is NA is now in `$ambiguities`, with its
  `level`; `$missing_data` collects from every level. Up to 0.9.414 only
  the order level was read.
- **A name reached past an undecided test has grade C.** It holds only
  if the undecided tests fail, so it is inferred by elimination: the
  evidence grade falls from A or B to C and a warning names the tests.
  When no taxon of a level passes and some are undecided, the level is
  not named and the name stops at the level above.
- **The regimes are read only from the record** (KST 13th ed.,
  pp. 47-55). With no `soil_moisture_regime` or
  `soil_temperature_regime` recorded, every regime test is undecided and
  lists the site field as missing; up to 0.9.414 it was FALSE, so the
  key fell silently into the udic catch-all of 11 orders. Taxa keyed as
  “Other” in the KST (Udalfs, Udepts, Udolls, Udox, Udorthents, …) are
  still reached, past the undecided regime taxa, with grade C. The gelic
  test reads the recorded regime too (pergelic is read as gelic), and
  permafrost still passes it.
- **“ud” covers udic and perudic** (p. 48). Ultisol suborders follow the
  key of p. 321: Udults need a udic or perudic regime, Ustults ustic,
  and Xerults are named only with a xeric regime recorded (L34); with no
  regime the suborder is not named. **Ustox and Ustifolists** take an
  ustic or xeric regime (pp. 295, 199). **Perox** asks for the perudic
  regime itself (a one-line change of its test; it took any udic
  Oxisol).
- **The family temperature class is not inferred by default.**
  `classify_usda(infer_temperature = )` and
  [`classify_usda_family()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda_family.md)
  now default to `FALSE`: with no regime recorded the family has no
  temperature class (no “iso” from latitude). Asked for, the class is a
  suggestion from latitude and elevation; it lowers the grade to C and
  adds a warning.
- **[`key_trace_table()`](https://hugomachadorodrigues.github.io/soilKey/reference/key_trace_table.md)
  calls an NA test “undecided”** (it said “indeterminate”) in every
  system, and so do [`print()`](https://rdrr.io/r/base/print.html), the
  reports and the Shiny app.
- **Canonical fixtures.** None records a regime but four aridic ones, so
  43 of the 44 now carry grade C. The four Ultisols lose their suborder:
  [`make_acrisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_acrisol_canonical.md),
  [`make_alisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_alisol_canonical.md)
  and
  [`make_nitisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_nitisol_canonical.md)
  (Typic Paleudults) and
  [`make_argissolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_argissolo_canonical.md)
  (Rhodic Kandiudults) are now “Ultisols”; the other names do not
  change.
- **ISIS (974 profiles).** 56 names change: 15 Ultisols without a regime
  lose their suborder (CO015 and TR004 in the 1999 set), 39 Oxisols move
  between Perox and Udox with the perudic test, IT006 (xeric) becomes
  Rhodic Eutrustox, and AU022 (pergelic recorded) Oxyaquic Gelorthents.
  596 profiles now have grade C and 601 carry USDA ambiguities (442
  before, order level only). Against the ISIS 1999 names: suborder 143
  to 155 of 355, great group 88 to 100, subgroup 40 to 47, order
  unchanged at 198.

## soilKey 0.9.414

The WRB 2022 Histosol qualifiers, after the qualifier audit (Hugo,
2026-11-19).

- **The folic and histic horizons are told apart as Chapter 3 words
  them** (p. 46 and 48). Organic material on a site recorded as
  artificially drained, or saturated for 30 days or more, is histic;
  under 30 days and not drained it is folic; with neither recorded,
  neither is decided, so Folic, Histic, Ombric and Rheic are not given.
  The canonical Histosol, a drained mire, was named Folic and Ombric at
  once and is now a Drainic Sapric Histosol (Dystric).
- **Floatic** needs floating organic material recorded (new site field
  `floating_organic_material`, or a floating mat named in the landform),
  not a low bulk density.
- **Ombric and Rheic** need a histic horizon and a recorded water
  supply, in place of the pH: the new site field `mire_water_supply`,
  then the peat type of the upper histic layers (a high moor is fed by
  rainwater, a low moor by groundwater; Hugo, 2026-11-19), then a raised
  bog or a fen named at the site.

## soilKey 0.9.413

The WRB 2022 redox and other qualifiers, after the qualifier audit
(Hugo, 2026-11-19).

- **Stagnic** finds any layer of adjoining horizons, 25 cm thick and
  starting within 75 cm, that has 25% of redox features. It averaged the
  whole run, so a weaker horizon below hid one that met it (ISRIC’s
  ID004, CU011). A mottled horizon with nothing described below it has
  no reduced layer there. Mottles whose recorded colours show none of
  the contrasts of stagnic properties (Chapter 3.2.14, p. 81) are not
  stagnic; MZ007 leaves the Planosols for this reason. The header of the
  redox reading now says what it reads.
- **Reductigleyic** no longer leaves a mottled layer that is not gleyic
  undecided.
- **Albic asks criterion 2 of the albic horizon**, so the claric colours
  inside an argic or natric horizon are no longer Albic (BW005, MZ007).
- **The Cambic qualifier sets claric layers aside** (p. 129).
- **Calcaric asks the laboratory and the field reaction to agree** where
  both are recorded (Hugo, 2026-11-19), and an undecided calcic or
  petrocalcic horizon that cannot start within 100 cm no longer holds it
  back (ES019, PE009).
- **The ISIS reader** reads the FAO 2006 concretion fields (GE005 is
  Ferric) and keeps the grade and size of the second structure, which
  Grumic reads (CU009, ES018).
- **A field observation that nobody recorded is absent.** A qualifier
  left undecided by one is read again with it absent: mottles, coarse
  fragments, nodules, desert pavement, animal pores, cementation, the
  HCl reaction and a groundwater table. Colours, structure, texture and
  boundaries not recorded, and laboratory values not measured, stay
  undecided (Hugo, 2026-11-19). Fragic, Plaggic, Dolomitic, Fractic and
  Greyzemic are no longer undecided for want of a field record. Five
  Ferralsols gain Ferritic and ten profiles Chernic.
- **Haplic** is given, as before, when no principal qualifier applies.
  The principal qualifiers left undecided are now named in the result
  (`$qualifiers$undecided_principal`) and when printed, and what would
  decide them is listed in `$missing_data`.

## soilKey 0.9.412

The WRB 2022 qualifiers of clay, the argic horizon and colour, after the
qualifier audit (Hugo, 2026-11-19).

- **Rhodic and Chromic** read the part of each horizon inside 25-150 cm
  from the mineral soil surface and ask for one run of adjoining
  horizons of 30 cm or more. A red Bt starting at 15 cm was left out,
  and a layer starting at 150 cm counted whole.
- **Evidence of soil formation** (cambic criterion 3.b) is sought
  against any overlying mineral layer, not only the next one, so the
  lower part of a uniform red B is compared with the A. The Cambic
  qualifier now asks for this evidence too (Hugo, 2026-11-19).
- **Profondic follows the WRB text**: the clay does not drop by 20% or
  more from its maximum within 150 cm. It is undecided when the
  description stops above 150 cm, and not met over a limiting layer
  above that depth.
- **Differentic reads the clay increase as
  [`argic()`](https://hugomachadorodrigues.github.io/soilKey/reference/argic.md)
  does**: a lithic discontinuity, a plough layer directly above or a
  transition over 15 cm rules it out.
- **Geric** takes the ECEC, or the bases plus the exchangeable acidity,
  as an upper bound when a base or the Al is not recorded, and the ISIS
  reader now reads the exchangeable acidity (`acidityExc`).
  **Hypergeric** (p. 135) replaces Geric where it applies.
- An abrupt textural difference with a clay content not recorded is
  undecided, and Cutanic also reads a natric horizon.
- No reference soil group and no canonical profile name changes. On the
  ISIS profiles, Rhodic now agrees with ISRIC in 29 profiles (18
  before).

## soilKey 0.9.411

The WRB 2022 andic and humus qualifiers, after the qualifier audit
(Hugo, 2026-11-19).

- **Aluandic and Silandic** split the layers with andic properties by
  the silicon in oxalate extract, below or from 0.6%, with 15 cm of each
  (Chapter 5, p. 128 and 146). They took an aluminium to silicon ratio
  that is not in WRB 2022, so every Andosol was Aluandic. With
  specifiers, both are named when they apply at different depths
  (Chapter 2.1, p. 24-25).
- **Eutrosilic** asks for 30 cm of andic layers with at least 15
  cmol(c)/kg of exchangeable bases, and no longer for Silandic (p. 133).
- **Protospodic** takes no threshold from a lowest Al_ox of 0 above
  (p. 147).
- **Mulmic material** reads all its criteria: mineral material with at
  least 8% organic carbon, a single grain or fine blocky structure,
  chroma 2 or less, and a drained organic origin, either organic
  material below it or a record of artificial drainage (Chapter 3.3.12,
  p. 90). The Mulmic qualifier needs 10 cm of it from the mineral soil
  surface (p. 141). The dark topsoils of Andosols were mulmic before.
- **Hyperhumic** (p. 137) and, through the table of optional
  subqualifiers, Profundihumic replace Humic where they apply. Humic is
  not named next to Profundihumic or Hyperhumic.
- **Humic and Ochric are decided** where the carbon a horizon lacks
  could not change the answer, mineral material holding less than 20%.
  Ochric is the weighted average of the upper 10 cm of the mineral soil
  (p. 142).
- **The mollic and umbric horizons read criterion 4**: at least 0.6%
  more organic carbon than a dark parent material in the same material
  (p. 52 and 70).
- **A layer whose recorded colour already meets criterion 3a** with 1.5%
  organic carbon or more counts as dark when part of its colour is
  missing (Hugo, 2026-11-19).
- **The chernic horizon reads unrecorded coarse fragments as none**
  (p. 40), a field observation not recorded being absent.
- On the ISIS profiles with a 2022 ISRIC name, the same reference soil
  group goes from 296 to 299. The canonical Andosol, Histosol and
  Organossolo lose Mulmic.

## soilKey 0.9.410

The WRB 2022 base status, after the qualifier audit against ISRIC’s
names (Hugo, 2026-11-19).

- **The depth range of Dystric, Eutric and their subqualifiers.** They
  read the mineral layers from 20 cm of the mineral soil surface to 100
  cm or to a limiting layer, as Chapter 5 states (p. 131-133). The range
  ran 20-100 cm from the soil surface, so a rock at 80 cm counted as
  missing data. In Histosols they read the pH of the organic material
  within 100 cm of the soil surface.
- **Exchangeable Al and bases compared allowing for the binary error of
  the summed cations.** 0.4 + 0.3 + 0.1 is no longer less than 4 x 0.2
  (ISIS ZW009).
- **Magnesic needs one continuous layer** at least 30 cm thick within
  100 cm, or the major part above a limiting layer starting above 60 cm
  (p. 140). Separate horizons were added together, with their depth
  below 100 cm.
- **Oligoeutric** (p. 133): exchangeable bases at least equal to the
  exchangeable Al but under 5 cmolc per kg of clay.
- **The optional subqualifiers are used** (Chapter 2.3, rule 1, p. 26),
  in every reference soil group, as WRB recommends for naming soils:
  Hyperdystric for Dystric, and Oligoeutric, then Hypereutric, for
  Eutric. If a preferred subqualifier cannot be decided, the qualifier
  stays. A table in the name builder lists each qualifier with its
  subqualifiers in order of preference.
- On the 482 ISIS profiles with a 2022 ISRIC name, 186 names change and
  no reference soil group does. 11 of the 44 canonical profiles change
  from Eutric to Hypereutric or Oligoeutric; the canonical Ferralsol is
  now a Geric Rhodic Ferralsol (Clayic, Epic, Oligoeutric, Humic).

## soilKey 0.9.409

- **A printed result lists only its qualifiers.**
  [`print()`](https://rdrr.io/r/base/print.html) on a WRB 2022 result
  also printed the reasoning kept for every qualifier tested (`TRUE`,
  `FALSE`, `NA` and the names of missing attributes), and on an HSCS
  result the table that gives the status of each subtype and variety.
  The line now shows the names alone, for example “Geric, Rhodic,
  Clayic, Epic, Eutric, Humic”. The reasoning stays in
  `$qualifiers$trace` and `$qualifiers$trace_supplementary`, and the
  table in `$qualifiers$status`.

## soilKey 0.9.408

The ISIS reader, after questions from ISRIC (Hugo, 2026-11-18).

- **`read_isis(all = TRUE)` reads the whole collection.** Reading
  country by country leaves out the 22 profiles ISIS records with no
  country. A warning names the profiles that come with no horizons to
  classify (31 of the 974); they stay in the result.
- **Profile codes keep their small letter.**
  [`read_isis()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_isis.md)
  turned every code into capitals, so BT001a, ID049a, ID050a and NL043a
  were never found.
  [`read_isis()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_isis.md)
  also warns when `max_profiles` is shorter than the list of codes it is
  given.
- **The alternative fields of a layer.** Where the first field is empty,
  the reader now takes the same observation from its alternative, and
  the provenance names the field: the Munsell colour written whole
  (`colourMoistMatrix`, `colourDryMatrix` and their second entries), the
  second entry of the structure grade, type and size, of the mottle
  contrast and size and of the hardness and size of the inclusions, and
  the coatings of clay, clay and sesquioxides or clay and humus as clay
  films where no cutans are recorded.
- **The organic matter of ISIS is not read as organic carbon.** `orgm`
  is a loss on ignition. In the 1,064 layers that have both,
  `orgm / orgc` runs from below 0.2 to above 11, and is between 1.6 and
  1.85 in only 49 of them; in NG001 it doubles between the surface and
  120 cm. Divided by 1.724 it would be a carbon content the data do not
  support.
- **A failed request is tried again.**
  [`read_isis()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_isis.md)
  tries each request three times before it stops and returns what it has
  read.
- **[`benchmark_isis()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_isis.md)
  says what it scored.** A message gives the profiles scored against
  ISRIC’s names of 2022 and those left out, by edition; the attribute
  `"wrb_editions"` holds the same counts as a table.
- **The edition of ISRIC’s WRB name is easier to see.**
  `site$reference_wrb_cited` gives the latest name with its publication
  year, and `site$reference_wrb_all` every edition ISRIC gives the
  profile, newest first. `site$reference_wrb_full` stays the name alone.
  [`benchmark_isis()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_isis.md)
  still scores only the names of the 2022 edition.

On the 974 ISIS profiles, 4 WRB names change, 3 of them at the Reference
Soil Group: GE008 (ISRIC 2022: Luvisol) from Cambisols to Luvisols,
GE004 (2015: Acrisol) from Cambisols to Alisols, CL001 (2015: Luvisol)
from Regosols to Cambisols. WRB agreement with ISRIC’s names of 2022
goes from 295 to 296 of 481 (61.3 to 61.5 %). The USDA order changes for
2 profiles and its agreement stays 358 of 748. The ISIS benchmarks of
the FAO-Unesco legends, the CST and KA5 do not change.

## soilKey 0.9.407

The CST spodic horizon and the O layers of the 1974 H horizon, reviewed
after the ISIS benchmark of 0.9.406 (Hugo, 2026-11-13). The readings are
in `inst/rules/cst2001/readings.yaml` and
`inst/rules/fao1974/readings.yaml`.

- **CST: a hard dry consistence is no cementation sign of the spodic
  horizon.** Away from an albic horizon, the colours of spodic materials
  need one more sign, and a cementation was one of them. The cementation
  was read from the cementation class or from a dry rupture resistance
  of very hard or more, which ISIS records as the dry consistence of the
  soil mass. A clayey Bt that is very hard when dry is not cemented, so
  for the spodic sign only the cementation class counts now
  (`.cst_cemented(rupture = FALSE)`). The other cemented layers of the
  CST (salipan, phosphipan, the contact below the solum, the pans a
  cementation excludes) keep the reading of 2026-11-06.
- **CST: the colours alone below an E layer ask for an albic horizon in
  its run.** The colours alone made spodic materials directly below an
  albic horizon or any layer designated E. An E whose recorded colours
  are not albic (10YR 5/6 over a 5YR 5/6 B) no longer lets the colours
  decide: the E counts when the run of E layers it closes (E, EB) holds
  an albic horizon or leaves it undecided (colours not recorded). A
  Humic Podzol with an albic E, then an EB that is not albic, then the
  Bhs, keeps its spodic horizon.
- **FAO 1974: an O with a suffix of decomposition takes the drainage of
  the site.** The H horizon is organic and saturated; a layer designated
  O was read as unsaturated (the O of p. 21). An O with the suffix a, e
  or i (USDA, FAO 2006) or f, m or h (Canada, New Zealand) is written in
  a notation where O is any organic layer, so it now takes the drainage
  of the site like an undesignated layer (poorly drained: saturated;
  well drained: not; not recorded: undecided). An O without a suffix (O,
  O1, O2) stays unsaturated.

On the 974 ISIS profiles the CST Spodosols go from 20 to 13, and the 13
are all ISRIC Podzols. The 7 that leave: BW001 (Luvisol) to Typic
Ferri-Ustic Argosols, GR013 (Luvisol) to Typic Hapli-Udic Argosols,
RO008 (Planosol) to Mottlic Hapli-Udic Argosols, BR002 (Lixisol) to
\[Other Ferralosols\], CR003 (Gleysol) to Typic Hapli-Orthic Gleyosols,
by the cementation; TR004 (Alisol) to Red Acidi-Udic Argosols and US002
(Acrisol) to Mottlic Argi-Udic Ferrosols, by the E layer. The FAO legend
of 1974 changes one ISIS profile: GB006 (a Placic Podzol with a 5 cm Oi
and no drainage recorded) adds the Histosols to its undecided
candidates.

The fixtures: under the legend of 1974 the canonical Histosol keys as
Dystric Histosols (was Eutric Regosols), the CST organic examples A1 and
A2 as Gelic and Eutric Histosols (were Gelic and Eutric Regosols), the
NZSC organic example as Dystric Histosols (was Eutric Fluvisols), and
the CSSC organic example (no drainage recorded) adds the Histosols to
its candidates. Of the 6,205 names of the 365 fixtures under the 17
systems, these 5 are the only ones that change; no CST fixture changes.

The offline benchmarks, run at 0.9.406 and at 0.9.407 on the same caches
(2026-11-14), give the same figures; the reports differ only in the
version and in the GB006 candidate above. ISIS FAO-Unesco (`fao_isis.R`,
814 profiles): grouping 1974 38.7 % (unit 20.9 %), 1988 31.6 % (unit
20.5 %). ISIS CST (`cst2001_isis.R`, the profiles from China): orders 26
of 50 (52.0 %), suborders 22 of 49, groups 14 of 49; the 7 profiles that
left the Spodosols are not Chinese. ISIS KA5 (`ka5_isis.R`): classes 4
of 16, types 3 of 15. WoSIS FAO-Unesco (`fao_wosis.R`, 5,861 profiles):
as in 0.9.406.

## soilKey 0.9.406

FAO-Unesco legends of 1974 and 1988 on the ISIS reference profiles: why
the Andosols were never recognised (0 of 51 labels of 1974, 0 of 46 of
1988), and three readings that follow from it (Hugo, 2026-11-13), in
`inst/rules/fao1988/readings.yaml` and
`inst/rules/fao1974/readings.yaml`.

- **The ISIS reader reads the lithology ISIS records.** The parent
  material (`site$parent_material`) was `lithologyParmat` only, which
  most profiles record as “Unconsolidated and unspecified deposits”. It
  is now every lithology field, joined by “;”: `lithologyParmat`,
  `lithologyParmat2`, the deposition (`lithologyParmatDeposition`,
  `lithologyParmatDeposition2`, such as “Ejecta ash”, “Colluvium”,
  “Residual material”) and the specific lithology (`lithologyParmatXxx`,
  `lithologyParmatXx2`, such as “Basic ash”, “Tuff”, “Limestone”), added
  to the GraphQL query. The water depositions (F fluvio-glacial, M
  marine, L lacustrine) are left out: since 0.9.314 they are the
  `rock_origin` of the layers, and read as text they made the Japanese
  keys take old marine and lacustrine deposits for lowland alluvium.
- **Volcanic parent materials are not alluvial sediments.** The parent
  materials that name volcanic material (ash as a whole word, ejecta,
  pumice, cinders, scoria, lava, obsidian, tuff, ignimbrite,
  pyroclastic, lapilli, beside volcanic and tephra) are a recorded
  origin that is not fluviatile, marine or lacustrine: tephra with
  buried A horizons, whose organic carbon rises with depth, is no longer
  read as fluvic (1988) or as recent alluvial deposits (1974). The
  volcanic material of the andic properties and of the Andosol material
  reads ash as a whole word too, so a slope wash is not volcanic.
- **Gypsum not measured and not named is none.** Where `caso4_pct` is
  not recorded and no electrical conductivity decides, the gypsum of a
  layer is none, flagged `gypsum_not_measured_none_named`, unless the
  record names gypsum somewhere in the profile (`caso4_pct` or
  `gypsum_visible_pct` above 0, a designation with the suffix y, a
  horizon text naming gypsum, a parent material naming gypsum, anhydrite
  or evaporites); then it stays undecided as before. An undecided gypsic
  horizon left “no other diagnostic horizon” undecided for many groups,
  the Andosols among them.

The P retention of the andic properties of 1988 (item 1) stays undecided
where it is not measured: no stand-in (Hugo, 2026-11-13). ISIS measures
neither the P retention nor the volcanic glass, so the 1988 Andosols
remain undecided on ISIS; most 1974 Andosols lack the bulk density of
some layer of the upper 35 cm.

ISIS benchmark (`inst/benchmarks/fao_isis.R`, 814 profiles; 0.9.405 -\>
0.9.406): grouping agreement 1974 37.6 -\> 38.7 % (unit 20.0 -\> 20.9
%), 1988 29.9 -\> 31.6 % (unit 19.3 -\> 20.5 %); fall-throughs 186 -\>
161 and 262 -\> 236; 11 labels gained and 2 lost in 1974, 13 gained and
1 lost in 1988 (the losses were provisional classes that matched while a
group tested before them was undecided). Andosols of 1974: 0 -\> 2 of
51.

WoSIS benchmark (5,861 profiles, weighted; 0.9.405 -\> 0.9.406): FAO
1988 agreement 4.0 -\> 7.1 %, covered 12.2 -\> 19.4 %, firm classes 118
-\> 175; FAO 1974 agreement 10.7 -\> 11.7 %, covered 27.8 -\> 31.0 %,
firm classes 320 -\> 381.

On the fixtures and the examples of every system (730 FAO
classifications), 199 names change: 49 undecided names now decide
(mostly Eutric Regosols, many of them provisional), 140 undecided names
keep fewer candidates, and 10 decided names change: the canonical
Calcisol (Calcaric Cambisols -\> Haplic Calcisols; 1974 Haplic -\>
Calcic Xerosols), the Andosol examples of CPCS and RP 2008 (Humic
Cambisols or Haplic Phaeozems -\> Humic or Mollic Andosols), and the
CPCS isohumic example of 1988 (Haplic Phaeozems -\> Mollic Fluvisols, by
its organic carbon, with no origin recorded).

The other systems on the 974 ISIS profiles, through the parent material
now read: NZSC 41 names (Tephric Recent Soils on ash; Mafic or Melanic
soils on basic rock and limestone), HSCS 84 (mostly the colluvial
qualifier where ISIS records colluvium), CSCJ 27 (Calcaric Dark Red
soils on limestone), CPCS 19 (volcanic and reworked soils), CST 17, KA5
7, SCSJ 1, RP 2008 1, WRB, SiBCS and USDA at most 2; CSSC, ASC, KIDPR
and ZA unchanged. In CST, a recorded parent material that is not
volcanic rules the andic property out (0.9.373), so the spodic horizon
decides: 11 profiles become Hapli-Orthic Spodosols, 7 of them ISRIC
Podzols (MY052, NO002, NL034, FI004, SE015, MY053, NL032) and 4 not
(BW001 and GR013 Luvisols, RO008 Planosol, TR004 Alisol), kept as they
are and listed here for a later review of the CST spodic horizon.

The 1974 canonical Histosol keys as a Regosol: its organic layers (Oa,
Oe) are not read as an H horizon, which asks for saturation, because a
layer designated O is read as unsaturated (the fixture does record very
poor drainage; corrected in 0.9.407). That was already so before 0.9.406
(it was undecided between Solonchaks and Regosols).

## soilKey 0.9.405

FAO-Unesco legends of 1974 and 1988: six readings for profiles that
record little (Hugo, 2026-11-12), after a diagnosis of where the keys
stopped on the WoSIS benchmark (the first grouping left undecided and
the attribute it missed). Each is in `inst/rules/fao1988/readings.yaml`
and `inst/rules/fao1974/readings.yaml`.

- **A layer designated as mineral is not organic material.** A layer
  whose designation names a mineral master horizon (A, E, B or C, a
  transition, with or without a lithological prefix: A1, 2Bt, Csk, AC,
  B/C) is not organic material (1988) and not an H horizon (1974) when
  the organic carbon leaves that undecided, flagged
  `mineral_layer_from_designation`.
- **No organic layer below the deepest layer described.** The Histosols
  no longer stay undecided because a description stops above 80 cm.
- **The spodic B absent from a described profile.** With the chemistry
  undecided, a profile with designations none of whose B layers carries
  the h, s or ir of a spodic B has no spodic B, flagged
  `spodic_b_not_in_the_designations`. A profile with no designation
  keeps the stand-ins.
- **Fluvic properties.** Criteria undecided (organic carbon not
  measured, or a description that stops above 125 cm) and no fluviatile,
  marine or lacustrine origin recorded: absent, flagged
  `fluvic_undecided_no_sediment_origin_recorded_absent`; also the recent
  alluvial deposits of 1974.
- **Plinthite below the description.** The Plinthosols take no plinthite
  below the deepest layer described (`.fao_within(field = TRUE)`,
  flagged `absent_below_the_description`). Continuous hard rock is never
  read so: a description that stops shallow often stops on rock.
- **No free carbonate below pH 7** (was 6.5): without `caco3_pct`, a
  water pH below 7 reads as no free carbonate and not calcareous,
  flagged `no_carbonate_at_ph_below_7`.

WoSIS benchmark (5,861 profiles, weighted; 0.9.404 -\> 0.9.405): FAO
1988 agreement 2.4 -\> 4.0 %, covered 7.7 -\> 12.2 %; FAO 1974 agreement
10.0 -\> 10.7 %, covered 26.0 -\> 27.8 %, firm classes 13 -\> 320. What
still stops the keys is mostly data WoSIS does not serve: Munsell
colours (the mollic A of the Chernozems, Kastanozems and of the 1974
Regosols), the electrical conductivity (Solonchaks), CaCO3 and gypsum,
and base saturation.

On the fixtures and the examples of every system (730 classifications),
33 undecided names now decide, mostly Cambisols, and five 1974 names
change: the canonical Gleysol, Gleissolo and Stagnosol from Gleyic
Cambisols to Eutric Gleysols, the canonical Planosol from Gleyic
Luvisols to Eutric Planosols, the CPCS hydromorphic example from Haplic
Phaeozems to Mollic Gleysols. Two tests of the review of 2026-11-09 that
kept a Bw or Bg profile without spodic chemistry undecided now follow
the new spodic reading.

## soilKey 0.9.404

- **The tests never query ISRIC.** A helper replaces `.wosis_post()`,
  the one door to ISRIC’s GraphQL services (WoSIS and ISIS), with an
  offline stand-in that answers as an unreachable server does, for the
  whole test run. Before, the WoSIS picker of the app (started by the
  module tests) and two tests of the live reader sent real requests to
  graphql.isric.org, so the suite depended on ISRIC and could wait on
  its server. Tests that need a reply mock it themselves; the LIVE tests
  still run with `SOILKEY_TEST_WOSIS_LIVE=true`.
- **Russian notation: “rural” is not Russian.** A value of
  `site$designation_system` that starts with kidpr, rfg, rsc or russia
  still declares the Russian notation, but ru and rus now declare it
  only alone or followed by a digit (RU-2008, rus 2004). Before, any
  value that began with the letters ru did (rural, rubefied).
- **South Africa 1991, Oakleaf:** the reading of a weak, uniform red B
  as an apedal B (V 21; D8) is confirmed (Hugo, 2026-11-12), and the
  AfSP benchmark report now names Oakleaf -\> Hutton as a limit of the
  data, which record no variegation, cutans or origin of the layers.
- No classification changes.

## soilKey 0.9.403

CRAN release: 2026-11-12

- CRAN check time. The CRAN check runs a smoke set of tests: one profile
  through each key of the registry, the fixture tests of the WRB 2022,
  SiBCS, USDA, CSSC and ASC keys, the `PedonRecord` class, the registry
  and
  [`classify_all()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_all.md).
  The full suite still runs wherever `NOT_CRAN` is `"true"` (devtools
  and the GitHub checks).
- The vignettes run their code only where `NOT_CRAN` is `"true"`. The
  vignettes shipped with the package and on the website are built with
  every chunk run; the CRAN check rebuilds them without running the
  code.
- No classification changes.
