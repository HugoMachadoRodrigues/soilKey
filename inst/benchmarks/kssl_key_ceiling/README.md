# The ceiling of the USDA key on KSSL pedons

How far can `classify_usda()` go on the KSSL/NASIS pedons of the
conterminous USA, and what stops it? The key is run on 26,726 KSSL pedons
(CONUS, with coordinates, linked to a NASIS pedon) under several
information scenarios, and each wrong order is traced to its cause in the
first-match key: another order fired first (pre-emption), the true order
failed its criteria, or the true order stayed undecided for want of data.

## Scenarios

| | Input to the key |
|---|---|
| A | KSSL lab data only, strict |
| B | A + NASIS morphology |
| C | B + morphological inference from horizon designations |
| D, E, F | C + temperature, moisture or both regimes read off the record (oracle, upper bound) |
| G, H | C + regimes from PRISM 1991-2020 climate (Thornthwaite / Hargreaves PET) |
| S | only the properties SOLUS100 maps, from the pedon's own lab data, + the H regimes |
| U | S + the lab horizon designations |
| T | S resampled to the SOLUS depth slices (0-5-15-30-60-100-150-200 cm) |
| V | S + NH4OAc base saturation (lab) + moist and dry Munsell colour (NASIS) |
| W | V + structure (type, grade, size); the consistence columns are added too, but the soilKey NASIS loader leaves them empty (see Z5) |
| X | W + clay films |
| Y | X + exchangeable Na and ESP (lab) + the lab horizon designations, with designation inference |
| Z | Y + slickensides (NASIS), COLE, ammonium oxalate Al, Fe and Si, and the bases, CEC and acidity at pH 8.2 (lab; base saturation by sum of cations) |
| Z2 | Z + phosphate retention (New Zealand method) and volcanic glass (grain counts) (lab) |
| Z3 | Z2 + pH in NaF (lab) and the field-moist bulk density where the 33 kPa and oven-dry ones are missing |
| Z4 | Z3 + the share of the fine earth in 0.02-2.0 mm (coarse silt + total sand, lab) |
| Z5 | Z4 + the dry and moist rupture resistance recorded in NASIS (consistence) |
| Z6 | Z5 + the NASIS effervescence with HCl and the KSSL estimated organic carbon where none is measured |
| Z7 | Z6 + the base saturation by sum of cations as a lower bound of the NH4OAc one, where that is missing and the sum gives 50 % or more |
| Z8 | Z7 + the dry Munsell value estimated from the moist one where it is not recorded (moist + 2 below a moist value of 4, moist + 1 above) |
| Z9 | Z8 + the dry Munsell chroma estimated from the moist one where it is not recorded (equal to it; 1 where the moist chroma is 0) |
| Z10 | Z9 + the dry Munsell hue taken as the moist one where it is not recorded |
| Z11 | Z10 + the NASIS field texture class, which the key reads where clay and sand are not measured |
| Z12 | Z11 + the NASIS field estimate of clay (%) where the lab clay is missing |

The SOLUS set is clay, silt, sand, organic C, pH (1:1 H2O), CEC at pH 7,
ECEC, CaCO3, gypsum, EC, SAR, bulk density and coarse fragments. It is a
perfect map: the values are the measured ones, so S, U and T bound from
above what a SOLUS-fed key could reach. The lab gives coarse fragments by
weight, SOLUS by volume. Restriction depth is mapped by SOLUS but not used.

## Results (order level, `results/`)

No-information rate (majority order): 27.6 %.

| Scenario | Order accuracy | Kappa | Suborder | Great group |
|---|---|---|---|---|
| A lab only | 35.9 % | 0.24 | 16.2 % | 9.2 % |
| C + morphology | 56.5 % | 0.47 | 22.9 % | 15.2 % |
| F + recorded regimes (oracle) | 61.3 % | 0.53 | 43.3 % | 29.4 % |
| H + PRISM regimes (Hargreaves) | 60.0 % | 0.52 | 35.6 % | 23.5 % |
| S SOLUS properties | 9.9 % | 0.00 | 5.2 % | 2.4 % |
| T S at SOLUS slices | 9.9 % | 0.00 | 5.1 % | 2.3 % |
| U S + designations | 31.3 % | 0.18 | 19.8 % | 12.6 % |
| V S + base saturation + colour | 10.5 % | 0.01 | 5.7 % | 2.5 % |
| W V + structure (consistence empty) | 26.7 % | 0.15 | 11.2 % | 4.6 % |
| X W + clay films | 43.4 % | 0.32 | 23.2 % | 14.7 % |
| Y X + exchangeable Na + designations | 54.0 % | 0.45 | 31.9 % | 20.4 % |
| Z Y + slickensides, oxalate, BS by sum | 56.3 % | 0.48 | 33.5 % | 21.3 % |
| Z2 Z + phosphate retention + volcanic glass | 56.5 % | 0.48 | 33.6 % | 21.4 % |
| Z3 Z2 + pH NaF + field-moist bulk density | 56.6 % | 0.48 | 33.6 % | 21.4 % |
| Z4 Z3 + 0.02-2 mm fraction | 56.6 % | 0.48 | 33.6 % | 21.4 % |
| Z5 Z4 + NASIS rupture resistance | 56.7 % | 0.48 | 33.6 % | 21.4 % |
| Z6 Z5 + NASIS effervescence + estimated OC | 56.8 % | 0.48 | 33.7 % | 21.4 % |
| Z7 Z6 + BS by sum as lower bound | 57.0 % | 0.48 | 33.7 % | 21.5 % |
| Z8 Z7 + dry value estimated from moist | 59.4 % | 0.51 | 35.1 % | 22.4 % |
| Z9 Z8 + dry chroma estimated from moist | 59.4 % | 0.51 | 35.2 % | 22.4 % |
| Z10 Z9 + dry hue taken as moist | 59.4 % | 0.51 | 35.2 % | 22.4 % |
| Z11 Z10 + NASIS field texture class | 59.8 % | 0.52 | 35.5 % | 22.7 % |
| Z12 Z11 + NASIS field clay estimate | 59.9 % | 0.52 | 35.6 % | 22.7 % |

With SOLUS properties alone the key falls below the no-information rate:
82 % of the pedons leave their true order undecided, and the key keys out
almost everything as Entisols. The blocking attributes are base saturation,
Munsell colour, structure and rupture resistance (mollic, umbric and
cambic tests), clay films and exchangeable Na (argillic and natric),
oxalate Al and Fe (spodic, andic) and slickensides (Vertisols). Where the
true order is decidable, S is right on 55 % of the pedons.

V, W and X add back, one layer at a time, what the key reads that SOLUS
does not map. Base saturation and colour alone change little (10.5 %): the
mollic epipedon also tests structure and consistence. With structure (W;
the consistence columns stayed empty, see Z5) the
Mollisols recall goes from 0 to 41 % and the Inceptisols from 8 to 77 %,
though the cambic horizon now also takes 1,176 Entisols. Clay films (X)
unlock the argillic horizon: Alfisols 0 to 62 %, Ultisols 5 to 33 %, and
the key passes the no-information rate (43.4 %). What is left to H
(60.0 %) is mostly the designations (Aridisols stay at 0 %), the base
saturation by sum of cations (754 Ultisols key out as Alfisols with the
NH4OAc value only), exchangeable Na, the oxalate extracts and slickensides,
and cells the KSSL/NASIS record itself leaves blank.

Y adds the exchangeable Na and the designations (54.0 %; 72.1 % where the
true order is decidable). The Aridisols go from 0 to 66 %, the Alfisols
from 62 to 80 % and the Entisols from 49 to 69 %, the values of H; the
Ultisols reach 42 % and the Spodosols 19 %. The 6 points left to H are
the Vertisols (0 %, against 49 % in H: 505 of 507 fail their criteria
without slickensides), the Ultisols that key out as Alfisols (1,238), the
Mollisols left undecided (3,421; dry colour, base saturation, CaCO3 and
organic C missing) and the Andisols and Spodosols, which need the oxalate
extracts, phosphate retention and volcanic glass.

Z adds slickensides, COLE, the oxalate extracts and the pH 8.2 CEC and
acidity (56.3 %; 73.6 % where the true order is decidable; balanced
accuracy 45.5 %, against 39.2 % for Y). The Vertisols go from 0 to 49 % and
the Ultisols from 42 to 58 %, both the values of H: with base saturation by
sum of cations the Ultisols keyed out as Alfisols fall from 1,238 to 769.
The Spodosols reach 26 % (32 % in H). The pH 8.2 values were lab data in
every scenario; S to Y blanked them only because SOLUS does not map them.
The 3.7 points left to H are the Andisols (0 %, against 41 % in H: 378 of
476 lack phosphate retention and volcanic glass, which the panel does not
carry), the Mollisols (37 %, against 46 %; 3,395 left undecided for want of
dry colour, base saturation, CaCO3 and organic C, and 74 now taken by the
Vertisols), and the Histosols (56 %, against 68 %).

A rebuild of the panel with the current loader and a rerun of all the
scenarios against a fixed copy of the package (0.9.450) gave the same
accuracy tables: no pedon changed order in A or S to Z, and one in B to H.

Z2 adds the phosphate retention and the volcanic glass, so that the andic
tests can be decided from measurements (56.5 %; balanced accuracy 47.4 %).
The glass is the sum of glass, glass aggregates, glass-coated grains, glassy
materials, palagonite and pumice in the grain counts, as % of the grains
counted, averaged over the fractions counted; diatoms, plant opal and sponge
spicules are left out. The Andisols go from 0 to 22 % (104 of 476): 182 are
ruled out by the measured values and 184 stay undecided, mostly for want of
volcanic glass, bulk density and pH in NaF. H reaches 41 % through the NASIS
diagnostic feature "andic soil properties", which no SOLUS scenario keeps.
Of the 70 pedons keyed as Andisols against another reference order, 35 were
classified before 1990, when there was no Andisol order (Andepts, Andic
Umbrepts and similar).

Z3 adds the pH in NaF, which the andic test reads in place of bulk density
where that is not measured, and the field-moist bulk density where neither
the 33 kPa nor the oven-dry value is recorded (56.6 %; balanced accuracy
47.9 %). The KSSL "bulk density for calculations" is not used: where the
measured values are missing it holds default estimates. The Andisols go
from 22 to 28 % (133 of 476); those still undecided lack mostly volcanic
glass (140) and the 0.02-2 mm fraction (59).

Z4 adds the share of the fine earth in 0.02-2.0 mm (coarse silt plus total
sand), which item 3a of the andic test and the Vitrandic subgroups read;
without it the test falls back on sand alone. The order accuracy stays at
56.6 % (balanced accuracy 48.2 %), the Andisols go from 28 to 30 % (145 of
476), and 30 pedons change order, 22 of them to Andisols (12 rightly). Volcanic glass
is now the one measurement the undecided Andisols lack (137).

Z5 adds the consistence recorded in NASIS: the dry rupture resistance
(`rupresblkdry`), which the mollic epipedon test reads where the structure
is massive, and the moist one (`rupresblkmst`). The soilKey NASIS loader
reads neither, so the consistence of scenarios W to Z4 (and of H) was
empty: the gain of W came from structure alone. The dry colour is not
added again: the panel already holds every dry colour NASIS records (54 %
of the horizons). Z5 gets 56.7 % (balanced accuracy 48.2 %); 72 pedons
change order, 48 to the right one and 14 away from it, most of them to
Mollisols (37 to 38 %). Rupture resistance now blocks 930 Mollisols
instead of 1,246; dry colour, base saturation, CaCO3 and organic carbon
still block about 2,000 each.

Z6 adds the effervescence with HCl recorded in NASIS, which the key reads
as no free carbonates where it is none, and the KSSL estimated organic
carbon where neither Walkley-Black nor total carbon is measured. Neither
fills much: NASIS records effervescence mostly where it is present, which
leaves the amount of CaCO3 unknown, and the estimated organic carbon covers
about 60 of the upper layers of the undecided Mollisols, half of which have
no organic carbon measured at all (NASIS records none). Z6 gets 56.8 %; 20
pedons change order, 12 to the right one and 4 away from it, mostly
Alfisols that become Aridisols as in the reference. CaCO3 now blocks 1,817
Mollisols instead of 1,957.

Z7 takes the base saturation by sum of cations (pH 8.2) as a lower bound of
the NH4OAc one where that is missing: the sum-of-cations CEC is the larger,
so a sum of 50 % or more means an NH4OAc saturation of 50 % or more. Below
50 % the sum says nothing about the mollic test, and it is not used. Z7
gets 57.0 % (balanced accuracy 48.3 %); 62 pedons change order, all of them
to Mollisols, 56 to the right one and 2 away from it (Mollisol recall 38 to
39 %). Base saturation now blocks 1,868 Mollisols instead of 1,968: the
upper layers that lack the NH4OAc saturation mostly lack all chemistry, the
sum of cations too.

Z8 estimates the dry Munsell value from the moist one where only that is
recorded: moist + 2 below a moist value of 4, moist + 1 above. In the
horizons that record both, a moist value of 3 goes with a dry value of 5 or
less in 90 % of the cases. It is the largest step of the SOLUS ladder: Z8
gets 59.4 % (balanced accuracy 49.6 %, kappa 0.51); 1,017 pedons change
order, 781 to the right one and 147 away from it. The mollic test reads the
dry value, and the Mollisol recall goes from 39 to 48 % (since 1999, from 41
to 56 %, one point above H). The albic test reads it too, and an albic
horizon lets the spodic test pass without oxalate: the Spodosol recall goes
from 27 to 35 %. Most of the pedons that turn wrong become Mollisols: 88
Alfisols and 35 Inceptisols. Dry colour no longer blocks the Mollisols;
base saturation (1,863), organic carbon (1,722) and CaCO3 (1,678) do.

Z9 estimates the dry Munsell chroma from the moist one (equal to it; 1
where the moist chroma is 0). The order key barely reads it: the USDA albic
materials read the dry chroma only where the moist one is missing. Four
pedons change order, three to the right one. 235 pedons change great group, 28 to
the right one and 38 away from it, nearly all of them to Albaqualfs and
Albaquults (Epiaqualfs 98, Endoaqualfs 82).

The great groups of Z9 once fell from 21.9 to 20.8 % (820 Hapludalfs became
Glossudalfs). The cause was in the package: up to soilKey 0.9.464 the
glossic test took the WRB albic horizon (claric colours) above the argillic
one, which any pale E passes once its dry chroma is known. Since 0.9.465 it
reads the glossic horizon of the KST (albic materials that tongue into the
argillic, kandic or natric horizon). The great groups above are those of the
corrected test; see "The glossic horizon".

Z10 takes the dry hue as the moist one where only that is recorded (the two
agree in 92 % of the horizons that record both). No test of the USDA key
reads the dry hue, so Z10 is Z9 again, pedon by pedon and in every column of
the results. It is kept as a check of the ladder.

Z11 adds the field texture class of NASIS (the first one listed for the
horizon), which the key reads only where clay and sand are not measured.
Z11 gets 59.8 % (balanced accuracy 50.1 %, kappa 0.52), 0.2 points below H;
349 pedons change order, 137 to the right one and 19 away from it. Most of
the changes (300) are Entisols that become Inceptisols: the texture class
settles the texture test of the cambic horizon where the lab particle size
is missing. The Inceptisol recall goes from 57 to 60 % and the Aridisol
recall from 66 to 68 %. Clay blocks 489 true orders instead of 845, sand
85 instead of 501. The field estimates of clay and sand in % are not used
here (see Z12).

Z12 adds the field estimate of clay in % (NASIS `claytotest`) where the lab
clay is missing: 1,685 horizons of 478 pedons. Where both exist (35,539
horizons) the field estimate is off the lab value by 4.7 points on average,
with no bias (+0.3) and r = 0.86. Mixed with lab values in one profile, it
could fake a clay increase. Z12 gets 59.9 % (balanced accuracy 50.1 %), 0.1
points below H; 61 pedons change order, 26 to the right one (17 Alfisols
that were Inceptisols) and 3 away from it. Seven reference Aridisols go from
Inceptisols to Alfisols, wrong both times. Clay now blocks 430 true orders
instead of 489.

Z12 is the end of the ladder. From S (SOLUS alone) it goes from 9.9 % to
59.9 % of the orders, against 60.0 % for H, which reads every lab and
NASIS property and the NASIS diagnostic features where data are missing.
The gap stays larger on the recent classifications: 1.1 points since 1999
and 2.3 since 2014, where the NASIS diagnostic features are recorded more
often.

### The glossic horizon

The glossic test acts at the great group and below. So the scenarios were
not run again in full: for each one `08_glossic_candidates.R` takes the
pedons the test can reach (Alfisols and Ultisols keyed as a glossic great
group, as a Pale- great group with a deep or no Bt, or with E/B or B/E
layers), `run_glossic_full.sh` reruns them (40,941 runs, 3,239 pedons) and
`09_glossic_merge.R` puts them back in the results. The package is the
copy of the other runs (0.9.450) with only the R code of the 0.9.465 fix
applied, so the differences are those of the fix.

No order changes in any scenario. A, S, T, U, V and W do not change at all.

| Scenario | Rerun | Great group changed | To the right one | Away from it | Great group accuracy |
|---|---|---|---|---|---|
| C | 1,720 | 664 | 158 | 18 | 14.6 to 15.2 % |
| F | 1,696 | 489 | 160 | 19 | 28.9 to 29.4 % |
| H | 1,690 | 453 | 149 | 14 | 23.0 to 23.5 % |
| Z | 1,708 | 453 | 142 | 15 | 20.9 to 21.3 % |
| Z8 | 1,651 | 476 | 144 | 17 | 21.9 to 22.4 % |
| Z9 | 2,561 | 1,396 | 443 | 18 | 20.8 to 22.4 % |
| Z12 | 2,569 | 1,402 | 442 | 18 | 21.1 to 22.7 % |

The counts of every scenario are in `results/glossic_changes.txt`. On the
pedons classified since 1999 the great groups go from 26.8 to 27.1 % in H
and from 24.6 to 25.9 % in Z12. The per-scenario diagnoses (order level)
do not change.

### By date of the reference classification

The reference is the classification of the sampled pedon (`samp_taxorder`),
dated `samp_classdate`. `07_by_classdate.R` scores every scenario again on
the pedons classified since 1990 (the Andisol order), 1999 (Soil Taxonomy,
2nd ed.: Gelisols, the new Inceptisol suborders, Cryolls) and 2014 (Keys,
12th ed.); the key is not rerun. Pedons with no date (2,715) are left out
of the filtered sets.

| Scenario | All (26,726) | Since 1990 (16,267) | Since 1999 (10,782) | Since 2014 (2,025) |
|---|---|---|---|---|
| H | 60.0 % | 62.6 % | 61.3 % | 64.1 % |
| Z | 56.3 % | 57.5 % | 54.9 % | 53.4 % |
| Z2 | 56.5 % | 57.9 % | 55.3 % | 53.4 % |
| Z3 | 56.6 % | 58.0 % | 55.4 % | 53.6 % |
| Z4 | 56.6 % | 58.1 % | 55.5 % | 53.7 % |
| Z5 | 56.7 % | 58.2 % | 55.6 % | 54.1 % |
| Z6 | 56.8 % | 58.3 % | 55.6 % | 54.5 % |
| Z7 | 57.0 % | 58.3 % | 55.7 % | 54.5 % |
| Z8 | 59.4 % | 61.5 % | 59.3 % | 60.6 % |
| Z9 | 59.4 % | 61.5 % | 59.4 % | 60.6 % |
| Z10 | 59.4 % | 61.5 % | 59.4 % | 60.6 % |
| Z11 | 59.8 % | 62.0 % | 60.1 % | 61.7 % |
| Z12 | 59.9 % | 62.1 % | 60.2 % | 61.8 % |

The SOLUS scenarios do not gain from the filter: outdated reference classes
cost them little. H gains, and the gap from Z2 to H grows from 3.5 points
on all pedons to 6.0 since 1999 and 10.7 since 2014. The NASIS diagnostic
features, which H reads where data are missing, are recorded for 38 % of
the pedons classified before 1990 and for 83 % of those classified since
2014. Since 1999, the recall of H against Z2 is 55 against 40 % for the
Mollisols, 52 against 43 % for the Spodosols, 50 against 19 % for the
Andisols and 79 against 67 % for the Histosols.

## Running it

The scripts use the local paths of the package checkout and of the KSSL
GeoPackage (`soil_data/KSSL/`), as the other benchmarks here do. Set
`SOILKEY_PKG` to a copy of the package to run against that copy instead of
the checkout.

```
Rscript 01_build_panel.R <cache> [n]           # panel (lab + NASIS)
Rscript 03_climate_regimes.R <cache> <out> <prism_dir>
Rscript 06_split_panel.R <cache> <chunk_root>  # 3000-pedon chunks
./run_full_chunks.sh                           # scenarios A-H
./run_solus_chunks.sh                          # scenarios S, U, T
./run_bscol_chunks.sh                          # scenario V
./run_struct_chunks.sh                         # scenario W
./run_films_chunks.sh                          # scenario X
./run_nadesg_chunks.sh                         # scenario Y
./run_zfull_chunks.sh                          # scenario Z
./run_z2_chunks.sh                             # scenario Z2
./run_z3_chunks.sh                             # scenario Z3
./run_z4_chunks.sh                             # scenario Z4
./run_z5_chunks.sh                             # scenario Z5
./run_z6_chunks.sh                             # scenario Z6
./run_z7_chunks.sh                             # scenario Z7
./run_z8_chunks.sh                             # scenario Z8
./run_z9_chunks.sh                             # scenario Z9
./run_z10_chunks.sh                            # scenario Z10
./run_z11_chunks.sh                            # scenario Z11
./run_z12_chunks.sh                            # scenario Z12
Rscript 04_summarise.R <results>               # accuracy, anatomy, recall
Rscript 05_diagnose.R <results> <scenario>     # per-order bottlenecks
Rscript 07_by_classdate.R <results>            # by date of the reference
Rscript 08_glossic_candidates.R <results>      # pedons the glossic test can reach
Rscript 08b_glossic_panel.R                    # their panel and key files
./run_glossic_full.sh                          # rerun them with the fixed test
Rscript 09_glossic_merge.R <results> <rerun> <out>
```

PRISM normals: <https://ftp.prism.oregonstate.edu/normals/us/4km/>.
