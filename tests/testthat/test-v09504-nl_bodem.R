# v0.9.504 (Hugo, 2026-12-09, nl_bodem): the Dutch soil classification (De
# Bakker and Schelling 1989, 2nd ed.), classify_nlsc1989(). The example
# makers, the 51 example profiles of chapter 6 of the book (as printed, and
# with what the text leaves out supplied), threshold profiles just inside
# and just outside each criterion, the horizon letters as grade-C evidence
# (item 18) and the notation parser.

# The 51 example profiles of De Bakker and Schelling (1989), chapter 6,
# encoded from their (schematised) descriptions: designation, depths, the
# first moist colour named, the texture and organic-matter class words, and
# what the text says of rust, iron coatings, clay films, structure,
# ripening, CaCO3 and origin. `supp` adds what the text does not give and
# the key needs (each entry says why), for the supplemented run.
# Row format: designation|top|bottom|Munsell|texture class|OM class|extras
# extras: rust, norust, iron=TRUE/FALSE, films=, struct=, rip=, caco3=,
# origin=, lam=, clay=, loi=, humus=, mn=

nl_book <- list(
  aar = list(sg = "1.1.1.1", rows = "
Aap|0|40|10YR 2/1.5||venige klei|
Aa|40|65|10YR 2/2||venige klei|
C|65|85|10YR 2/2||veen|
Cr|85|120|10YR 4/3||veen|"),
  koop = list(sg = "1.1.1.2", rows = "
Aa1|0|8|10YR 2/1||kleiig veen|
Aa2|8|25|10YR 2/1||venige klei|
Ahg|25|45|2.5Y 4/1||kleiig veen|rust
C|45|60|||veen|
Cr|60|120|||veen|"),
  bo = list(sg = "1.1.2.1", rows = "
Ap|0|16|10YR 2/1||veen|
Ah|16|55|7.5YR 2/1||veen|
C|55|90|5YR 2/1.5||veen|
Cr|90|120|5YR 3/2||veen|",
    supp = c("1" = "loi=70;clay=3", "2" = "loi=70;clay=3")),
  made = list(sg = "1.1.2.2", rows = "
Ah|0|18|10YR 2/1||veen|
AC|18|25|||veen|
C|25|40|||veen|
Cr|40|85|||veen|
2Cr|85|120|5Y 6/1|sterk lemig zand||",
    supp = c("1" = "loi=70;clay=3")),
  vliet = list(sg = "1.2.1.1", rows = "
Ah|0|5|2.5Y 3/2||veen|rip=ongerijpt
Cr1|5|40|5Y 7/3||veen|rip=ongerijpt
Cr2|40|65|||veen|rip=ongerijpt
2Cr3|65|120|10YR 2/1|||rip=ongerijpt"),
  weide = list(sg = "1.2.2.1", rows = "
Ah|0|8|10YR 3/1|klei|venige klei|
Ahg|8|20|2.5Y 4/1|zware klei|humusrijk|rust
Cg|20|35|2.5Y 5/1|zeer zware klei|matig humeus|rust
2C|35|60|||veen|
2Cr|60|120|||veen|",
    supp = c("1" = "loi=25;clay=45", "2" = "loi=12;clay=50", "3" = "rip=gerijpt")),
  waard = list(sg = "1.2.2.2", rows = "
Ahg|0|4|10YR 2/2|matig zware klei|humusrijk|rust
ACwg|4|15||||
Cwg|15|30|5Y 4/1|zeer zware klei|matig humeus|rust
2Cu1|30|40|5YR 2/1||veen|
2Cu2|40|70|||veen|
2Cr|70|120|||veen|",
    supp = c("2" = "clay=45;loi=6", "3" = "rip=gerijpt")),
  meer = list(sg = "1.2.2.3", rows = "
Ap|0|25|10YR 3/1|zwak lemig zand|matig humeus|
2C|25|60|7.5YR 2/2||veen|
2Cr|60|110|||veen|
3Cr|110|120|5Y 5.5/1|sterk lemig zand|humusarm|"),
  vlier = list(sg = "1.2.2.4", rows = "
Ah|0|5||||
Cu1|5|60|7.5YR 4/2||veen|
Cu2|60|120|5YR 2/1.5||veen|",
    supp = c("1" = "loi=12;clay=2", "2" = "rip=gerijpt")),
  loo = list(sg = "2.1.1.2", rows = "
Aap|0|20|10YR 3.5/1.5|sterk lemig zand|matig humeus|
Aa|20|45|10YR 4/2|sterk lemig zand|matig humeus|
Bwsb|45|70|10YR 3.5/3|sterk lemig zand|matig humeus|iron=TRUE
BCb|70|100||||
C|100|120|10YR 5/4|zwak lemig zand|uiterst humusarm|iron=TRUE"),
  hoek = list(sg = "2.1.1.3", rows = "
Ap|0|18|7.5YR 3.5/2|sterk lemig zand|matig humeus|
Bws|18|35|10YR 4/3|sterk lemig zand|matig humusarm|
Bw|35|50|10YR 6/4|sterk lemig zand|zeer humusarm|
2E|50|80|10YR 7/5|sterk lemig zand|uiterst humusarm|iron=TRUE
2Bt|80|100|7.5YR 5/4|zavel||films=common
2C|100|120|10YR 7/5|sterk lemig zand|uiterst humusarm|",
    supp = c("5" = "clay=12;struct=subangular blocky")),
  horst = list(sg = "2.1.1.4", rows = "
Ap|0|22|10YR 4/1|zwak lemig zand|matig humeus|
Bws|22|40|10YR 3.5/4|zwak lemig zand|matig humusarm|
Bw|40|70|10YR 5/5|zwak lemig zand|zeer humusarm|
C|70|120|10YR 6/4|leemarm zand|uiterst humusarm|lam=10"),
  holt = list(sg = "2.1.1.5", rows = "
O|-2|0||||
AE|0|6|10YR 2.5/1|sterk lemig zand|humusrijk|
EB|6|20||||
Bws|20|45|10YR 3.5/3|sterk lemig zand|matig humeus|iron=TRUE
BC|45|80||||
C|80|120|10YR 5/4|zwak lemig zand|uiterst humusarm|iron=TRUE",
    supp = c("3" = "tex=sterk lemig zand;om=matig humusarm", "5" = "tex=sterk lemig zand;om=zeer humusarm")),
  moer_kleidek = list(sg = "2.2.1.1", rows = "
Ah|0|20|10YR 4/1|zware klei|humeus|
Cwg|20|30|2.5Y 5/1|zware klei|matig humeus|rust
2Cw|30|50|10YR 2/2||veen|
3Eb|50|70|10YR 4.5/1|zwak lemig zand|matig humeus|
3Bheb|70|90|7.5YR 4/4|zwak lemig zand|matig humusarm|humus=amorphous
3BC|90|120|7.5YR 5/4|zwak lemig zand|zeer humusarm|"),
  dam = list(sg = "2.2.1.3", rows = "
Ap|0|18|10YR 4/1|leemarm zand|humusrijk|
2Cw|18|30|7.5YR 2/2||veen|
3Eb|30|45|10YR 6/1|leemarm zand|humusarm|
3Bheb|45|60|10YR 4/3|zwak lemig zand|matig humeus|humus=amorphous
3BC|60|120|10YR 6/3|leemarm zand|humusarm|"),
  moer = list(sg = "2.2.1.4", rows = "
Ah1|0|8|5YR 2/1||veen|
Ah2|8|20|5YR 2/1||veen|
2AB|20|30||||
2Bhe|30|45|10YR 3.5/3|zwak lemig zand|matig humeus|humus=amorphous
2BCe|45|120|10YR 5.5/3|zwak lemig zand|matig humusarm|"),
  laar = list(sg = "2.2.2.3", rows = "
Aa1|0|5|10YR 3/1|sterk lemig zand|humusrijk|
Aa2|5|38|10YR 3.5/1|sterk lemig zand|humusrijk|
EB|38|48|7.5YR 5/1|zwak lemig zand|matig humeus|
Bhe|48|55|5YR 3/4|leemarm zand|matig humeus|humus=amorphous
BC|55|75|5YR 4.5/4|leemarm zand|matig humusarm|
2Cg|75|120|10YR 5.5/1|zware zavel|humusarm|rust"),
  veld = list(sg = "2.2.2.4", rows = "
Ap1|0|8|7.5YR 3/1|zwak lemig zand|humusrijk|
Ap2|8|20|7.5YR 3/1|leemarm zand|humusrijk|
EB|20|30|5YR 5/2|zwak lemig zand|matig humeus|
Bhe|30|55|7.5YR 3/4|leemarm zand|matig humusarm|humus=amorphous
BCe|55|120|10YR 4.5/4|leemarm zand|zeer humusarm|"),
  heuvel = list(sg = "2.3.1.3", rows = "
O|-5|0||||
Ah|0|8|10YR 3.5/1|zwak lemig zand|zeer humeus|
E|8|15|7.5YR 5/1|zwak lemig zand|matig humusarm|
Bhe|15|23|5YR 2/1|zwak lemig zand|humusrijk|
Bhs|23|35|5YR 3.5/3|sterk lemig zand|matig humeus|iron=TRUE
BC|35|50|10YR 5/5|sterk lemig zand|zeer humusarm|iron=TRUE
C/Bt|50|120|10YR 6/6|sterk lemig zand|uiterst humusarm|"),
  haar = list(sg = "2.3.1.4", rows = "
Ah|0|5|10YR 2/1|leemarm zand|humusrijk|
E|5|18|10YR 5/1|leemarm zand|humusarm|
Bhe|18|23|7.5YR 2/1|leemarm zand|humusrijk|
Bhs|23|50|5YR 2/3|leemarm zand|matig humeus|iron=TRUE
BC|50|90|||leemarm zand||
C|90|120|10YR 6/4|leemarm zand|uiterst humusarm|iron=TRUE"),
  beemd = list(sg = "3.1.1.1", rows = "
Ap|0|20|10YR 3/2|kleiig zand|matig humeus|
Eg|20|30|2.5Y 6/1|kleiig zand|humusarm|rust
Btg1|30|60|2.5Y 6/2|zeer lichte zavel||rust;films=few;struct=crumb and blocky
Btg2|60|85|10YR 5/6|matig lichte zavel||rust;films=common;struct=angular blocky
Btg3|85|95|10YR 6/3|zware zavel||films=common;struct=subangular blocky
BCg|95|103|2.5Y 5/2|zand||rust
Cg|103|120|2.5Y 5/2|zand||",
    supp = c("2" = "mn=2", "3" = "mn=2", "4" = "mn=2")),
  kuil = list(sg = "3.1.1.2", rows = "
O|-4|0||||
Ahg|0|6|10YR 3/2|zandige leem|zeer humeus|
Eg|6|38|10YR 7/1|zandige leem|humusarm|rust
Btg|38|81|10YR 5/8|zandige leem||rust;films=common
BCg|81|90||||
2C|90|120||zand||",
    supp = c("3" = "mn=2", "4" = "clay=18;mn=2;struct=subangular blocky")),
  berg = list(sg = "3.2.1.1", rows = "
Ap|0|22|10YR 4/2|siltige leem|matig humusarm|
Bt|22|53|7.5YR 4/4|siltige leem|humusarm|films=many;struct=subangular blocky
BC|53|82|10YR 5/4|siltige leem||films=few;struct=subangular blocky
C|82|120|10YR 5/6|leem||",
    supp = c("2" = "clay=20")),
  del = list(sg = "3.2.1.2", rows = "
Ap|0|25|10YR 4/4|kleiig zand||loi=3
E|25|50|10YR 6/6|kleiig zand||
Bt|50|60|10YR 5/4|lichte zavel||rust;films=common;struct=subangular blocky
Btg|60|90|2.5Y 5/2|lichte zavel||rust;films=many;struct=angular blocky
Cgr|90|120|2.5Y 5/2|kleiarm zand||",
    supp = c("4" = "clay=14")),
  rooi = list(sg = "3.2.1.3", rows = "
Ap|0|23|10YR 4/2|zeer sterk lemig zand|matig humeus|
E|23|50|10YR 4/4|zeer sterk lemig zand|zeer humusarm|
EB|50|65|10YR 4/4|kleiig zand|uiterst humusarm|
Btg|65|80|7.5YR 4/4|zeer lichte zavel|uiterst humusarm|
Cg/Btg|80|130|10YR 6/4|zeer sterk lemig zand|uiterst humusarm|
Cu1|130|200|10YR 5/4|sterk lemig zand|uiterst humusarm|
Cu2|200|220|7.5YR 4/4|zand|uiterst humusarm|",
    supp = c("4" = "clay=11;films=common;struct=subangular blocky;norust")),
  daal = list(sg = "3.2.1.4", rows = "
Ap|0|20|10YR 4/3|zeer lichte zavel||loi=3
E|20|40|10YR 4/4|zeer lichte zavel||
EB|40|50|7.5YR 4/4|matig lichte zavel||films=few;struct=subangular blocky
Bt|50|70|7.5YR 3/4|matig lichte zavel||films=many;struct=angular blocky
Btg|70|90|10YR 5/3|zware zavel||rust;films=many;struct=angular blocky
BCg|90|120|10YR 5/3|zeer lichte zavel||rust"),
  rade = list(sg = "3.2.1.5", rows = "
Ap|0|25|10YR 4.5/1.5|siltige leem||loi=2
E|25|50|10YR 5/3|siltige leem||clay=12
Bt|50|90|7.5YR 4/4|siltige leem||clay=20;films=common;struct=angular blocky
BC|90|110||||
C|110|120|10YR 5/6|siltige leem||clay=16"),
  bruine_enk = list(sg = "4.1.1.1", rows = "
Aap|0|20|10YR 4/2|sterk lemig zand|matig humeus|
Aa|20|80|10YR 3.5/3|sterk lemig zand|matig humusarm|"),
  zwarte_enk = list(sg = "4.1.1.2", rows = "
Aap|0|25|7.5YR 2/1|zwak lemig zand|zeer humeus|
Aa|25|75|7.5YR 2/1.5|zwak lemig zand|zeer humeus|
A/Epb|75|90|5YR 5/1|zwak lemig zand|humusarm|
Bheb|90|115|7.5YR 3.5/4|zwak lemig zand|matig humeus|
BC|115|120|10YR 4.5/4|leemarm zand|zeer humusarm|"),
  tuin = list(sg = "4.1.2.1", rows = "
Aap|0|20|2.5Y 4/1|zeer lichte zavel|matig humusarm|
Aa|20|45|2.5Y 4.5/1|matig lichte zavel|matig humusarm|
Ahb|45|65|2.5Y 3/1|lichte klei|matig humeus|rust
Cg|65|120|2.5Y 6/1|lichte klei|zeer humusarm|rust
Cr|120|130|5Y 6/1|lichte zavel|zeer humusarm|"),
  plas = list(sg = "4.2.1.1", rows = "
Ah1|0|7|10YR 2/1||venige klei|
Ah2|7|23|10YR 2/1|zware klei|humusrijk|rust
2Cw|23|30|7.5YR 2/1.5||veen|
3Cg|30|70|10YR 4.5/1|zware klei|humeus|rust
3Cri|70|120|10YR 4.5/1|zware klei|humeus|rip=ongerijpt",
    supp = c("1" = "loi=25;clay=40", "2" = "loi=12;clay=45")),
  broek = list(sg = "4.2.1.2", rows = "
Ahg1|0|8|10YR 2.5/1|zand|venig zand|rust
Ahg2|8|30|10YR 3/1|zand|venig zand|rust
2Cg|30|70|2.5Y 6/1|zwak lemig zand|humusarm|rust
2Cr|70|120|5Y 5/1|leemarm zand|uiterst humusarm|"),
  bruine_beek = list(sg = "4.2.2.1", rows = "
Ah1|0|5|10YR 3/1|sterk lemig zand|zeer humeus|
Ah2|5|40|10YR 3/2|sterk lemig zand|matig humeus|
ACg|40|50||||rust
Cg|50|120|10YR 6/1|zwak lemig zand|humusarm|rust;iron=FALSE"),
  goor = list(sg = "4.2.2.2", rows = "
Ap|0|25|10YR 3/2|zwak lemig zand|zeer humeus|
Ce|25|65|10YR 5/2|leemarm zand|zeer humusarm|
Cg|65|120|10YR 6/2|leemarm zand|uiterst humusarm|rust"),
  zwarte_beek = list(sg = "4.2.2.3", rows = "
Ahg1|0|5|10YR 2.5/1|sterk lemig zand|humusrijk|rust
Ahg2|5|25|10YR 3/1|sterk lemig zand|matig humeus|rust
Cg|25|100|2.5Y 6/1|sterk lemig zand|humusarm|rust
Cgr|100|120|10Y 5/1|zand|humusarm|rust",
    supp = c("3" = "iron=FALSE")),
  lied = list(sg = "4.2.3.1", rows = "
Aa|0|10|10YR 3/1||venige klei|
Aag|10|20|10YR 4/1|lichte klei|humusrijk|rust
ACwg|20|30||||
Cg|30|70|2.5Y 6/1|zware klei|humeus|rust
2C|70|120|||veen|",
    supp = c("1" = "loi=25;clay=35", "2" = "loi=12;clay=30", "3" = "tex=lichte klei;om=humeus")),
  tocht = list(sg = "4.2.3.2", rows = "
Apg|0|30|10YR 2.5/1|lichte klei|humusrijk|rust
Cg|30|45|2.5Y 6/1|lichte klei|humusarm|rust
Cgr|45|70|2.5Y 5.5/1|lichte klei|humusarm|rust
Cri|70|120|10Y 5/1|lichte klei||rip=ongerijpt"),
  woud = list(sg = "4.2.3.3", rows = "
Ah1|0|5|10YR 3/1|zware zavel|zeer humeus|
Ah2|5|40|10YR 3/1|zware zavel|matig humeus|
Cg1|40|75|2.5Y 6.5/1|matig lichte zavel|humusarm|rust
Cg2|75|120|5Y 6.5/1|zeer lichte zavel|humusarm|rust",
    supp = c("3" = "rip=gerijpt", "4" = "rip=gerijpt")),
  leek = list(sg = "4.2.3.4", rows = "
Ap|0|20|10YR 3/1|lichte klei|zeer humeus|
ACg|20|30||||rust
Cg1|30|65|2.5Y 5.5/1|zware zavel|humusarm|rust
Cg2|65|120|2.5Y 5.5/1|zware zavel|humusarm|rust",
    supp = c("3" = "rip=gerijpt", "4" = "rip=gerijpt")),
  akker = list(sg = "4.3.1.1", rows = "
Aap|0|20|7.5YR 3/1.5|sterk lemig zand|matig humeus|
Aa|20|35|5YR 4/1|sterk lemig zand|matig humusarm|
Bw|35|60|10YR 5/4|zwak lemig zand|zeer humusarm|iron=TRUE
C|60|120|10YR 6/3|zwak lemig zand|uiterst humusarm|iron=TRUE"),
  kant = list(sg = "4.3.1.2", rows = "
Ap|0|20|10YR 3/1|zwak lemig zand|matig humusarm|
A/B/Cp|20|35||||
C|35|120|10YR 6/4|zwak lemig zand|uiterst humusarm|iron=TRUE",
    supp = c("2" = "tex=zwak lemig zand;om=zeer humusarm")),
  hof = list(sg = "4.3.2.1", rows = "
Ap|0|20|10YR 3/1|zavel|humeus|
Ah|20|35|10YR 3/2|zavel|humeus|
AC|35|45||||
Bw|45|70|10YR 5/3|zavel|humusarm|
Cg|70|120|10YR 6/2|lichte zavel|humusarm|rust",
    supp = c("3" = "tex=zavel;om=humeus")),
  slik = list(sg = "5.1.1.2", rows = "
Cri1|0|35|10GY 4/1|klei||rip=ongerijpt
Cri2|35|60|10GY 4/1|klei||rip=ongerijpt
Cri3|60|120|5GY 4/1|zavel||"),
  vlak = list(sg = "5.2.1.1", rows = "
Ap|0|30|2.5Y 4.5/1|zand|humusarm|
Cg|30|110|2.5Y 6.5/1|zand|uiterst humusarm|rust;iron=FALSE
Cr|110|120|5Y 6/1|zand|uiterst humusarm|"),
  drecht = list(sg = "5.2.2.1", rows = "
Ah|0|5|10YR 3/1|zware klei|humusrijk|
ACwg|5|15|2.5Y 4/1|zware klei|humeus|rust
Cwg|15|30|2.5Y 5.5/1|zware klei|humusarm|rust
Cg|30|60|5Y 5/1|zeer zware klei|humusarm|rust
2Cw|60|90|10YR 2/1||veen|
2Cr|90|120|10YR 2/3||veen|",
    supp = c("3" = "rip=gerijpt", "4" = "rip=gerijpt")),
  nes = list(sg = "5.2.2.2", rows = "
Ap|0|20|2.5Y 5/1|zware zavel|matig humeus|
Cg1|20|45|2.5Y 5.5/1|lichte zavel|matig humusarm|rust
Cg2|45|60|5Y 5.5/1|lichte zavel|matig humusarm|rust;rip=bijna gerijpt
Cri|60|120|10Y 5/1|lichte zavel|matig humusarm|rip=half gerijpt",
    supp = c("2" = "rip=gerijpt")),
  polder = list(sg = "5.2.2.3", rows = "
Ap1|0|22|2.5Y 4/2|lichte klei|matig humusarm|
Ap2|22|30|2.5Y 4/2|lichte klei|matig humusarm|
Cg1|30|50|2.5Y 5/1|zware zavel|humusarm|rust
Cg2|50|80|2.5Y 5/1|zware zavel|humusarm|rust
Cg3|80|120|5Y 5/1|zware zavel|humusarm|rust",
    supp = c("3" = "rip=gerijpt", "4" = "rip=gerijpt")),
  krijt = list(sg = "5.3.1.1", rows = "
Ah|0|12|10YR 5/3|matig lichte zavel|matig humeus|caco3=69
AC|12|25|10YR 6/3|matig lichte zavel|matig humusarm|caco3=74
2Rg1|25|40||||rust
2Ru1|40|65||||
2Ru2|65|75||||
2Rg2|75|120||||rust",
    supp = c("3" = "caco3=90", "4" = "caco3=90")),
  duin = list(sg = "5.3.2.1", rows = "
BC|0|25|10YR 5/1|leemarm zand||origin=drift sand
C|25|98|10YR 5/2|leemarm zand|zeer humusarm|iron=TRUE;origin=drift sand
2Eb|98|106|5YR 5.5/1|leemarm zand|matig humusarm|
2Bhsb|106|120|5YR 3/3|leemarm zand|matig humeus|"),
  vorst = list(sg = "5.3.2.2", rows = "
Ap|0|20|10YR 5.5/1|zand|matig humusarm|
ABp|20|35||||
Bw|35|65|7.5YR 6/5|zwak lemig zand|uiterst humusarm|iron=TRUE
C|65|120|10YR 6/2|zwak lemig zand|uiterst humusarm|iron=TRUE",
    supp = c("2" = "tex=zand;om=matig humusarm")),
  ooi = list(sg = "5.3.3.1", rows = "
Ap|0|23|10YR 3.5/2|zware zavel|matig humeus|
Bw|23|64|10YR 4/2.5|zware zavel|matig humusarm|norust
BCg|64|90||||rust
Cg|90|120||||rust",
    supp = c("3" = "tex=zware zavel;om=humusarm", "4" = "tex=zware zavel;om=humusarm"))
)

# Build a PedonRecord from the rows (and, with supp = TRUE, the supplements).
nl_book_pedon <- function(name, supp = FALSE) {
  b <- nl_book[[name]]
  lines <- trimws(strsplit(b$rows, "\n", fixed = TRUE)[[1L]])
  lines <- lines[nzchar(lines)]
  f <- lapply(strsplit(lines, "|", fixed = TRUE), function(v) c(trimws(v), rep("", 7))[1:7])
  col <- function(k) vapply(f, `[`, "", k)
  n <- length(lines)
  na <- function(v) ifelse(nzchar(v), v, NA_character_)
  mun <- col(4)
  hue <- na(sub(" .*$", "", mun))
  val <- suppressWarnings(as.numeric(sub("^.* ([0-9.]+)/.*$", "\\1", mun)))
  chr <- suppressWarnings(as.numeric(sub("^.*/([0-9.]+)$", "\\1", mun)))
  h <- data.frame(designation = col(1), top_cm = as.numeric(col(2)), bottom_cm = as.numeric(col(3)),
                  munsell_hue_moist = hue, munsell_value_moist = val, munsell_chroma_moist = chr,
                  texture_class_nl = na(col(5)), organic_matter_class_nl = na(col(6)),
                  stringsAsFactors = FALSE)
  extra <- col(7)
  if (supp && length(b$supp)) for (k in names(b$supp)) {
    i <- as.integer(k)
    extra[i] <- paste(c(if (nzchar(extra[i])) extra[i], b$supp[[k]]), collapse = ";")
  }
  map <- c(iron = "iron_coatings_nl", films = "clay_films_amount", struct = "structure_type",
           rip = "ripening_class_nl", caco3 = "caco3_pct", origin = "layer_origin",
           lam = "lamellae_cumulative_cm", clay = "clay_pct", loi = "loi_pct",
           humus = "podzol_b_humus_nl", mn = "manganiferous_nodules_pct",
           tex = "texture_class_nl", om = "organic_matter_class_nl")
  num <- c("caco3_pct", "lamellae_cumulative_cm", "clay_pct", "loi_pct", "manganiferous_nodules_pct")
  for (i in seq_len(n)) for (e in strsplit(extra[i], ";", fixed = TRUE)[[1L]]) {
    e <- trimws(e)
    if (!nzchar(e)) next
    if (e == "rust") { h[i, "mottles_present"] <- TRUE; next }
    if (e == "norust") { h[i, "mottles_present"] <- FALSE; next }
    kv <- strsplit(e, "=", fixed = TRUE)[[1L]]
    cn <- map[[kv[1L]]]
    v <- kv[2L]
    if (!cn %in% names(h)) h[[cn]] <- if (cn %in% num) NA_real_ else if (cn == "iron_coatings_nl") NA else NA_character_
    h[i, cn] <- if (cn %in% num) as.numeric(v) else if (cn == "iron_coatings_nl") as.logical(v) else v
  }
  PedonRecord$new(site = list(id = paste0("nl-book-", name), country = "NL"),
                  horizons = ensure_horizon_schema(data.table::as.data.table(h)))
}

# What the key gives on each book profile: the deepest class as printed, and
# with the supplements. Undecided as printed: bo, made (veen with no lutum:
# kleiig, item 7), weide, waard, vlier, plas, lied (organic matter of the
# thin surface layers), hoek, kuil, berg, del, rooi (lutum, structure or
# clay films of the Bt), zwarte beek (iron coatings, item 17), woud, leek,
# drecht, nes, polder (ripening of the C, item 15), kant, hof, vorst, ooi
# (a transitional or mixed layer with nothing recorded), krijt (CaCO3 of the
# rock, item 22). Beemd keys 3.2.1 as printed: the book records no
# manganese concretions (item 10, rust and Mn). Two profiles differ from the
# book's class: the gooreerdgrond, whose Ap of 10YR 3/2 meets the brown
# colours of table 2.6 (bruine beekeerdgrond, 4.2.2.1), and the
# vlakvaaggrond, which is a beekvaaggrond (5.2.1.2) under item 4.
nl_book_expect <- list(
  aar = c("1.1.1.1", "1.1.1.1"), koop = c("1.1.1.2", "1.1.1.2"), bo = c("1.1", "1.1.2.1"),
  made = c("1.1", "1.1.2.2"), vliet = c("1.2.1.1", "1.2.1.1"), weide = c("1.2", "1.2.2.1"),
  waard = c("1.2", "1.2.2.2"), meer = c("1.2.2.3", "1.2.2.3"), vlier = c("1", "1.2.2.4"),
  loo = c("2.1.1.2", "2.1.1.2"), hoek = c("2.1.1", "2.1.1.3"), horst = c("2.1.1.4", "2.1.1.4"),
  holt = c("2.1.1.5", "2.1.1.5"), moer_kleidek = c("2.2.1.1", "2.2.1.1"), dam = c("2.2.1.3", "2.2.1.3"),
  moer = c("2.2.1.4", "2.2.1.4"), laar = c("2.2.2.3", "2.2.2.3"), veld = c("2.2.2.4", "2.2.2.4"),
  heuvel = c("2.3.1.3", "2.3.1.3"), haar = c("2.3.1.4", "2.3.1.4"), beemd = c("3.2.1", "3.1.1.1"),
  kuil = c(NA, "3.1.1.2"), berg = c(NA, "3.2.1.1"), del = c(NA, "3.2.1.2"), rooi = c(NA, "3.2.1.3"),
  daal = c("3.2.1.4", "3.2.1.4"), rade = c("3.2.1.5", "3.2.1.5"), bruine_enk = c("4.1.1.1", "4.1.1.1"),
  zwarte_enk = c("4.1.1.2", "4.1.1.2"), tuin = c("4.1.2.1", "4.1.2.1"), plas = c("4.2", "4.2.1.1"),
  broek = c("4.2.1.2", "4.2.1.2"), bruine_beek = c("4.2.2.1", "4.2.2.1"), goor = c("4.2.2.1", "4.2.2.1"),
  zwarte_beek = c("4", "4.2.2.3"), lied = c("4.2", "4.2.3.1"), tocht = c("4.2.3.2", "4.2.3.2"),
  woud = c("4.2.3", "4.2.3.3"), leek = c("4.2.3", "4.2.3.4"), akker = c("4.3.1.1", "4.3.1.1"),
  kant = c("4", "4.3.1.2"), hof = c("4", "4.3.2.1"), slik = c("5.1.1.2", "5.1.1.2"),
  vlak = c("5.2.1.2", "5.2.1.2"), drecht = c("5", "5.2.2.1"), nes = c("5", "5.2.2.2"),
  polder = c("5.2.2", "5.2.2.3"), krijt = c("5.3", "5.3.1.1"), duin = c("5.3.2.1", "5.3.2.1"),
  vorst = c("5", "5.3.2.2"), ooi = c("5", "5.3.3.1"))

nl_deepest <- function(p) {
  r <- classify_nlsc1989(p, on_missing = "silent")
  if (nrow(r$levels)) utils::tail(r$levels$code, 1L) else NA_character_
}

test_that("the 51 book profiles key as recorded, as printed and supplemented", {
  expect_length(nl_book, 51L)
  expect_setequal(names(nl_book_expect), names(nl_book))
  for (nm in names(nl_book)) {
    e <- nl_book_expect[[nm]]
    expect_identical(nl_deepest(nl_book_pedon(nm)), e[[1L]], info = paste(nm, "as printed"))
    expect_identical(nl_deepest(nl_book_pedon(nm, TRUE)), e[[2L]], info = paste(nm, "supplemented"))
  }
  # every class reached as printed lies on the path to the book's class,
  # except beemd (Mn not recorded), goor and vlak (see above)
  for (nm in setdiff(names(nl_book), c("beemd", "goor", "vlak"))) {
    got <- nl_book_expect[[nm]][[1L]]
    if (!is.na(got)) expect_true(startsWith(nl_book[[nm]]$sg, got), info = nm)
  }
})

test_that("the measurement: 25 of 51 as printed, 49 of 51 with the omitted data supplied", {
  printed <- vapply(names(nl_book), function(nm) identical(nl_deepest(nl_book_pedon(nm)), nl_book[[nm]]$sg), NA)
  supplied <- vapply(names(nl_book), function(nm) identical(nl_deepest(nl_book_pedon(nm, TRUE)), nl_book[[nm]]$sg), NA)
  expect_identical(sum(printed), 25L)
  expect_identical(sum(supplied), 49L)
  expect_setequal(names(nl_book)[!supplied], c("goor", "vlak"))
})

test_that("the gooreerdgrond keys as a bruine beekeerdgrond, a known difference (readings.yaml)", {
  # its Ap of 10YR 3/2 meets the brown colours of table 2.6; the key's
  # result is kept (Hugo, 2026-12-09)
  r <- classify_nlsc1989(nl_book_pedon("goor"), on_missing = "silent")
  expect_identical(utils::tail(r$levels$code, 1L), "4.2.2.1")
  expect_identical(utils::tail(r$levels$point_code, 1L), "4h")
  expect_true(isTRUE(criterion_nlsc(nl_book_pedon("goor"), "bruine_eerdlaag_kleur")$passed))
})

test_that("decisions on the y and e letters cap the grade; A and B read as ripe only add a note", {
  v <- make_nlsc1989_example("vaag")
  hv <- data.table::copy(v$horizons)
  hv$ripening_class_nl[1L] <- NA_character_
  r0 <- classify_nlsc1989(PedonRecord$new(site = v$site, horizons = hv), on_missing = "silent")
  expect_identical(utils::tail(r0$levels$point_code, 1L), "5p")
  expect_identical(r0$evidence_grade, "A")
  expect_true(any(grepl("A and B horizons read as ripe", r0$warnings, fixed = TRUE)))
  base <- make_nlsc1989_example("akker")
  h <- data.table::copy(base$horizons)
  h$iron_coatings_nl <- NA
  h$designation <- c("Ap", "Bwy", "Cy")
  r1 <- classify_nlsc1989(PedonRecord$new(site = base$site, horizons = h), on_missing = "silent")
  expect_identical(utils::tail(r1$levels$point_code, 1L), "4t")
  expect_identical(r1$evidence_grade, "C")
  expect_true(any(grepl("item 17", r1$warnings, fixed = TRUE)))
})

test_that("the example makers key to their subgroup with its point code", {
  want <- list(veen = c("1.1.1.2", "1d", "Koopveengronden"), podzol = c("2.3.1.4", "2z", "Haarpodzolgronden"),
               brik = c("3.2.1.5", "3i", "Radebrikgronden"), eerd = c("4.1.1.1", "4r", "Bruine enkeerdgronden"),
               vaag = c("5.2.2.3", "5p", "Poldervaaggronden"))
  for (o in names(want)) {
    r <- classify_nlsc1989(make_nlsc1989_example(o), on_missing = "silent")
    expect_s3_class(r, "ClassificationResult")
    expect_identical(r$system_id, "nlsc1989")
    expect_identical(r$levels$level, c("orders", "suborders", "groups", "subgroups"))
    expect_identical(utils::tail(r$levels$code, 1L), want[[o]][[1L]], info = o)
    expect_identical(utils::tail(r$levels$point_code, 1L), want[[o]][[2L]], info = o)
    expect_identical(r$name, want[[o]][[3L]], info = o)
    expect_true(all(is.na(r$levels$point_code[1:3])))
    expect_false(is.null(r$levels$name_en))
    expect_identical(r$evidence_grade, "A", info = o)
  }
})

test_that("the subgroup examples key to their subgroup", {
  want <- c(meer = "1t", moer = "2n", veld = "2r", beemd = "3b", tuin = "4w", akker = "4t",
            slik = "5f", duin = "5t", vorst = "5v", ooi = "5x")
  for (o in names(want)) {
    r <- classify_nlsc1989(make_nlsc1989_example(o), on_missing = "silent")
    expect_identical(utils::tail(r$levels$point_code, 1L), want[[o]], info = o)
    # v0.9.512 (Hugo, 2026-12-11, item 11): the Bw of the vorstvaaggrond has
    # its colour recorded, so no letter reading caps it any more (was "C")
    expect_identical(r$evidence_grade, "A", info = o)
  }
})

test_that("the system is registered with its 59 subgroups and point codes", {
  s <- soilkey_systems()
  expect_true("nlsc1989" %in% s$id)
  row <- s[s$id == "nlsc1989", ]
  expect_identical(row$classifier, "classify_nlsc1989")
  expect_match(row$aliases, "nl_bodem")
  rules <- load_rules("nlsc1989")
  expect_length(rules$orders, 5L)
  expect_identical(sum(lengths(rules$suborders)), 13L)
  expect_identical(sum(lengths(rules$groups)), 23L)
  sg <- unlist(rules$subgroups, recursive = FALSE)
  expect_length(sg, 59L)
  pc <- vapply(sg, function(c) c$point_code, "")
  expect_false(anyDuplicated(pc) > 0)
  expect_false("4q" %in% pc)          # item 3: the krijteerdgronden are not keyed
  expect_true(all(c("5h", "2l") %in% pc))   # items 4 and 5
})

test_that("the correspondence table covers every subgroup and is not a key", {
  cc <- nlsc1989_correspondence()
  expect_s3_class(cc, "data.frame")
  expect_identical(names(cc), c("subgroup", "name", "point_code", "map_units", "wrb"))
  pc <- .nl_point_codes(load_rules("nlsc1989"))
  sub <- cc[nzchar(cc$subgroup), ]
  expect_setequal(sub$subgroup, names(pc))
  expect_identical(unname(pc[sub$subgroup]), sub$point_code)
  expect_false(anyNA(sub$name))
  expect_identical(cc$wrb[cc$point_code == "5p"], "Cambisols; Fluvisols")
})

# ---- threshold profiles -----------------------------------------------------

# A small pedon from columns (vectors are recycled to the longest).
nl_mk <- function(...) {
  h <- list(...)
  n <- max(lengths(h))
  h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
  PedonRecord$new(site = list(id = "nl-threshold", country = "NL"),
                  horizons = ensure_horizon_schema(data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
}
nl_crit <- function(p, name) .nl_analyse_compute(.cssc_prepare_pedon(p))[[name]]$value

test_that("veen: moerig material over more than 40 cm of the 0-80 cm", {
  mk <- function(b) nl_mk(designation = c("Oh", "C"), top_cm = c(0, b), bottom_cm = c(b, 120),
                          organic_matter_class_nl = c("veen", NA), texture_class_nl = c(NA, "zand"))
  expect_true(nl_crit(mk(41), "veen"))
  expect_false(nl_crit(mk(40), "veen"))
})

test_that("organic-matter lines: moerig from 15 % at no lutum to 30 % at 100 % lutum", {
  mk <- function(om, clay) nl_mk(designation = "Ah", top_cm = 0, bottom_cm = 120, loi_pct = om, clay_pct = clay)
  expect_true(nl_crit(mk(15, 0), "veen"))
  expect_false(nl_crit(mk(14.9, 0), "veen"))
  expect_true(nl_crit(mk(30, 100), "veen"))
  expect_false(nl_crit(mk(29.9, 100), "veen"))
  # at 70 % lutum the line is at about 26 % (24 p. 15: 15 + 0.1797 L - 0.0003 L^2 = 26.1)
  expect_true(nl_crit(mk(26.2, 70), "veen"))
  expect_false(nl_crit(mk(26, 70), "veen"))
  # the line reproduces the formula of 24 p. 15
  L <- c(0, 20, 50, 70)
  expect_lt(max(abs(.nl_om_line(6, L) - (15 + 0.1797 * L - 0.0003 * L^2))), 0.5)
})

test_that("thick, moderately thick and thin A: 50 and 30 cm", {
  mk <- function(b) nl_mk(designation = c("Ap", "C"), top_cm = c(0, b), bottom_cm = c(b, 120),
                          texture_class_nl = "zand", organic_matter_class_nl = c("matig humeus", "zeer humusarm"))
  expect_true(nl_crit(mk(51), "dikke_a"))
  expect_false(nl_crit(mk(50), "dikke_a"))
  expect_true(nl_crit(mk(50), "matig_dikke_a"))
  expect_true(nl_crit(mk(30), "matig_dikke_a"))
  expect_false(nl_crit(mk(29), "matig_dikke_a"))
  expect_true(nl_crit(mk(29), "dunne_a"))
  # item 20: a disturbed layer from 30 to 55 cm makes the A thin
  p <- nl_mk(designation = c("Ap", "Ah", "C"), top_cm = c(0, 30, 60), bottom_cm = c(30, 60, 120),
             texture_class_nl = "zand", organic_matter_class_nl = c("matig humeus", "matig humeus", "zeer humusarm"),
             disturbed_layer = c(FALSE, TRUE, FALSE))
  expect_true(nl_crit(p, "dunne_a"))
  expect_false(nl_crit(p, "dikke_a"))
})

test_that("moerige tussenlaag: 5 to less than 40 cm of moerig material under a dek (item 8)", {
  mk <- function(t) nl_mk(designation = c("Ap", "Oh", "C"), top_cm = c(0, 25, 25 + t), bottom_cm = c(25, 25 + t, 120),
                          texture_class_nl = c("zand", NA, "zand"),
                          organic_matter_class_nl = c("matig humeus", "veen", "zeer humusarm"))
  expect_true(nl_crit(mk(5), "moerige_tussenlaag"))
  expect_false(nl_crit(mk(4), "moerige_tussenlaag"))
  expect_true(nl_crit(mk(39), "moerige_tussenlaag"))
  expect_false(nl_crit(mk(40), "moerige_tussenlaag"))
})

test_that("kleidek and zanddek: 8 % lutum, 15 cm thick, ending within 40 cm (item 9)", {
  mk <- function(clay, b) nl_mk(designation = c("Ah", "Oh"), top_cm = c(0, b), bottom_cm = c(b, 120),
                                clay_pct = c(clay, NA), silt_pct = c(20, NA), loi_pct = c(4, NA),
                                organic_matter_class_nl = c(NA, "veen"))
  expect_true(nl_crit(mk(8, 25), "kleidek"))
  expect_false(nl_crit(mk(7.9, 25), "kleidek"))
  expect_true(nl_crit(mk(7.9, 25), "zanddek"))
  expect_false(nl_crit(mk(8, 41), "kleidek"))
  expect_true(nl_crit(mk(8, 40), "kleidek"))
})

test_that("kleiige moerige eerdlaag: 10 % lutum on the whole soil (item 7)", {
  mk <- function(clay) nl_mk(designation = c("Ap", "Oh"), top_cm = c(0, 20), bottom_cm = c(20, 120),
                             loi_pct = c(50, NA), clay_pct = c(clay, NA), organic_matter_class_nl = c(NA, "veen"))
  expect_true(nl_crit(mk(20), "kleiige_eerdlaag"))   # 20 x 0.5 = 10
  expect_false(nl_crit(mk(19.8), "kleiige_eerdlaag"))
})

test_that("plant remains in the moerige eerdlaag: 10 % passes, over 15 % fails, between undecided (item 11)", {
  mk <- function(pl) nl_mk(designation = c("Ah", "Oh"), top_cm = c(0, 20), bottom_cm = c(20, 120),
                           organic_matter_class_nl = "veen", plant_residues_pct = c(pl, NA))
  expect_true(nl_crit(mk(10), "moerige_eerdlaag"))
  expect_true(is.na(nl_crit(mk(12), "moerige_eerdlaag")))
  expect_false(nl_crit(mk(16), "moerige_eerdlaag"))
})

test_that("distinct podzol B: value 2 below the C over 5 cm (item 6)", {
  mk <- function(t) nl_mk(designation = c("Ah", "E", "Bh", "C"), top_cm = c(0, 10, 20, 20 + t),
                          bottom_cm = c(10, 20, 20 + t, 120), texture_class_nl = "leemarm zand",
                          organic_matter_class_nl = c("matig humeus", "humusarm", "matig humeus", "zeer humusarm"),
                          munsell_value_moist = c(3, 6, 4, 6), munsell_chroma_moist = c(1, 1, 3, 4),
                          munsell_hue_moist = "10YR")
  expect_true(nl_crit(mk(5), "podzol_b"))
  expect_false(nl_crit(mk(4), "podzol_b"))
})

test_that("briklaag: 15 cm, 10 % lutum, clay films and blocky structure (item 23)", {
  mk <- function(t, clay, films = "few", st = "subangular blocky") nl_mk(
    designation = c("Ap", "E", "Bt", "C"), top_cm = c(0, 25, 40, 40 + t), bottom_cm = c(25, 40, 40 + t, 150),
    clay_pct = c(12, 11, clay, 12), silt_pct = 70, oc_pct = c(1, 0.3, 0.2, 0.1),
    clay_films_amount = c(NA, NA, films, NA), structure_type = c("granular", "platy", st, "massive"))
  expect_true(nl_crit(mk(15, 10), "briklaag80"))
  expect_false(nl_crit(mk(14, 10), "briklaag80"))
  expect_false(nl_crit(mk(15, 9.9), "briklaag80"))
  expect_false(nl_crit(mk(15, 10, films = "none"), "briklaag80"))
  expect_true(is.na(nl_crit(mk(15, 10, films = NA), "briklaag80")))
  expect_false(nl_crit(mk(15, 10, st = "massive"), "briklaag80"))
})

test_that("zandgrond: exactly half sand within 80 cm is zavel or klei (item 13)", {
  mk <- function(b) nl_mk(designation = c("Ap", "C"), top_cm = c(0, b), bottom_cm = c(b, 120),
                          texture_class_nl = c("zand", "zware zavel"), organic_matter_class_nl = c("matig humusarm", "humusarm"))
  expect_true(nl_crit(mk(41), "zandgrond"))
  expect_false(nl_crit(mk(40), "zandgrond"))
})

test_that("bruine eerdlaag: value plus chroma over 4.5 and chroma over 1 (table 2.6)", {
  mk <- function(v, c, hue = "10YR") nl_mk(designation = c("Ap", "C"), top_cm = c(0, 30), bottom_cm = c(30, 120),
                                           texture_class_nl = "zand", organic_matter_class_nl = c("matig humeus", "zeer humusarm"),
                                           munsell_hue_moist = hue, munsell_value_moist = c(v, 6), munsell_chroma_moist = c(c, 3))
  expect_true(nl_crit(mk(3, 2), "bruine_eerdlaag_kleur"))
  expect_false(nl_crit(mk(3, 1.5), "bruine_eerdlaag_kleur"))
  expect_false(nl_crit(mk(2.5, 2), "bruine_eerdlaag_kleur"))
  expect_true(nl_crit(mk(2.5, 2, "5YR"), "bruine_eerdlaag_kleur"))
})

test_that("rust from within 35 cm, interrupted over less than 30 cm (beek, item 4)", {
  mk <- function(s) nl_mk(designation = c("Ap", "Cg"), top_cm = c(0, s), bottom_cm = c(s, 120),
                          texture_class_nl = "zand", organic_matter_class_nl = c("humusarm", "uiterst humusarm"),
                          redoximorphic_features_pct = c(0, 5))
  expect_true(nl_crit(mk(34), "roest_ondiep"))
  expect_false(nl_crit(mk(35), "roest_ondiep"))
})

test_that("krijt: rock of 40 % CaCO3 within 40 cm (item 22)", {
  mk <- function(cc, top = 25) nl_mk(designation = c("Ah", "R"), top_cm = c(0, top), bottom_cm = c(top, 120),
                                     texture_class_nl = c("zavel", NA), organic_matter_class_nl = c("humeus", NA),
                                     caco3_pct = c(10, cc))
  expect_true(nl_crit(mk(40), "krijt40"))
  expect_false(nl_crit(mk(39), "krijt40"))
  expect_true(is.na(nl_crit(mk(NA), "krijt40")))
  expect_false(nl_crit(mk(90, top = 40), "krijt40"))
})

test_that("initial soils: unripe material from 20 cm or less (item 15)", {
  mk <- function(t) nl_mk(designation = c("Ap", "Cg"), top_cm = c(0, t), bottom_cm = c(t, 120),
                          texture_class_nl = "lichte klei", organic_matter_class_nl = c("humeus", "humusarm"),
                          ripening_class_nl = c("gerijpt", "half gerijpt"))
  expect_true(nl_crit(mk(20), "initieel"))
  expect_false(nl_crit(mk(21), "initieel"))
})

# ---- the horizon letters as evidence (item 18) -------------------------------

test_that("without colour the letters decide with grade C; a measured colour beats the letter", {
  base <- make_nlsc1989_example("podzol")
  r0 <- classify_nlsc1989(base, on_missing = "silent")
  expect_identical(r0$evidence_grade, "A")
  expect_false(any(grepl("Horizon letters read as evidence", r0$warnings)))
  # colour removed: the Bh and Bs stand for the distinct podzol B
  h <- data.table::copy(base$horizons)
  h$munsell_value_moist <- NA_real_; h$munsell_chroma_moist <- NA_real_; h$munsell_hue_moist <- NA_character_
  p1 <- PedonRecord$new(site = base$site, horizons = h)
  r1 <- classify_nlsc1989(p1, on_missing = "silent")
  expect_identical(r1$levels$code[1L], "2")
  expect_identical(r1$evidence_grade, "C")
  expect_true(any(grepl("item 18", r1$warnings)))
  # a measured colour that fails every criterion: no podzol, whatever the letters say
  h2 <- data.table::copy(base$horizons)
  h2$munsell_value_moist <- c(2, 6, 6, 6, 6)
  p2 <- PedonRecord$new(site = base$site, horizons = h2)
  expect_false(nl_crit(p2, "podzol_b"))
})

test_that("ripening read from the letters caps the grade; a recorded class does not", {
  v <- make_nlsc1989_example("vaag")
  h <- data.table::copy(v$horizons)
  h$ripening_class_nl <- NA_character_
  r <- classify_nlsc1989(PedonRecord$new(site = v$site, horizons = h), on_missing = "silent")
  # a C without i may be bijna gerijpt: the subgroup is undecided
  expect_identical(r$levels$code[nrow(r$levels)], "5.2.2")
  h$ripening_class_nl <- c("gerijpt", "gerijpt", "gerijpt", "half gerijpt")
  h$designation <- c("Ap", "Cg1", "Cg2", "Cri")
  r2 <- classify_nlsc1989(PedonRecord$new(site = v$site, horizons = h), on_missing = "silent")
  expect_identical(r2$levels$code[nrow(r2$levels)], "5.2.2.3")
  expect_identical(r2$evidence_grade, "A")
})

test_that("an undecided criterion stops the name (item 27)", {
  r <- classify_nlsc1989(nl_book_pedon("bo"), on_missing = "silent")
  expect_identical(r$levels$code, c("1", "1.1"))
  expect_true(length(attr(r$missing_data, "by_class")) > 0L)
  expect_true(any(grepl("^groups:", names(attr(r$missing_data, "by_class")))))
})

test_that("no designations: a warning, and the A horizon undecided", {
  p <- nl_mk(top_cm = c(0, 30), bottom_cm = c(30, 120), texture_class_nl = "zand",
             organic_matter_class_nl = c("matig humeus", "zeer humusarm"))
  r <- classify_nlsc1989(p, on_missing = "silent")
  expect_true(any(grepl("No horizon designations", r$warnings)))
})

# ---- the notation ------------------------------------------------------------

test_that("the Dutch designations are parsed", {
  d <- .nl_parse_designation(c("Aap", "2Bheb", "C/Bt", "A/B/Cp", "BCg", "Cri1", "3BC", "Xx", NA, "ACwg"))
  expect_identical(d$master, c("A", "B", "C", "A", "B", "C", "B", NA, NA, "A"))
  expect_identical(d$disc, c(1L, 2L, 1L, 1L, 1L, 1L, 3L, NA, NA, 1L))
  expect_identical(d$buried, c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(d$slash, c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(d$trans, c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE))
  expect_identical(d$suffix[2L], "beh")
  expect_identical(d$known, c(rep(TRUE, 7), FALSE, FALSE, TRUE))
  expect_true(.nl_has(d$suffix[6L], "i"))
})
