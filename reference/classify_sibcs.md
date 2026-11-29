# Classifica um pedon segundo o SiBCS 5a edicao (1o + 2o + 3o + 4o niveis)

v0.7 ligou as 13 ordens; v0.7.1 desce ao 2o nivel (subordens) via
[`run_sibcs_subordem`](https://hugomachadorodrigues.github.io/soilKey/reference/run_sibcs_subordem.md);
v0.7.3 desce ao 3o nivel (Grandes Grupos) via
[`run_sibcs_grande_grupo`](https://hugomachadorodrigues.github.io/soilKey/reference/run_sibcs_grande_grupo.md)
para as ordens progressivamente wiradas em
`inst/rules/sibcs5/grandes-grupos/<ordem>.yaml` (Cap 14 Organossolos
primeiro). Quando a subordem ainda nao tem bloco de Grandes Grupos, ou
quando nenhum Grande Grupo passa (e nao ha catch-all default), a
classificacao para no 2o nivel.

## Usage

``` r
classify_sibcs(
  pedon,
  rules = NULL,
  on_missing = c("warn", "silent", "error"),
  include_familia = FALSE,
  gapfill = FALSE
)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- rules:

  Conjunto de regras pre-carregado.

- on_missing:

  Um de `"warn"` (default), `"silent"`, `"error"`.

- include_familia:

  Quando `TRUE` (default `FALSE`), adiciona o 5o nivel categorico
  (Familia) via
  [`classify_sibcs_familia`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs_familia.md).
  O label textual da Familia aparece em `$trace$familia_label`, e a
  lista de
  [`FamilyAttribute`](https://hugomachadorodrigues.github.io/soilKey/reference/FamilyAttribute.md)s
  em `$trace$familia`.

- gapfill:

  Preenchimento opcional de lacunas por interpolacao intra-perfil,
  default `FALSE` (no-op; classificacao byte-identica). `TRUE` preenche
  celulas `NA` interiores dos atributos continuos por profundidade; um
  vetor de caracteres restringe aos atributos citados; uma lista nomeada
  e repassada a
  [`gapfill_within_pedon`](https://hugomachadorodrigues.github.io/soilKey/reference/gapfill_within_pedon.md).
  Celulas preenchidas recebem proveniencia `inferred_prior`, baixando o
  grau de evidencia para `"C"`. Opera sobre copia profunda – o pedon do
  chamador nunca e modificado.

## Value

Um
[`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md)
cujo `name` eh o nome completo da classe atribuida no nivel mais
profundo (Grande Grupo \> Subordem \> Ordem) e `rsg_or_order` eh o nome
da ordem (e.g. "Organossolos"). Os codigos de cada nivel e o trace ficam
em `$trace`.

## Undecided tests

Since v0.9.444 (audit decision G1) the key follows the rule of
[`classify_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md)
and the FAO legends. A test whose data are missing is undecided (NA),
not failed. Every class tested before the one assigned, at the order,
subordem, grande grupo and subgrupo levels, whose result is NA is listed
in `$ambiguities` (with `level`: one of `"ordens"`, `"subordens"`,
`"grandes_grupos"`, `"subgrupos"`), and `$missing_data` collects what
was missing at every level. A name reached past an undecided test holds
only if that test fails, so the evidence grade falls from A or B to C
and a warning says so.

A class is assigned only when its test passes. The lists end with the
residuals of the text ("Outros solos...": the Haplicos, Orticos and
tipicos), which take whatever is left; a class the text defines by a
criterion of its own (the Argissolos at the end of the order key, the Tb
and Eutroficos great groups) is never reached by elimination. When no
class of a level passes and some were undecided, the name stops at the
level above. When no order passes, the name lists the undecided orders
in brackets as the candidates ("\[Ordem indeterminada no SiBCS: ..., ou
nao classificado\]", grade C at most), or is "\[Nao classificado no
SiBCS\]" when every order failed; `rsg_or_order` is then `NA`.

Since v0.9.458 (audit C12, reading R2 a) a class whose test passed by an
inference the text does not make, a diagnostic with
`evidence$inferred = TRUE` (the Neossolos Litolicos of a description
that stops at 50 cm or less with no B horizon), also has the grade C at
most, with a warning that names the inference.

## Examples

``` r
pedon <- make_latossolo_canonical()
res <- classify_sibcs(pedon)
res$name
#> [1] "Latossolos Vermelhos Distróficos típicos"
```
