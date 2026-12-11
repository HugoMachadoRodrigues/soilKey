# Example profiles of the Austrian soil classification (OeBS 2011)

One synthetic profile per type of the Oesterreichische Bodensystematik
2000 in its revision of 2011, built from the horizon sequence and the
criteria of the type text (Heft 79) and written in the OeBS notation,
declared in `site$designation_system`. Each keys to its type with
[`classify_oebs2011`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_oebs2011.md).

## Usage

``` r
make_oebs2011_example(type = "braunerde")
```

## Arguments

- type:

  The type, as soilKey's code (the slug of the type name):
  `"grobmaterial_rohboden"`, `"feinmaterial_rohboden"`, `"rendzina"`,
  `"kalklehm_rendzina"`, `"pararendzina"`, `"ranker"`, `"tschernosem"`,
  `"paratschernosem"`, `"braunerde"`, `"parabraunerde"`, `"semipodsol"`,
  `"podsol"`, `"staupodsol"`, `"kalkbraunlehm"`, `"kalkrotlehm"`,
  `"farb_substratboden"`, `"textur_substratboden"`,
  `"frostmusterboden"`, `"kolluvisol"`, `"kultur_rohboden"`,
  `"gartenboden"`, `"rigolboden"`, `"schuettungsboden"`,
  `"deponieboden"`, `"typischer_pseudogley"`, `"stagnogley"`,
  `"hangpseudogley"`, `"haftnaesse_pseudogley"`, `"reliktpseudogley"`,
  `"auboden"`, `"augley"`, `"schwemmboden"`, `"rohauboden"`, `"gley"`,
  `"nassgley"`, `"hanggley"`, `"solontschak"`, `"solonetz"`,
  `"solontschak_solonetz"`, `"hochmoor"`, `"niedermoor"`, `"anmoor"`,
  `"feuchtschwarzerde"`, `"dy"`, `"gyttja"` or `"sapropel"`.

## Value

A
[`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

## See also

[`classify_oebs2011`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_oebs2011.md).

## Examples

``` r
p <- make_oebs2011_example("rendzina")
classify_oebs2011(p, on_missing = "silent")$name
#> [1] "Moder-Rendzina"
```
