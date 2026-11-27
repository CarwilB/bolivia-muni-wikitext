# Bolivia municipality wikitext generators

Generates English Wikipedia article and `{{Infobox settlement}}` wikitext for
the 341 Bolivian municipalities (INE 2024 codes), using the 2024 census (INE),
the 2026 subnational election results (OEP), Wikidata, and cached Wikipedia
article text.

## Contents

- `bolivia-muni-generator-en.qmd` — full article wikitext, written to
  `output/bolivia-municipality-wikitext/en/<id>.txt`
- `bolivia-muni-infobox-en.qmd` — infobox wikitext; fresh scaffolds for
  municipalities without an existing article, merges for those with one
- `src/` — shared engine (`muni-article-functions.R`, `muni-infobox-functions.R`),
  builders, i18n (`muni-i18n.R` + `data/translations/`), prose and citation
  registries, poverty and basic-services table generators
- `fetch-infobox-settlement-params.R` — refreshes
  `data/infobox_settlement_params_en.rds`, the list of documented
  `{{Infobox settlement}}` parameters used to filter existing-article fields
- `data/` — all inputs (INE/OEP tables, Wikidata crosswalks, census tables,
  translation tables, cached article wikitext)
- `output/bolivia-municipality-wikitext/en/` — generated page wikitext, read by
  the infobox page for its copy blocks

## Usage

Render the generator first, then the infobox page:

```r
quarto::quarto_render("bolivia-muni-generator-en.qmd")
quarto::quarto_render("bolivia-muni-infobox-en.qmd")
```

## Data sources

- Population, languages, self-identification, poverty (NBI), basic services,
  household equipment: INE Bolivia 2024 census tabulations by municipality
- Mayors and councils: OEP, Elecciones Subnacionales 2026
- Flags, coats of arms, seals, locator-map filenames, OSM relations:
  Wikidata (P41, P94, P158, P402) and Wikimedia Commons
- Locator maps: OCHA admin-3 boundaries (`maps/bol_admin_boundaries.xlsx`)
- `data/cache/sa_article_quality.rds` contains cached wikitext for en/es
  articles of the 341 municipality Wikidata items only (subset for sharing)
