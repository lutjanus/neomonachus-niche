# Caribbean monk seal niche (*Neomonachus tropicalis*), LGM to 1952

Data and code for: Ramírez Chávez, E. J. *Extinct with its habitat intact: niche, refugia and colony persistence of the Caribbean monk seal (Neomonachus tropicalis) from the Last Glacial Maximum to 1952*. Submitted to *Marine Mammal Science*.

## Contents

| File | What it does |
|---|---|
| `descargar_datos_foca_monje.R` | 1. Downloads GBIF, OBIS and Paleobiology Database records, Bio-ORACLE v3 (present) and MARSPEC/Paleo-MARSPEC (0, 6 and 21 ka) layers. |
| `modelo_foca_monje.R` | 2. Main analysis: record filtering, accessible area, variable selection, MaxEnt ensemble (ENMeval 2 + maxnet), projections to 6 and 21 ka (delta method and sea-level change), thresholds, MESS, refugia, permutation importance, place-name and fossil validation, colonies. |
| `elipsoide_foca_monje.R` | 3. 95% climatic niche ellipsoid in environmental space and its projection to each period. |
| `rf_foca_monje.R` | 4. Balanced Random Forest with the same data and spatial blocks; agreement with MaxEnt. |
| `datos/registros/registros_bases.csv` | Occurrence records from GBIF, OBIS and the Paleobiology Database (as downloaded, before filtering). |
| `datos/registros/registros_literatura.csv` | Historical, archaeological, doubtful and place-name records compiled from the literature (Table S1). |
| `scripts_extra/armar_csv.py` | Builds `registros_literatura.csv` from the literature transcriptions. |
| `scripts_extra/exportar_espacio_ambiental.R` | Exports the environmental-space tables for Video S1 (run after the ellipsoid script). |
| `scripts_extra/video_elipsoide.py` | Renders Video S1: `python3 video_elipsoide.py fig_bin video_S1.mp4` (needs ffmpeg). |

Record columns: `fuente, id, lon, lat, tipo, anio, edad_ap, edad_min_ap, edad_max_ap, incertidumbre_km, notas` (decimal degrees, WGS84; ages in years before 1950; `tipo`: historico, arqueologico, toponimo, dudoso, or the GBIF/OBIS basis of record).

## How to run

Requires R ≥ 4.3 with `terra`, `ENMeval`, `maxnet`, `ranger`, `data.table`, `sdmpredictors`, `biooracler`, `rgbif`, `robis`; Python 3 for the extra scripts.

```r
setwd("path/to/neomonachus-niche")
source("descargar_datos_foca_monje.R")   # creates datos/capas/
source("modelo_foca_monje.R")            # creates resultados/
source("elipsoide_foca_monje.R")
source("rf_foca_monje.R")
```

## License

Code: MIT. Data: CC BY 4.0. Please cite the article and this repository (DOI from Zenodo).
