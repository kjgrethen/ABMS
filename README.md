# ABMS – Automated bat monitoring across 12 European partners (Biodiversa+)

R code for processing and analysing passive acoustic bat monitoring data collected in the
**Biodiversa+ ABMS pilot study** (Automated Biodiversity Monitoring System) during the 2025
field season. Recordings were classified with [BatDetect2](https://github.com/macaodha/batdetect2),
then filtered, aggregated to the audio-file level, summarised per country and habitat, and
modelled with generalised additive models (GAMs).

---

## Study design

| | |
|---|---|
| **Partners** | Belgium, Bulgaria, Croatia, Czechia, Denmark, Finland, Ireland, Italy (Bolzano / South Tyrol), the Netherlands, Slovakia, Spain, Sweden |
| **Habitats** | Forest (`F`), Grassland (`G`), Wetland (`W`) |
| **Replicates** | Up to two locations per habitat and partner (`F1`, `F2`, `G1`, `G2`, `W1`, `W2`) – not every partner covered every habitat |
| **Season** | Nights from 18 March to 6 October 2025 |
| **Classifier** | BatDetect2 (Mac Aodha et al. 2022), default model |

The current output file (`file_level_bat_detections.csv`) holds **2,957,092 recordings** that had at least one
BatDetect2 detection. **1,561,784** of these passed the validation filters below.

---

## Repository structure

```
ABMS/
├── data_extraction.R     # Step 1: unzip BatDetect2 outputs and merge them into one CSV per country
├── analysis.R            # Step 2: filtering, file-level aggregation, plots, GAMs
├── ABMS.Rproj            # RStudio project
├── README.md             # This file
├── README.txt            # Data dictionary that ships with file_level_bat_detections.zip
└── LICENSE               # MIT
```

The data files and figures are **not** in the repository. The data are too large (the file-level CSV is about
545 MB), and the figures can be regenerated with `analysis.R` into a local `plots/` folder.
See [Data availability](#data-availability).

---

## Workflow

### 0. Input: BatDetect2 output

BatDetect2 was run on every recording. That gives one `*.wav.csv` per recording, zipped into one archive per
deployment. The scripts expect these naming patterns:

| Item | Pattern | Example |
|---|---|---|
| Deployment zip | `<country>_<habitatcode>_<YYYYMMDD>_<deviceID>.zip` | `belgium_F1_20250507_2MU02563.zip` |
| Recording CSV | `<recorder>_<YYYYMMDD>_<HHMMSS>.wav.csv` | `BIOBD06_20250403_202955.wav.csv` |

The BatDetect2 columns used are `det_prob`, `class`, `class_prob`, `start_time` and `end_time`.
Recording timestamps are treated as UTC.

### 1. `data_extraction.R`

- Finds every `.zip` in `filepath` and groups them by country name (matched case-insensitively in the file name).
- Unzips each archive into a temporary folder and reads all CSVs with `data.table::fread`.
- Tags each row with `country`, `source_zip` and `source_file`.
- Writes `country_outputs/<country>_data.csv`, one file per country, and deletes the temporary files.

### 2. `analysis.R`

**Filtering and aggregation (per country file)**

1. **Detection threshold:** detections with `det_prob <= 0.495` are relabelled `empty`.
2. **Minimum call count:** a recording keeps its valid detections only if it has **at least 2**. Otherwise all of
   its detections become `empty`.
3. **One species per recording:** for each recording, the class with the highest **summed `class_prob`** is kept.
4. The script then aggregates to one row per recording, with total call duration, number of calls and end time of
   the last call.

**Derived variables**

- `habitat_code` / `habitat` are parsed from the zip name.
- `genus` groups species: *Eptesicus* and *Nyctalus* form the **ENV complex**, *Pipistrellus nathusii* stays
  separate, and *P. pipistrellus* and *P. pygmaeus* are combined as "Pipistrellus pip./pyg.".
- `date`, `time` and `timestamp` are parsed from the recording file name.
- `night`: recordings started before 12:01 are assigned to the previous date, so that one night keeps one date.
- `julian_day`: day of year of `night`.

**Outputs**

- `overall_data.csv` / `species_activity.csv`: the file-level dataset (distributed as `file_level_bat_detections.csv`)
- `country_overview.csv`: per-country totals, species before and after validation, and species removed by filtering
- Figures: genus composition by country and habitat, recording effort per location, validation results,
  total activity

**Models**

Daily counts of recordings with bats per location are modelled with `mgcv::bam`:

```r
bats ~ habitat * country +
       s(julian_day, by = interaction(habitat, country), bs = "cc", k = 50) +
       s(siteID, bs = "re")
```

- `nb()` – negative binomial count model. DHARMa diagnostics show clear zero-inflation.
- `binomial` – presence/absence of bats per location-night (`bats_present`), with `k = 20`.

Model checks use `DHARMa::simulateResiduals`, `gratia::appraise` and `mgcv::k.check`.

---

## Data dictionary – `file_level_bat_detections.csv`

| Column | Description |
|---|---|
| `source_zip` | Deployment archive that held the recording |
| `source_file` | BatDetect2 output file, one per recording |
| `country` | Partner country. Italy is labelled `Bolzano` |
| `class` | Species assigned to the recording (see step 3 above), or `empty` if it failed validation |
| `tot_detect_duration` | Total duration (s) of the valid calls of `class` |
| `n_detect` | Number of valid calls of `class` (`NA` for `empty`) |
| `last_detect` | End time (s from start of recording) of the last valid call |
| `habitat_code` | Replicate location: `F1`, `F2`, `G1`, `G2`, `W1`, `W2` |
| `habitat` | `F` = Forest, `G` = Grassland, `W` = Wetland |
| `genus` | Genus group: Barbastellus, ENV, Myotis, Pipistrellus nathusii, Pipistrellus pip./pyg., Plecotus, Rhinolophus, or `empty` |
| `date` | Recording date (`YYYY-MM-DD`) |
| `time` | Recording start time (`hh:mm:ss`, UTC) |
| `timestamp` | Recording start (`YYYY-MM-DDThh:mm:ssZ`) |
| `night` | Date of the night the recording belongs to (`YYYY-MM-DD`) |
| `julian_day` | `yday(night) + 1` (see Known issues) |

---

## Getting started

### Requirements

R (≥ 4.2 recommended) and these packages:

```r
install.packages(c("data.table", "stringr", "ggplot2", "ggrepel", "lubridate",
                   "RColorBrewer", "mgcv", "tidyverse", "gratia", "DHARMa"))
```

### Running

1. Open `ABMS.Rproj` in RStudio.
2. In `data_extraction.R`, set `filepath` to the folder with the BatDetect2 zip files, create a
   `country_outputs/` folder inside it, and run the script.
3. In `analysis.R`, set `filepath` to that `country_outputs/` folder and run the script section by section.
4. Create a `plots/` folder in the project directory before running the `ggsave()` calls.

---

## Known issues and limitations

- **Hard-coded paths.** Both scripts use absolute Windows paths, which need editing before the scripts run elsewhere.
- **Classifier scope.** The default BatDetect2 model is trained on UK species. Species that do not occur in the UK
  (e.g. *Hypsugo savii*, *Pipistrellus kuhlii*, *Vespertilio murinus*, *Miniopterus schreibersii*) cannot be
  predicted and are probably assigned to the closest UK class. Interpret results from southern and eastern partners
  with this in mind.
- **`empty` competes in species assignment.** Low-confidence detections are relabelled `empty` but stay in the
  data, so the summed probability of `empty` is compared against the real species. A recording with ≥ 2 valid calls
  can therefore still end up `empty`.
- **`julian_day` is offset by +1** (`yday()` already returns 1–366).
- **Unfinished sections in `analysis.R`.** The `All_days` plot uses objects that are never created (`fv_trimmed`,
  `dat_model`, `area`). The "OLD – percent total activity" sections use a `duration` column that the aggregated data
  no longer has. `tot_bat_activity` is renamed `tot_dur_detect` in the current loop. The binomial-model calibration
  plot calls `predict(gam_nb, …)` instead of `gam_bin`.
- **Uneven effort.** Recording periods and habitat coverage differ strongly between partners, so compare raw totals between countries with caution.

---

## Data availability

The raw recordings and BatDetect2 outputs are held by the ABMS partners. The file-level dataset
(`file_level_bat_detections.zip`, about 57 MB) is available from the author on request.
<!-- TODO: replace with a Zenodo / ERDA DOI once archived -->

## References

Mac Aodha, O., Martínez Balvanera, S., Damstra, E., Cooke, M., Eichinski, P., Browning, E., Barataud, M.,
Boughey, K., Coles, R., Giacomini, G., Mac Swiney G., M. C., Obrist, M. K., Parsons, S., Sattler, T. & Jones, K. E.
(2022). Towards a general approach for bat echolocation detection and classification. *bioRxiv*.
https://doi.org/10.1101/2022.12.14.520490

## Acknowledgements

Data were collected within the Biodiversa+ ABMS pilot study. We thank all partner organisations for deploying the
recorders and sharing their data.

## License

Code is released under the [MIT License](LICENSE).
