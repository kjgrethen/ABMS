# README for `file_level_bat_detections.csv`

## Description
This file contains all bat detections aggregated at the **audio file level**.

Detections were classified using **BatDetect2** (Aodha et al. 2022) and subsequently cleaned based on validation output. Only detections with a **classification probability ≥ 0.495** were retained, and files were required to contain **at least two reliable calls** to be considered valid.

---

## Columns

| Column name | Description |
|------------|-------------|
| `source_zip` | Source folder of the audio file |
| `source_file` | Audio file containing bat detections |
| `country` | Country where the recording was made |
| `class` | Species detected most frequently across all calls in the file using BatDetect2. If the file did not pass validation, the class is called empty |
| `tot_detect_duration` | Total duration (seconds) of all valid calls of the defined class within the file |
| `n_detect` | Number of valid calls of the defined class within the file |
| `last_detect` | Time (seconds after the start of the recording) when the last valid call in the file ended |
| `habitat_code` | One of six identifiers (`F1`, `F2`, `W1`, `W2`, `G1`, `G2`) indicating the replicate habitat type |
| `habitat` | Habitat category: `F` = Forest, `W` = Wetlands, `G` = Grassland |
| `genus` | Genus of the defined class (one of 7 possible values, plus empty). Due to difficulties distinguishing *Eptesicus*, *Nyctalus*, and *Vespertilio*, these are combined into the **ENV complex**. *Pipistrellus nathusii* is kept separate from the *Pipistrellus* genus due to its frequency of occurrence in the data |
| `date` | Date of the recording (`MM/DD/YY`) |
| `time` | Start time of the recording (`hh:mm:ss`) |
| `timestamp` | Full timestamp of the start of the recording in UTC (`YYYY-MM-DDThh:mm:ssZ`) |
| `night` | Date (`MM/DD/YY`) identifying continuous nights. Uses the recording date for recordings before midnight, and the previous date for recordings after midnight |
| `julian_day` | Day of the year as a Julian calendar day (1–366) |

---

## Reference
Aodha, O. M., et al. (2022). *BatDetect2: Efficient bat call detection and classification.*  


