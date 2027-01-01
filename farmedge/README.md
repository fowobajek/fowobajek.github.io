# FarmEdge · Can a small device follow crop growth offline?

**Kayode Fowobaje, PhD** · TinyML for agriculture · January 2027  
[Explore the results](https://fowobajek.github.io/farmedge/) · [Download the aggregate results](results.csv) · [Zindi challenge](https://zindi.world/competitions/farmedge-tinyml-challenge)

![Maize and cowpea growing over a stylised circuit board](field.svg)

I built a model that runs without an internet connection on a classic ESP32. Given a small photograph, it identifies the growth stage of a maize or cowpea plant. With a weekly soil, weather and irrigation record, it forecasts the harvest and estimates plant height and leaf count.

The final research version, **FarmEdge 05**, classified **81 of 113** photographs correctly across two development folds. It identified four more stages correctly than the submitted version and reduced yield error in both folds. The result varied when I changed the way I grouped the photographs, which limits what I can claim for a different farm.

## What was measured

The LSACROFT trial in Sumbrungu, northern Ghana, followed six varieties under four fertiliser levels. The challenge provided 174 labelled photographs and 2,012 sensor readings across 168 visits. Multiple readings from a visit can describe the same plant. The harvest value repeats over time for the same plot.

| Task | Input available at prediction | Output and unit |
|---|---|---|
| Crop stage | One 96 × 96 RGB photo | One of five cowpea or four maize stages |
| Grain yield | A single weekly record of 16 measurements | End-of-season kg per 2 m² plot |
| Height | The same weekly record | Centimetres |
| Leaves | The same weekly record | Estimated leaves per measured plant |

A and B are the two organiser-defined variety holdouts. Fold A used 57 photos and 679 readings from 56 visits. Fold B used 56 photos and 646 readings from 55 visits. I evaluated each fold using a model fitted without its validation rows. The final demonstration model used the full training dataset and is unsuitable for measuring held-out accuracy.

## Results by fold

Higher weighted F1 indicates better stage classification. Lower root mean squared error (RMSE) means the prediction was closer to the measurement. Each visit receives equal total weight when computing the three errors.

| Fold | Version | Correct stages | Weighted F1 ↑ | Yield RMSE (kg/plot) ↓ | Height RMSE (cm) ↓ | Leaf RMSE ↓ |
|---|---|---:|---:|---:|---:|---:|
| A | Challenge reference | — | 0.3905 | 0.3387 | 22.50 | 6.24 |
| A | 03 · submitted | 44/57 | 0.7436 | 0.3043 | 11.50 | 3.88 |
| A | 04 · development | 44/57 | 0.7511 | 0.2607 | 11.50 | 3.88 |
| A | **05 · fixed ensemble** | **45/57** | **0.7666** | **0.2607** | **11.50** | **3.88** |
| B | Challenge reference | — | 0.4018 | 0.5155 | 24.66 | 9.92 |
| B | 03 · submitted | 33/56 | 0.5720 | 0.4680 | 14.67 | 5.86 |
| B | 04 · development | 35/56 | 0.6095 | 0.4512 | 14.67 | 5.86 |
| B | **05 · fixed ensemble** | **36/56** | **0.6225** | **0.4512** | **14.67** | **5.86** |

Across both folds the pooled weighted F1 increased from **0.6724** for version 03 to **0.6896** for 04 and **0.7054** for 05. I recomputed F1 from the combined classifications. The proportion correct for 05 was 71.7%. F1 also accounts for the types of error made in each class and gives more weight to classes with more examples.

The separate four-task Accuracy Score increased from 0.5719 to 0.5992 in A and from 0.4619 to 0.4839 in B between 03 and 05. This calculation gives equal weight to stage F1 and three normalised sensor skills based on individual readings. The displayed visit-weighted RMSEs cannot be substituted directly into that formula.

## What the ensemble changed

I used R and Python to study the repeated field measurements and combine several image predictors. I combined the image models before deployment so the ESP32 processes each image once. The existing growth model returns all three sensor estimates together.

- **From 03 to 04**, yield RMSE fell by 14.34% in A and 3.58% in B. Height and leaf-count estimates stayed the same.
- **From 04 to 05**, the camera gained one correct stage per fold. Across both folds it corrected three errors, lost one previously correct classification and changed two wrong predictions to other incorrect classes. The sensor estimates stayed the same.
- **Why keep fixed weights?** The alternative that learned combination weights from training predictions performed worse on B. Its sensor adjustment also increased leaf-count RMSE from 5.86 to 6.21. I kept one common fixed recipe across both folds.

## Device checks

Each development fold also ran from a fresh boot with its own ESP32 firmware. All 113 stage outputs and 1,325 sensor outputs agreed with the corresponding portable models. This counts agreement between implementations. The measured number of correct stages was 81. Relative to the challenge reference, application flash fell by 51.85% on A and 52.00% on B. I discarded one interrupted transfer in A and three in B, then replayed each affected workload in full.

The full-data application occupied **329,101 bytes** of flash. The challenge's RAM measure was **44,364 bytes**, comprising 16,716 static bytes and a 27,648-byte image buffer. This measure leaves out the stack and additional runtime allocations.

The compiled demonstration ran in Espressif QEMU for a classic ESP32. A complete run returned three photo classifications and five sensor predictions. Eight additional synthetic cases checked the serial interface. An earlier interrupted transfer was discarded and the demonstration restarted. Virtual timing does not measure power consumption or establish speed on a physical board.

## What remains uncertain

The two shared folds informed development and selection. There was no untouched farm, season or official private test. The step from 04 to 05 is particularly uncertain.

- Across four additional partitions of the same training data, 05 classified 107 of 174 photos correctly, down from 111 for 04. Weighted F1 declined from 0.6282 to 0.6051.
- When I withheld groups of visually similar images, 05 scored 0.5583 weighted F1. The 04 comparison scored 0.5657.
- Rounding the image coefficients changed two decisions in B. The unrounded ensemble scored 0.6079 F1 there, slightly below 04. One additional correct photo drove the apparent improvement.
- In 10,000 paired resamples of visual groups and estimated plot trajectories, the central 95% of the pooled Accuracy Score change from 04 to 05 ranged from −0.0054 to +0.0114. This range includes zero and omits model-selection uncertainty.

The model is a research prototype. Decisions about fertiliser, irrigation or harvest timing would require field testing under new conditions.

## Competition record and access

The second and third submitted demonstrations both received **70/100** from Zindi’s transcript evaluation. Version 05 was developed after the three-entry limit was reached. It has **no official Zindi score**. The aggregate results here are development measurements, separate from the transcript evaluation and any organiser-run hardware ranking.

This page contains only the study description, a visual summary and aggregate metrics. The solution code, trained parameters, firmware, raw records and individual predictions are kept out of this public repository under the competition’s [sharing rules](https://zindi.world/competitions/farmedge-tinyml-challenge).

## Reusing the results

The [CSV](results.csv) contains one row per evaluation design and version. `photos`, `correct`, `readings` and `visits` give denominators and counts. `weighted_stage_f1` and `accuracy_score` are on a zero-to-one scale. The three RMSE columns retain their original units. The source column distinguishes the measurement methods. The pooled, grouped and supplementary rows reuse observations. Do not sum those rows across designs.

- [LSACROFT Cowpea and Maize Variety Trial Dataset](https://doi.org/10.17632/3wzp9nz3fh.1), Sumbrungu, Bolgatanga, Ghana, 2026. CC BY 4.0.
- [Participant guide, reference metrics and development manifests](https://zindi.world/competitions/farmedge-tinyml-challenge/data). Zindi supplied the prepared labels, holdout definitions and scoring tools.
- [Research portfolio](https://fowobajek.github.io/#data-science)
