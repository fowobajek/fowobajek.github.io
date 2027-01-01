# NFL Big Data Bowl 2027 · Beyond the 40

**How much room did he have?** A rookie receiver covered 6.71 yards in a game in the time he needed to cover six at the Combine. Only 5.17 of those yards went downfield. Watching the direction of travel changes how a coach might interpret the clip.

[Public Kaggle notebook](https://www.kaggle.com/code/fowobajek/beyond-the-40-how-much-room-did-he-have?scriptVersionId=391087445) · [Open Track entry](https://www.kaggle.com/competitions/nfl-big-data-bowl-2027/writeups/beyond-the-40-how-much-room-did-he-have) · [R source](analysis.R)

## Two tests

**Scouting.** I used the 2023 and 2024 classes to predict adjusted progress for the 2025 class. Adding route pace to sprint times reduced mean absolute error by just 0.0003 yard. The training average performed better than either model.

**Film review.** For each receiver I started a clock three yards into the route and used his own Combine time to the nine-yard mark. On 466 matched go routes, tight and off starts differed by 0.47 yard of progress. In a broader exploratory analysis, accounting for the defender’s starting distance changed which clip came first for 41 of 145 receiver-weeks. Whether coaches find those clips more useful remains an open question.

## Run the analysis

1. Obtain the [official files](https://www.kaggle.com/competitions/nfl-big-data-bowl-2027/data) under the [competition terms](https://www.kaggle.com/competitions/nfl-big-data-bowl-2027/rules). Extract one copy of each CSV under a local data directory.
2. Install R with the data.table and ggplot2 packages. The verified Kaggle run used R 4.6.1.
3. From this folder, run the following command using the location of your data.

```sh
NFL_DATA=/path/to/extracted/files Rscript analysis.R
```

The script generates 26 tables and six charts under `results/`. Its 28 R code blocks match the public Kaggle notebook. The notebook runs them through rpy2. No competition files are included in this repository.

**Credits.** Analysis by Fowobaje R. Kayode, with AI assistance. The public notebook code is available under [Apache 2.0](https://www.apache.org/licenses/LICENSE-2.0). Data credit goes to Michael Lopez, Ally Blake, Tom Bliss, Addison Howard and Paul Mooney, NFL Big Data Bowl 2027, Kaggle, 2026. Data use is subject to the competition terms.

[All three projects](../README.md)
