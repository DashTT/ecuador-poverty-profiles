# Poverty and employment in Ecuador · ENEMDU 2024

*By David Escobar · Based on joint coursework with Juan Andrade*

How much can work patterns differ at similar income levels? I used R to study **57,148 records** from Ecuador’s 2024 employment survey, focusing on people living in income poverty. Principal component analysis (PCA) and k-means helped me identify four employment profiles.

In two of those profiles, nearly everyone was recorded as employed and median household incomes per person were just **21 cents apart**. They differed sharply in how common second jobs were. Just **1.69%** of people in profile C2 reported multiple jobs, compared with **100%** in C3.

| Survey responses | Profile C2 | Profile C3 |
| --- | ---: | ---: |
| Median household income per person | USD 62.50 | USD 62.29 |
| People who answered the job count question | 16,023 | 1,312 |
| People who reported more than one job | 271 (1.69%) | 1,312 (100%) |
| Mean weekly hours in the second job | **5.26** | **11.53** |

I [checked the job counts](results/cluster_profiles.csv) before comparing hours. All 15,752 people in C2 who left second-job hours blank reported just one job. The averages therefore cover only the 271 people in C2 and 1,312 in C3 who reported multiple jobs.

[Reproduce from source](#reproduce-from-source) · [Check the results offline](#verify-the-results) · [Follow the sample selection](results/population_flow.csv) · [My role](#my-role-and-data-source)

## The four profiles

I numbered the profiles from largest to smallest. Hours worked helped define the groups, so differences in hours alone cannot validate the model.

![Four profiles from 57,148 records. Mean second-job hours among people who reported them were 5.26 in C2 and 11.53 in C3. C4 had no reported second-job hours.](results/analysis_overview.png)

The [profile summaries](results/cluster_profiles.csv) cover all ages, including children under 15. The employment column shows the share of all records in each group with activity codes 1–6. A working-age employment rate would use a different denominator. Household income per person (`ingpc`) appears on each household member’s record, so each person contributes to the median.

| Profile | Records | Sample share | Recorded as employed | Median household income per person |
|---|---:|---:|---:|---:|
| C1 · Mostly outside recorded employment | 39,398 | 68.94% | 8.92% | USD 60.80 |
| C2 · Work concentrated in the primary job | 16,023 | 28.04% | 99.59% | USD 62.50 |
| C3 · More hours in a second job | 1,312 | 2.30% | 97.87% | USD 62.29 |
| C4 · Longer periods without work | 415 | 0.73% | 0.00% | USD 55.00 |

The two remaining profiles show why a missing job count matters. In C1, only 4,694 of 39,398 people answered the question. The chart uses those 4,694 responses to calculate the share with multiple jobs. In C4, nobody answered, so both the share and the average hours appear as N/A.

What distinguishes C4 is time out of work. Across the 415 records, the [model inputs](results/cluster_feature_means.csv) average 36.01 weeks without work and 30.30 weeks spent looking for a job. These averages include zeros for questions I treated as skipped.

These figures describe an unweighted sample. National estimates would require survey weights and design information. The profiles cannot establish causation or predict an individual’s risk of poverty.

### Why I kept four profiles

I tested models with 2 to 10 clusters. All nine converged. The [Calinski–Harabasz score](results/cluster_selection.csv), which compares separation between groups with variation within them, favored **two clusters** (11,582.88). The four-cluster model scored 9,226.36. I kept the four-cluster design from the original coursework because it let me examine second jobs and long job searches separately.

## Reproduce from source

Install `data.table` once in R with `install.packages("data.table")`. The reference run used R 4.5.1 and data.table 1.17.8. Run this command from the repository root.

```sh
Rscript --vanilla reproduce.R
```

If your terminal cannot find `Rscript`, open R or RStudio in the repository root and run `source("reproduce.R")`.

On the first run, [reproduce.R](reproduce.R) downloads the [annual ZIP from INEC](https://www.ecuadorencifras.gob.ec/documentos/web-inec/EMPLEO/2024/anual/2_BDD_DATOS_ABIERTOS_ENEMDU_2024_CSV.zip) (14 MB), extracts only the person records (139 MB) and verifies the CSV checksum against [the reference run](results/run_metadata.csv). It saves the CSV under `data/` and removes the temporary ZIP. Later runs verify and reuse the CSV offline. Git ignores both `data/` and `rerun/`.

The script then runs [the analysis](analyze.R) and compares all ten tables in `rerun/` with `results/`. A successful run ends with `All 10 rerun tables match the reference analysis.` The new chart is in `rerun/analysis_overview.png`.

If you already have the data, place the original `BDDenemdu_personas_2024_anual.csv` in `data/` and use the same command. If the checksum differs, the script stops and leaves your file untouched. Move it aside and rerun to download a fresh copy. If the download is unavailable, the [INEC survey page](https://www.ecuadorencifras.gob.ec/enemdu-anual-2024/) lists the source materials.

### Run the steps separately

To use a CSV stored elsewhere, pass its path as the first argument.

```sh
Rscript --vanilla analyze.R "data/BDDenemdu_personas_2024_anual.csv" rerun
Rscript --vanilla checks.R rerun
```

The comparison checks the source fingerprint and model settings. It permits differences in the source filename and software versions and uses R’s `all.equal` with a tolerance of `1e-8` for numerical tables.

## Verify the results

This offline check of the published tables only requires base R.

```sh
Rscript --vanilla checks.R
```

[The checks](checks.R) cover record counts, missing-value accounting, PCA dimensions, cluster diagnostics and the income and hours comparison above. The chart check confirms that the file exists and is nonempty.

## From raw records to profiles

### 1. Select people living in income poverty

I started with [341,394 person records](results/population_flow.csv) from the National Survey of Employment, Unemployment and Underemployment (ENEMDU), published by Ecuador’s national statistics institute (INEC). I selected the **57,726** records INEC classified as living in income poverty (`pobreza = 1`). Of the remaining records, 281,770 fell outside income poverty and 1,898 lacked a classification.

The original class project used an average income threshold and analyzed 57,038 records. For this version, I switched to INEC’s classification and revised how I handled missing values. I kept the original field names so each rule can be checked against the survey dictionary.

### 2. Distinguish skipped questions from unknown amounts

To decide when a blank meant zero hours, I paired two [INEC survey questions](https://www.ecuadorencifras.gob.ec/documentos/web-inec/Estadisticas_Sociales/TIC/2024/202407_Formulario_ENEMDU_Julio_2024.pdf#page=14). One asks how many jobs the person held last week (`p50`). The other asks about usual weekly hours in a second job (`p51b`). Before trimming, the [57,726 records](results/data_quality.csv) fell into three groups.

| Job count | Records | How I handled second-job hours |
|---|---:|---|
| One job | 20,536 | The hours question did not apply. I used a structural zero for clustering. |
| More than one job | 1,908 | Everyone reported hours. I kept those answers for clustering and for the averages after trimming. |
| No job count recorded | 35,282 | Both fields were blank. I assumed the question was skipped and used zero only for clustering. |

The [clustering inputs](results/cluster_feature_means.csv) retain zeros because having no second job is part of a person’s work pattern. For the weekly averages, I divide reported hours by the number of people who actually held multiple jobs. In C2 that works out to 1,426 hours divided by 271 people, or 5.26 hours per week.

I kept job count out of PCA and used it to check the data and calculate the shares. The analysis stops if the responses conflict or someone with multiple jobs lacks valid second-job hours. It also rejects a blank job count when the record shows primary-job hours or an employed status.

Income questions raised a similar issue. Someone who receives no pension can skip the amount question (`p72b`), while a recipient may leave the amount unknown. I recorded 51,361 confirmed skips and 5,203 assumed skips as zeros. For 15 coded nonresponses, I used the median reported pension of USD 116.

| Source condition | Treatment in the model |
|---|---|
| Recorded amount, including zero | Keep the observed value. |
| Blank after a negative answer to a screening question | Record zero for the skipped activity or amount. |
| Blank without evidence that an answer was expected | Assume no recorded activity and count these zeros separately. |
| Expected but missing amount, including missing per capita income | Use the feature’s median across valid observations. |
| Documented `999999` monetary nonresponse, `999` for selected hours or weeks except `p51b`, or `99` for years worked | Use the observed median for that feature. |
| Labor income `ingrl = -1` | Count the loss code separately. Use zero in the model and exclude it from reported-income statistics. |
| Duplicate column, missing required field, invalid person ID or unexpected numeric code such as `999999` in hours | Stop and identify the input problem. |

The [quality table](results/data_quality.csv) separates observed zeros, confirmed and assumed skips, coded nonresponses and median replacements for every feature. The rules draw on table 14 of [INEC’s 2024 user guide](https://www.ecuadorencifras.gob.ec/documentos/web-inec/EMPLEO/2024/anual/Guia_de_usuario_BDD_ENEMDU_anual_2024.pdf) and the SPSS value labels. Assumed zeros and imputation can affect the apparent differences between groups.

### 3. Prepare the variables and fit the models

After preparing all 26 variables, I used squared Mahalanobis distance to identify unusual combinations of responses. Trimming the 578 records above the 99th percentile left **57,148 records** for clustering. This step can exclude rare but valid responses.

The variables mix hours, weeks and dollars, so I centered and standardized them before PCA. The first 14 components retained [80.87% of the variance](results/pca_variance.csv). To keep signs consistent across runs, I oriented each component so the loading with the largest magnitude was positive. The results include the [full loadings](results/pca_loadings.csv) and the [four largest by magnitude per component](results/pca_top_loadings.csv).

I ran Lloyd’s k-means algorithm on the 14 component scores for each cluster count from 2 through 10. I set the random seed to 123 and used 25 starts with a 300-iteration limit. The results include the within-cluster sums of squares, Calinski–Harabasz scores and [four fitted centers](results/cluster_centers.csv).

## My role and data source

Juan Andrade and I worked on the original study for Statistics IV at Pontificia Universidad Católica del Ecuador. We prepared the survey data together. I ran PCA, implemented k-means and interpreted the four profiles.

For this version, I used INEC’s income-poverty classification, revised how I handled missing values and added checks for the model results. I share the code and aggregate tables here. The survey records and household and person identifiers stay out of Git.

I used [INEC Ecuador’s 2024 annual ENEMDU person data](https://www.ecuadorencifras.gob.ec/enemdu-anual-2024/). The dataset metadata lists [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
