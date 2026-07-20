[README.md](https://github.com/user-attachments/files/30187136/README.md)

## Manuscript Title: A proof-of-concept performance evaluation of six large language models for semi-automated data extraction in a systematic review on infectious diseases clinical trials

## Overview

This repository contains the data and analysis code for a proof-of-concept study evaluating the feasibility of using large language models (LLMs) to assist with data extraction in a systematic review of infectious diseases clinical trials. Six LLMs were assessed against a manually extracted gold standard across 50 articles and 49 data fields.

## Repository structure

```
├── README.md
├── LICENSE
├── llm\\\_concordance\\\_analysis.R      # Descriptive statistics and figures
└── data/
    ├── o3\\\_results.csv              # Concordance scores: OpenAI o3
    ├── gpt5thinking\\\_results.csv    # Concordance scores: GPT-5 (thinking)
    ├── gpt5fast\\\_results.csv        # Concordance scores: GPT-5 (instant)
    ├── gemini\\\_pro\\\_results.csv      # Concordance scores: Gemini Pro
    ├── gemini\\\_flash\\\_results.csv    # Concordance scores: Gemini Flash
    └── nlm\\\_results.csv             # Concordance scores: NotebookLM
```

## Data format

Each CSV contains one row per article (n = 50) with the following columns:

* `id\\\_study`, `id\\\_oa`, `id\\\_covidence` — article identifiers
* 49 field columns (named with a leading number, e.g. `1\\\_field`, `2\\\_field`, ..., `49\\\_field`) — each scored as 1 (concordant with gold standard) or 0 (non-concordant)

Concordance was defined as:

* **Exact match** for binary/categorical and numeric fields
* **Manual assessment** for string/text fields, allowing for minor differences in capitalisation, phrase order, abbreviation, punctuation or whitespace only

## Scripts

### `llm\\\_concordance\\\_analysis.R`

Produces all descriptive statistics and figures reported in the manuscript.

**What it does:**

1. Computes article-level concordance (proportion of 49 fields correct) per model
2. Builds a descriptive statistics table: n, mean, SD, SE, 95% CI, median, Q1, Q3, IQR
3. Summarises concordance by field group, data type, and structured vs unstructured fields
4. Generates four figures (saved as 300 dpi PNGs)

**Outputs:**

|File|Description|
|-|-|
|`descriptive\\\_stats\\\_summary.csv`|Per-model article-level statistics|
|`paper\\\_accuracy\\\_per\\\_paper.csv`|Article-level concordance, long format|
|`group\\\_accuracy\\\_summary.csv`|Per-model × field-group summary with 95% CI|
|`type\\\_accuracy\\\_summary.csv`|Per-model × data-type summary with 95% CI|
|`overall\\\_by\\\_type.csv`|Overall concordance by data type (pooled across models)|
|`overall\\\_by\\\_structure.csv`|Overall concordance by structured vs unstructured fields|
|`high\\\_quality\\\_plot1\\\_concordance.png`|Article-level concordance per LLM (mean ± 95% CI)|
|`high\\\_quality\\\_plot2\\\_concordance.png`|Field-group concordance heatmap|
|`high\\\_quality\\\_plot3\\\_concordance.png`|Field-group concordance by LLM (mean ± 95% CI)|
|`high\\\_quality\\\_plot4\\\_concordance.png`|Field-type concordance by LLM (mean ± 95% CI)|

## Requirements

* **R** (developed and tested on version 4.5.0)
* **Packages:** dplyr, readr, tidyr, ggplot2, stringr, purrr

Install all required packages:

```r
install.packages(c("dplyr", "readr", "tidyr", "ggplot2", "stringr", "purrr"))
```

## How to run

1. Clone or download this repository
2. Open `llm\\\_concordance\\\_analysis.R` and update the `setwd()` path (line 56) to point to the folder containing the data CSVs
3. Run the full script in R or RStudio

## Licence

This work is released under the MIT License — see the \[LICENSE] file for details.

## Citation

If you use this code or data, please cite:

Yerramilli A, Blagojevic C, Bryce A, Ovadia A, Slater M, Pryal D, Careaga RE, Moffroid H, Charani E, Daneman N, Ong SWX, Tong SYC; A proof-of-concept performance evaluation of six large language models for semi-automated data extraction in a systematic review on infectious diseases clinical trials, CMI Communications (2026), DOI: 10.1016/j.cmicom.2026.105214

