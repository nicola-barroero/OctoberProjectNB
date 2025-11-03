# OctoberProjectNB

**OctoberProjectNB** is a modular R package implementing a complete **multi-omics integration workflow** using the `data.table` framework.  
It provides a set of high-performance, reproducible, and composable functions (`task01_dt` – `task13_dt`) that collectively handle clinical, genomic, and single-cell data in a unified pipeline.

---

## 🔬 Overview

This package was developed to **integrate heterogeneous biological data** — from clinical lab values and vital signs to ATAC-seq peaks, gene annotations, SNP variants, and single-cell clustering outputs — using fast and explicit data joins.  

Each module (Task 1–13) represents one analytical stage that can be run independently or combined into a complete analysis pipeline.

| Task Range | Category | Description |
|-------------|-----------|-------------|
| 1–5 | Clinical Data | Lab normalization, reference ranges, abnormal rate summaries |
| 6 | Temporal Data | Nearest-time matching between lab draws and vital signs |
| 7–10 | Genomic Data | ATAC peak filtering, gene overlaps, and expression summarization |
| 11–12 | Variants & Cohorts | SNP-to-gene mapping, merging of multi-cohort sample metadata |
| 13 | Single-Cell Integration | Cell-type annotation and cluster association across normal/tumor tissues |

---

## ⚙️ Installation

You can install the development version directly from a local source or GitHub:

```r
# From local source
devtools::install_local("path/to/OctoberProjectNB")

# (Optional) from GitHub if published
# devtools::install_github("yourusername/OctoberProjectNB")
```

Then load the package:

```r
library(OctoberProjectNB)
```

---

## 🧬 Example Usage

### Example 1: Classify clinical labs vs reference intervals (Task 5)

```r
labs <- fread("data/clinical_labs.csv")
refs <- fread("data/lab_reference_ranges.csv")

result <- task05_dt(labs, refs)
head(result$dt_result$by_lab)
```

### Example 2: Match vitals to labs and correlate CRP vs HR/SBP (Task 6)

```r
labs   <- fread("data/clinical_labs.csv")
vitals <- fread("data/vitals_time_series.csv")

t6 <- task06_dt(labs, vitals)
t6$dt_result$correlations
```

### Example 3: ATAC peak–gene overlap and coverage (Task 10)

```r
peaks <- fread("data/atac_peaks.bed.csv")
genes <- fread("data/gene_annotation.bed.csv")

t10 <- task10_dt(peaks, genes)
head(t10$dt_result$top_genes)
```

### Example 4: Integrate single-cell clusters and tissue origin (Task 13)

```r
integration <- fread("data/annotated_GSM3516673_normal_annotated_GSM3516672_tumor_SeuratIntegration.csv")
celltypes   <- fread("data/nt_combined_clustering.output.csv")

t13 <- task13_dt(integration, celltypes)
t13$dt_result$plot
```

---

## 📘 Vignette

A full vignette demonstrating the **complete workflow** — from clinical preprocessing to single-cell integration — is included with the package:

```r
browseVignettes("OctoberProjectNB")
```

Or open it directly after installation:
> *“Integrated Multi-Omics Analysis Workflow (OctoberProjectNB)”*

---

## 🧠 Core Design Principles

- **Modularity:** Each task is an independent, composable analysis step.  
- **Reproducibility:** All joins are explicit and deterministic.  
- **Performance:** Implemented entirely in `data.table` for large-scale datasets.  
- **Transparency:** Each task includes clear outputs and intermediate summaries.  
- **Biological interpretability:** Designed around real experimental structures (clinical labs, genomics intervals, variant annotation, cell clustering).

---

## 📂 Directory Structure

```
OctoberProjectNB/
├── R/
│   ├── task01.R  … task13.R
├── data/
│   ├── clinical_labs.csv
│   ├── gene_annotation.bed.csv
│   ├── variants.csv
│   └── ...
├── vignettes/
│   └── Integrated_MultiOmics_Workflow.Rmd
├── man/
│   └── taskXX_dt.Rd
├── DESCRIPTION
├── NAMESPACE
└── README.md
```

---

## 🧪 Reproducibility

Each task produces deterministic outputs and returns tidy `data.table` objects suitable for downstream analysis or visualization.  
To ensure reproducibility:

```r
set.seed(42)
```

All results, including figures and tables, can be regenerated exactly by re-running the vignette.

---

## 🧾 Citation

If you use **OctoberProjectNB** in published work, please cite it as:

> Nicola (2025). *OctoberProjectNB: A data.table-based framework for multi-omics integration.*  
> Version 0.1.0. GitHub repository.

---

## 🧩 License

MIT License © 2025 Nicola

---

## 📞 Contact

For questions, contributions, or bug reports:

- **Author:** Nicola  
- **Email:** nbarroero@gmail.com  
- **Issues:** [GitHub Issues Page](https://github.com/yourusername/OctoberProjectNB/issues)

---

*OctoberProjectNB — Efficient, reproducible, and interpretable multi-omics analysis in R.*
