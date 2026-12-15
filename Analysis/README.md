# Global Linguistic Similarity

Run all ten analysis steps from **main.R**. The defaults reproduce the archived analysis. The four processed datasets must be obtained separately.

## Run in RStudio

1. Extract the ZIP and open **GLS.Rproj**. We tested the analysis with R 4.5.0. On Windows, use 64-bit Intel/AMD R 4.5.x for setup without Rtools.
2. Copy the four files listed below into **input/**. Use the original processed files before turn filtering and merging.
3. Open **main.R** and click **Source**. If prompted, approve the first-time setup. It restores the study packages locally and downloads any missing models. The largest download is the 862 MB GloVe archive.

```text
artwalk_clean.rds
candor_clean.rds
switchboard_clean.rds
LF_Podcast_clean.rds
```

The console shows progress through the ten steps. A complete study run ends with **533 dyads across 4 corpora**. Each run rebuilds the outputs. Check `data/run_status.txt` if a run is interrupted.

## Find the results

| Result | Location |
| --- | --- |
| AUC table | `data/auc_publication_table.csv` |
| Bootstrap comparison | `data/auc_diff_ridges_bottom.pdf` |
| Correlations and odds ratios | `data/prediction_results/` |
| Interaction quality and condition figures | `figures/` |

<details>
<summary>Other ways to run the analysis</summary>

From a terminal in the project folder, run `Rscript --vanilla main.R --setup`. The flag permits installation and downloads if required. Later runs can use `Rscript --vanilla main.R`.

Windows x64 with R 4.5.x downloads the recorded package versions as precompiled ZIPs from dated Posit Package Manager repositories. These go in `r-lib/win-4.5/`. After an interrupted setup, restart R and source **main.R** again to reuse completed packages. Other platforms and R versions use `renv` and may require build tools.

The existing `corpora/<corpus>/processed/` layout also works. Use one input location per corpus. To reuse an existing model, set `GLS_UDPIPE` or `GLS_GLOVE` to its full file path before running. The analysis uses English EWT 2.5 and the first 100,000 entries in GloVe 6B 300d.

The ten numbered scripts implement the analysis. The other files in `scripts/` handle setup, shared functions and package versions. Input fingerprints, settings and session information are saved in `data/`.

</details>

<details>
<summary>Replication settings</summary>

The defaults use seed 42, 1,000 pseudo-dyads and 1,000 paired bootstrap draws per corpus. Similarity uses unit-normalized turn vectors. Social models use Fisher-transformed scores. CANDOR survey averages use the original processed rows before turn merging.

The AUC table uses raw similarity and automatic ROC direction. The original pseudo-dyads use the first observed role order and the same shifted turn pairs for both methods. This omits the first speaker’s final matched turn and the second speaker’s first matched turn. Set `GLS_PSEUDO_MODE=matched` in a separate copy to include both endpoints for C2C and put the podcast host first.

The bootstrap ranks logistic model scores before conversion to probabilities to avoid numerical ties. Original probability-based differences are preserved in `AUC_Diff_response` in `data/bootstrap_results_full.rds`. See `data/bootstrap_diagnostics.csv` for fit warnings.

</details>
