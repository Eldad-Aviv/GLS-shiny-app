# S1. Global Linguistic Similarity (GLS) User Guide

The GLS graphical user interface (GUI) is an R Shiny app that measures how much language two speakers share across a conversation. It combines each speaker’s turns into one document and compares the pair. This conversation-to-conversation (C2C) approach captures overlap even when speakers use the same words many turns apart.

## Start the app

Install R 4.1 or later and RStudio. Save `app.R` in a writable folder, open it in RStudio and click **Run App**. If packages are missing, run the installation command shown in the R console and restart the app.

When you run the app locally, transcripts stay on your computer. Connect to the internet the first time you use each language or enable its optional GloVe model. The app saves models for reuse.

## Phase 1. Prepare the corpus

1. **Organize the transcripts.** Save each conversation as a separate Word file (`.docx`) in a folder under your home directory. The app skips subfolders. Give each file a unique name. For example, `D01.docx` sets the conversation ID to `D01`.
2. **Label every turn.** Use the same two labels throughout the folder. Start each turn on a new line with a label and a colon or spaced hyphen (`A: Hello` or `A - Hello`). Repeat the label after a manual line break. Enclose timestamps in brackets, as in `A: [00:10] Hello`.

### Example transcript for D01.docx

```text
A: I like coffee. [laughs]
B: I like tea.
A: Green tea?
Experimenter: Thank you.
```

The app removes all text in square brackets, including `[laughs]`. Words in parentheses such as `(laughs)` remain. The app skips unlabeled lines and other speakers’ turns.

3. Click **Select Directory** and choose the folder. Under **Participant Identifiers**, enter two different labels, matching capitalization and omitting punctuation after each label. For D01, replace `Target` and `Regulator` with `A` for **Speaker 1** and `B` for **Speaker 2**.
4. Click **Process DOCX → Corpus**. Check the accepted count and open **Review skipped files and lines** if shown. Each file needs usable speech from both speakers. For D01, expect one accepted conversation and one skipped line (the experimenter).

Check both rows in **Corpus Preview**. For D01, expect “I like coffee. Green tea?” for A and “I like tea.” for B. **Download Corpus (CSV)** saves `dyad_id`, `speaker` and `full_text` for every accepted pair.

## Phase 2. Calculate GLS scores

The Phase 1 corpus loads automatically. If **Calculate GLS Scores** is disabled, return to Phase 1 and check that at least one complete pair was accepted. In **Data Preview**, select **Show full text in preview** to check the transcripts.

Choose one **Language** per run from English (default), Hebrew, Arabic, Spanish, German, French and Russian.

### Choose preprocessing settings

Expand **Text Preprocessing Parameters**. The first four filters affect all measures. Only tokens and lemmas undergo trimming and term frequency–inverse document frequency (TF-IDF) weighting, in that order.

| Setting | Default | Effect when selected |
| --- | --- | --- |
| Remove punctuation | On | Excludes punctuation marks. |
| Remove symbols | On | Excludes symbols such as currency signs. |
| Remove numbers | Off | Excludes standalone numbers. |
| Remove stopwords | On | Excludes common words such as “the” in English. |
| Apply TF-IDF weights | On for batches | Downweights terms found in more documents. |
| Trim infrequent terms | On for batches | Removes terms below the chosen threshold. |

**One conversation.** Trimming and TF-IDF are off by default. With a minimum count of 2, only shared terms survive. TF-IDF gives those terms zero weight, so the cosine is undefined.

**Two or more conversations.** Document frequency counts the speaker documents containing a term. With trimming on, choose **Document frequency type** and set **Minimum document frequency**.

- **Count** (whole number ≥ 0) defaults to 2, meaning at least two speaker documents.
- **Proportion** (0 to 1) sets a fraction. For 10 conversations, 0.25 requires at least 5 of the 20 documents.
- **Rank** (positive integer) keeps the top terms by document frequency, including ties.

### Run the analysis

Optionally select **Compute Semantic Similarity (GloVe)** or **Add Fisher z-transformed scores**. Both are off by default and can be used together.

Click **Calculate GLS Scores**. Read any warnings under **Results need review**, then check the **Cosine Similarity** tab.

**Check D01.** Run the example alone with the English defaults. The speakers share “like” and “tea.” The token cosine is **0.7071**. Select Fisher z to see **0.8814** alongside it.

## Read and export the results

In **Cosine Similarity**, click **Download similarity CSV** for one row per conversation. Use `dyad_id` to link results to study data. The fields `speaker1` and `speaker2` follow the order you entered. The table rounds scores to four decimal places. The CSV retains full precision.

| Measure | What the app compares | Raw CSV field | Fisher z field |
| --- | --- | --- | --- |
| Token | Word form frequencies | `token_cosine` | `z_c2c_token` |
| Lemma | Base form frequencies | `lemma_cosine` | `z_c2c_lemma` |
| POS | Part-of-speech tag frequencies | `pos_cosine` | `z_c2c_pos` |
| Semantic | Mean GloVe vectors for matched lemmas, counting repeats | `semantic_cosine` | `z_c2c_glove` |

Semantic fields require GloVe. The z fields appear only when Fisher z is selected. UDPipe assigns each distinct word form a lemma and part-of-speech (POS) tag without sentence context. For example, it may give “saw” the same tag in “I saw” and “a saw.”

### Interpret the scores

**Raw cosine.** Token, lemma and POS scores range from 0 to 1. Zero means no shared features with positive weight. One means the retained feature vectors are proportional. Semantic scores range from −1 to 1. Higher values indicate greater similarity. GLS alone cannot establish who influenced whom or how much the speakers enjoyed the interaction.

**Fisher z.** The app clips each cosine `r` to [−0.9999999, 0.9999999] before calculating `z = atanh(r)`. This expands differences near the endpoints while keeping values finite. Toggling Fisher z changes the table and the next CSV download without recalculating or replacing the raw scores.

In **Processed Matrices**, use **Choose Matrix** to select a token, lemma or POS document-feature matrix (DFM) or the semantic matrix. Each row represents one speaker in one conversation. The preview shows up to 100 rows and 100 features. Download the matrix for all values.

### Resolve warnings and repeat a run

- **Missing scores.** `NA` means undefined or unavailable and stays missing after Fisher z. If no words remain, relax the filters. If weighting leaves a speaker with all zeros, click **Turn off trimming and TF-IDF** when available, then recalculate.
- **Model errors.** Check the connection and retry. UDPipe is required for scoring. If GloVe fails or a speaker has no matching words, the other scores remain available.
- **Changed inputs.** Repeat Phase 1 for new files, edits or label changes. Recalculate after changing the language, filters, weighting or GloVe. Record all settings and accepted IDs with each export because the batch affects trimming and TF-IDF.
