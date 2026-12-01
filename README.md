# Paediatric outpatient sound

Code for data analysis for the paper "Sound-source priorities and noise burden across paediatric outpatient spaces".

## Requirements

R 4.5.3 was used for verification. Install the packages listed in `requirements.csv` with `Rscript install_packages.R`. Package versions used for verification are recorded in that file. Figure rendering uses Helvetica; numerical results do not depend on the font. The resampling and prediction analyses can take several minutes.

## File structure

- `run_all.R`: runs the complete reproduction from the deposited workbook.
- `code/`: seventeen analysis modules, shared data preparation and figure/table generators; `code/assets/` holds the base plan of Figure 1.
- `data/`: place the Zenodo workbook here.
- `display_items.csv`: maps manuscript figure and table numbers to output files.
- `output/figures/`: Figures 1–6 as 600-dpi PNGs.
- `output/tables/`: the four main tables as LaTeX fragments.
- `output/tables/si/`: the 29 supplementary tables as LaTeX fragments.

## Usage

Download version 2 of `p23_paediatric_sound_data.xlsx` from [Zenodo](https://doi.org/10.5281/zenodo.22837948) and place it in `data/`. It contains 219 anonymous respondent records, 88 paired acoustic recordings and 448 one-minute windows of those recordings, with variable and category dictionaries.

From the repository directory, run:

```sh
Rscript install_packages.R
Rscript run_all.R
```

The pipeline reads the workbook, computes the analyses, and writes the paper's six figures and 33 table fragments to `output/`. Intermediate files are temporary and removed when the run finishes. No private source files or precomputed result tables are required. Table fragments use the manuscript's LaTeX packages, including `booktabs` and `makecell`; the Chinese item wording in Table S2 requires a Unicode-capable LaTeX setup.

Verification against the manuscript pipeline reproduced all six figures and 33 table fragments byte for byte. The exact output mapping is in `display_items.csv`.

The code is licensed under MIT. The Zenodo data are licensed under CC BY 4.0.
