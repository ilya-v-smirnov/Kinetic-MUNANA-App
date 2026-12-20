# Kinetic MUNANA App

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25433707.svg)](https://doi.org/10.5281/zenodo.25433707)

A Shiny app that turns kinetic MUNANA assay readings into Michaelis–Menten parameters (Km and Vmax with 95% confidence intervals) to measure how antibodies affect influenza A virus neuraminidase activity.

Companion software to: Smirnov IV, Besavilla DF, Schön K, Axelsson H, Angeletti D. *Kinetic MUNANA assay reveals functionally relevant antibody epitopes on Influenza A virus neuraminidase.* **npj Viruses** 3, 40 (2025). [doi:10.1038/s44298-025-00123-y](https://doi.org/10.1038/s44298-025-00123-y)

Developed in 2021–2022 at the University of Gothenburg (Angeletti lab).
In 2026 the repository was tidied and several bugs fixed with AI coding assistance; the analysis methods are unchanged.

![Loading example data](doc/screenshots/loading_files.png)

| Michaelis–Menten fits | Km vs Vmax with 95% CI |
|---|---|
| ![Michaelis–Menten plots](doc/screenshots/mm_plots.png) | ![Km vs Vmax](doc/screenshots/km_vmax.png) |

## Features

- Reads plate-reader data (Excel or CSV) for a 96-well plate, with templates for every input table.
- Converts fluorescence to 4-MU concentration with a linear or log-linear standard curve, with optional correction for MUNANA's own fluorescence.
- Estimates initial reaction velocities from progress curves.
- Fits Michaelis–Menten models by non-linear least squares and reports Km and Vmax with 95% confidence intervals.
- Compares Km and Vmax of each sample against a reference, with optional p-value adjustment.
- Exports tables to Excel and a full assay report to Word.
- Utilities: substrate/product brightness difference, emission spectra, and assay planning.
- Built-in example data that can be loaded with one click or downloaded.

## Quick start

Requires R ≥ 4.5 (tested with 4.6.1). From the project folder, in R:

```r
renv::restore()   # once: installs the package versions recorded in renv.lock
shiny::runApp()
```

In the app, press **Load example** on the *Loading files* tab, then **Calculate** on the *Standard* tab. A detailed guide is in [doc/User Manual.pdf](doc/User%20Manual.pdf) and on the app's *User Manual* tab.

## Example data

Found in [`Sample Data Sets/`](Sample%20Data%20Sets) and on the app's *Sample Data Sets* tab, where each set can be loaded into the app or downloaded.

| Data set | What it is | Where to use it |
|---|---|---|
| PR8 + NPR-07/10/11 | Kinetic MUNANA assay of PR8 (H1N1) virus with anti-NA mAbs NPR-07, NPR-10 and NPR-11 (10 µg/ml); PR8 alone and with an irrelevant IgG as controls. Standard, sample and RFU tables. | Main workflow |
| PR8 + NPR-05/07/11 | Same design with mAbs NPR-05, NPR-07 and NPR-11; PR8 with an irrelevant IgG as control. | Main workflow |
| Brightness difference | Serial dilutions of 4-MU and MUNANA of known concentration. | Utilities → Brightness Difference |
| 4-MU & MUNANA spectra | Emission spectra (400–500 nm) of 4-MU and MUNANA excited at 355 ± 9 nm. | Utilities → Spectrum Analysis |

## How to cite

If you use this app, please cite the article above. To cite the software itself, use its Zenodo archive: [doi:10.5281/zenodo.25433707](https://doi.org/10.5281/zenodo.25433707) for all versions, or [doi:10.5281/zenodo.25433708](https://doi.org/10.5281/zenodo.25433708) for v1.0.0, a maintenance release of the software used in the article (calculation methods unchanged); full metadata is in [CITATION.cff](CITATION.cff) (GitHub's *Cite this repository* button).

## Author

Ilya V. Smirnov, Department of Microbiology and Immunology, University of Gothenburg. Questions and bug reports: [GitHub issues](https://github.com/ilya-v-smirnov/Kinetic-MUNANA-App/issues).

## License

MIT, see [LICENSE](LICENSE).
