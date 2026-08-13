ScMultiShiny is a R/Shiny browser for single-cell Multiomic scRNA-seq and scATAC-seq data. A shared landing page routes users to view single-cell RNA and ATAC workspaces while keeping their server logic, data formats, and dependencies isolated.

<img width="1536" height="1024" alt="scMultiShiny_abstract" src="https://github.com/user-attachments/assets/bd697f3b-a12e-4bdf-8b91-86d0846f5413" />


## Features

- One landing page for choosing scRNA-seq or scATAC-seq.
- scRNA-seq views for embeddings, expression, annotations, comparisons, and downloadable figures.
- scATAC-seq views for accessibility, GeneScore, motifs, peaks, regulatory links, and BigWig tracks.
- Built-in upload interfaces for user-provided datasets.
- Small bundled demonstration datasets, allowing a new clone to run immediately.
- Independent module loading: one unavailable module does not prevent the landing page or the other module from opening.

## Requirements

- R 4.4 or newer is recommended.
- Bioconductor packages compatible with the installed R release.
- System libraries required by `rtracklayer`, `ArchR`, and their dependencies.
- A modern web browser.

ArchR can take longer to install than the other dependencies. See the [ArchR installation documentation](https://www.archrproject.com/bookdown/install-the-archr-package.html) if its automated installation fails.

## Installation

Clone the repository and install the dependencies:

```bash
git clone https://github.com/YOUR-GITHUB-USERNAME/ScMultiShiny.git
cd ScMultiShiny
Rscript scripts/install_dependencies.R
```

Replace `YOUR-GITHUB-USERNAME` after creating the GitHub repository.

## Run locally

From the repository root:

```bash
Rscript -e 'shiny::runApp(".")'
```

Or from R:

```r
shiny::runApp("path/to/ScMultiShiny")
```

The terminal prints a local URL. Open that URL and select the scRNA or scATAC module.

## Validate a clone

Run the structural and example-data check before launching or publishing:

```bash
Rscript scripts/check_project.R
```

The check verifies both example datasets and reports their dimensions.

## Repository structure

```text
ScMultiShiny/
├── app.R                         # Shiny entry point and module dispatcher
├── R/router.R                    # landing page, navigation, and module loader
├── scripts/
│   ├── install_dependencies.R    # CRAN, Bioconductor, and ArchR setup
│   └── check_project.R           # repository and demo-data validation
└── modules/
    ├── scrna/
    │   ├── app.R
    │   ├── R/helpers.R
    │   ├── data/example_sce.rds
    │   └── scripts/              # RNA data preparation utilities
    └── scatac/
        ├── app.R
        ├── R/app_viewer_logic.R
        ├── data/                 # example bundle and BigWig tracks
        └── scripts/              # ArchR data preparation utilities
```

The modules are intentionally isolated because the original viewers contain overlapping Shiny input and output IDs. The router displays only one assay workspace per session and starts the matching data-backed server.

## Use your own data

### scRNA-seq

Place an app-ready Seurat or `SingleCellExperiment` object at:

```text
modules/scrna/data/sce.rds
```

When `sce.rds` is absent, the application uses `modules/scrna/data/example_sce.rds`. Preparation utilities and expected formats are documented in [modules/scrna/README.md](modules/scrna/README.md) and [modules/scrna/data/README.md](modules/scrna/data/README.md).

### scATAC-seq

Place the prepared bundle at:

```text
modules/scatac/data/archr_shiny_bundle.rds
```

Put referenced BigWig files beneath `modules/scatac/data/`, using the relative paths stored in `track_info$bw_file`. Bundle fields and ArchR preparation utilities are documented in [modules/scatac/README.md](modules/scatac/README.md) and [modules/scatac/data/README.md](modules/scatac/data/README.md).

Large and private analysis objects are ignored by Git. Review `git status` before every push to ensure no protected sample or patient data are included.

Create the empty repository on GitHub before adding the remote. Do not add a second README or license through the GitHub form because this project already provides them.

## Deployment notes

- The repository can be deployed to a Shiny Server or container with the repository root as the application directory.
- Confirm that the host provides the system requirements for Bioconductor, `rtracklayer`, and ArchR.
- For production data, use external or mounted storage instead of committing large RDS, HDF5, BigWig, or patient-level files.
- Increase `shiny.maxRequestSize` deliberately if uploads larger than the current application limit are required.

## License

ScMultiShiny is released under the [MIT License](LICENSE).
