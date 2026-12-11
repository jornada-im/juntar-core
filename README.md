# juntar-core

This is a collection of code and documentation for preparation, quality control, and publication of Jornada's core, long-term datasets. Scripts here assemble data files from various sources, improve the quality and consistency of data, and generate analysis- and publication-ready datasets. These scripts and associated documentation are for "core" Jornada datasets, which are mostly composed of the long-term experiment and monitoring data managed by the Jornada field crew. Contact the Jornada data managers with questions (jornada.data@nmsu.edu).

## Directory Tree

```
|-- analysis                              - Analysis notebooks and scripts
|-- build_dataset                         - Build scripts for data files
|   |-- jrn011_npp                        -   JRN Study 011:  NPP study
|   |   |-- build_210011002_quadmeas.R    -     Build dataset 002
|   |   `-- (...)                         -     ... more scripts
|   |-- jrn262_ecotone                    -   JRN Study 262: Ecotone
|   |   `-- build_210262008_rodent.R      -     Build dataset 008
|   |-- jrn413_csis                       -   JRN Study 413: Cross-scale
|   `-- (...)                             -   More projects...
|-- config.R                              - Configure paths/environment
|-- py                                    - Common Python files
|-- R                                     - Common R files
`-- README.md                             - This file
```
## Setting up your environment

The scripts in this repository rely on several related R packages, including [`juntar`](https://github.com/jornada-im/juntar) for data preparation and quality control, and [`jerald`](https://github.com/jornada-im/jerald) for metadata management and publication. Install them according to the instructions on the repository pages. They will also bring along some other "tidyverse" requirements like `dplyr` and `readr` that are used here.

Successfully running scripts in this repository requires setting up your R environment with access to the necessary file paths and system credentials. This is handled by placing a `.Renviron` file with the necessary information in your project directory (which can be this repository directory). When R starts in the project directory it reads the `.Renviron` file and sets the environmental variables needed by the scripts. The `config.R` script, which is sourced at the start of most scripts, reads these variables and create paths and other configurations used in the code.  A template `.Renviron` file is in the `juntar` repository under `inst/`, which, if `juntar` is installed, will be accessible from R with `system.file(".Renviron.template", package="juntar")`. If you are on the Jornada IM team you can also ask Greg for a mostly-filled-out `.Renviron`. **Please don't publicly share `.Renviron` files or commit them to version control.**

## Preparing and publishing a dataset

1. Run the appropriate build script for the dataset. Be sure to check unique categorical or missing values, substitutions, diagnostic figures, and other QA/QC features of the script.
2. Make any necessary changes to the metadata in `jrn_metabase` (ask Greg if you need an account)
3. Do a dry-run of publishing the dataset using the `jerald` package:

    ```r
    library(jerald)
    publish_dataset(dataset_id, repo, data_path, cred_path, dry_run=TRUE, s3_upload=TRUE)
    ```
    Where `dataset_id` is the numerical identifier for the dataset (210001001), `repo` is the name of the repository to publish to ("edi.staging" or "edi.production"), `data_path` is the path to the data (usually set as a variable in your build script), and `cred_path` is the path to your credentials R file. This will create and validate the EML, but not publish it. If you encounter errors here, you probably have issues in the metadata.
4. Publish the dataset to EDI's staging environment (as appropriate):

    ```r
    publish_dataset(210000001, "edi.staging", out_path, "~/Desktop", dry_run=FALSE, s3_upload=TRUE)
    ```
    Note that `dry_run` is set to `FALSE` now.
5. When you are satisfied with the dataset as it is in the staging environment you can change the EDI environment to "production" and publish there.

**NOTE! When publishing to EDI, you must have an API key from the correct EDI environment (staging or production) in your `.Renviron` file. This may mean commenting/uncommenting the correct key in `.Renviron` and restarting R when necessary.**