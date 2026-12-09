# hatchR_shiny
Source code for Shiny app associated with hatchR package

## Running the app locally

The app needs spatial and Siegel predicted water temperature data (~1.6 GB) that is too large for the repo. It's distributed as a release asset.

1. Clone the repo (or download the source) and check out the branch you want.
2. Download `hatchr_data.tar` from the [`data-v1` release](https://github.com/efelts-usfws/hatchR_shiny/releases/tag/data-v1).
3. Extract it into `data-raw/` from the repo root:

   ```sh
   tar -xf hatchr_data.tar -C data-raw/
   ```

   `tar` is built into macOS, Linux, and Windows 10+ (run it from PowerShell or Command Prompt).

   You should end up with:

   ```
   data-raw/
   ├── flowlines.gpkg
   ├── hucs.gpkg
   └── siegel_parquet/
       └── huc8=.../
   ```

4. Open `hatchR_shiny.Rproj` in RStudio, install the packages listed at the top of `app.R`, and run `app.R`.
