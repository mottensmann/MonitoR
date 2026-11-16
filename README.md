
## `MonitoR` package

*Under development*

------------------------------------------------------------------------

This package provides workflows in form of `R Markdown` templates &
`Shiny-Apps` for processing monitoring data, for now mostly focusing on
the analysis of long audio files obtained by deploying passive acoustic
monitoring (PAM) devices. The package partly relies on
[NocMigR2](github.com/mottensmann/NocMigR2). See details there.

To install the package, use [pak](https://github.com/r-lib/pak):

``` r
if (!"pak" %in% installed.packages()) install.packages("pak")
pak::pak("mottensmann/MonitoR", dependencies = TRUE)
```

Load the package once installed:

``` r
library(MonitoR)
```

## `Shiny-App`

### `PAM`

Toggling the entire processing pipeline (formatting, classification,
inspecting results) using a shiny app. The classification is performed
using [birdnetR](github.com/birdnet-team/birdnetR):

``` r
pam_app(display = "external")
```

<img src="README_files/app1.png" width="1408" style="display: block; margin: auto;" /><img src="README_files/app2.png" width="512" style="display: block; margin: auto;" /><img src="README_files/app3.png" width="512" style="display: block; margin: auto;" /><img src="README_files/app4.png" width="512" style="display: block; margin: auto;" />

### `NocMig`

Toggling the entire processing pipeline (formatting, classification,
inspecting results) using a shiny app. The classification is performed
using [birdnetR](github.com/birdnet-team/birdnetR):

``` r
nocmig_app(display = "external")
```

## `Render Spectrogram video`

Render spectrogram as mp4 video clip

``` r
## NOT RUN
wav2video(wav = system.file("extdata", "20211220_064253.wav", package = "MonitoR"))
```

## `Rename nest cam images`

Monitoring of nest sites with cameras can result in huge quantities of
images, with files named in sequential order. The function
`rename_photo2datetime` helps to rename photo and video files based on
embedded timestamps of the meta-data (EXIF)

``` r
## NOT RUN
path <- "Path2Files/"
id <- "YEAR_ID"
rename_photo2datetime(input_dir = path, prefix = id, recursive = T, output_dir = file.path(path,
    "renamed"))
```

## `RMarkdown Templates`

`MonitoR` provides RMarkdown templates to set-up post-processing and
validation of audio data classified using
[BirdNET-Analyzer](https://github.com/kahst/BirdNET-Analyzer). Using
`RStudio` these are accessible via `File -> New File -> RMarkdown`

### `birdnet`

- 1)  Preprocessing of audio data (renaming to datetime, removing
      unnecessary file prefixes)
- 2)  Extracting results obtained by using a AI-based classifier with
      [BirdNET-Analyzer](https://github.com/kahst/BirdNET-Analyzer)
- 3)  Archiving manually verified records to a xlsx-database

*Not further developed. Easier implementation provided in form of the
Shiny-App*

### `nestcamera`

- 1)  Preprocessing of photos (renaming to datetime and resorting)
