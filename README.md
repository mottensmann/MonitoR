
## `MonitoR` package

*Under development*

------------------------------------------------------------------------

Provides workflows (`Shiny-Apps` and `R Markdown` templates) to process
monitoring data, mainly focusing on the analysis of long audio files
obtained by deploying passive acoustic monitoring (PAM) devices. Audio
classification is executed using
[birdnetR](https://github.com/birdnet-team/birdnetR), currently tailored
to match the developmental version 0.3.3.9, thus allowing to deploy
models **BirdNET v2.4**, **BirdNET v3.0** and **Perch v2**.

To install the package, use [pak](https://github.com/r-lib/pak):

``` r
if (!'pak' %in% installed.packages()) install.packages("pak")
pak::pak("mottensmann/MonitoR", dependencies = TRUE)
```

Load the package once installed:

``` r
library(MonitoR)
```

### Updating to `BirdNET v3.0`

Moving from v2.4 to v3.0 brings the following changes to species lists:
\* `11725` *vs* `6522` classes (+5203) \* Updated taxonomy (e.g. now
only *Acanthis flammea* vs.*Acanthis cabaret*, *Acanthis flammea* &
*Acanthis hornemanni*), *Astur gentilis* instead of *Accipiter gentilis*
etc.

## `Shiny-App`

### `PAM`

Toggling the entire processing pipeline (formatting, classification,
inspecting results) using a shiny app. The classification is performed
using [birdnetR](github.com/birdnet-team/birdnetR):

``` r
## Run app
pam_app(display = "external")
```

The screenshots below provide an overview of the Shiny-App layout.
*Note: Screenshots show an earlier version of the app that has been
further developed since then*.

<img src="README_files/app1.png" alt="" width="1408" style="display: block; margin: auto;" /><img src="README_files/app2.png" alt="" width="512" style="display: block; margin: auto;" /><img src="README_files/app3.png" alt="" width="512" style="display: block; margin: auto;" /><img src="README_files/app4.png" alt="" width="512" style="display: block; margin: auto;" />

### `NocMig`

Toggling the entire processing pipeline (formatting, classification,
inspecting results) using a shiny app. The classification is performed
using [birdnetR](github.com/birdnet-team/birdnetR):

``` r
## Run app
nocmig_app(display = "external")
```

## `Render Spectrogram video`

Render spectrogram as mp4 video clip

``` r
wav2video(wav = system.file("extdata", "20211220_064253.wav", package = "MonitoR"))
```

## `Rename nest cam images`

Monitoring of nest sites with cameras can result in huge quantities of
images, with files named in sequential order. The function
`rename_photo2datetime` helps to rename photo and video files based on
embedded timestamps of the meta-data (EXIF)

``` r
rename_photo2datetime(
  input_dir  = "Path2Files/", 
  prefix     = 'YEAR_ID' , 
  output_dir = file.path(path, 'renamed'))
```

## `RMarkdown Templates`

`MonitoR` provides RMarkdown templates to set-up post-processing and
validation of audio data classified using
[BirdNET-Analyzer](https://github.com/kahst/BirdNET-Analyzer). Using
`RStudio` these are accessible via `File -> New File -> RMarkdown`

### `nestcamera`

- Preprocessing of photos (renaming to datetime and resorting)
