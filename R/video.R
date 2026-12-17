#' Generate a video with a scrolling spectrogram
#'
#' @description
#' Renders a spectrogram of a wave file as a sequence of PNG frames (a window of
#' `window_s` seconds centred on a moving cursor) and combines frames and audio
#' into an mp4 file with [ffmpeg](https://ffmpeg.org).
#'
#' @details
#' The spectrogram of the whole (selected) recording is computed in one go, so
#' memory use grows with recording length. For long recordings select a section
#' with `start` and `dur`. Rendering thousands of frames is slow; lower `fps`
#' or use `cores > 1` (not available on Windows).
#'
#' @param wav Path to a wave file (.wav).
#' @param out Path of the output mp4 file. Defaults to `wav` with the extension
#'   replaced by `.mp4`. Must differ from `wav`.
#' @param start Start within the recording in seconds. Defaults to `0`.
#' @param dur Duration to render in seconds. `NULL` (default) renders until the
#'   end of the recording.
#' @param fps Frames per second. Defaults to `25`.
#' @param window_s Visible time window in seconds. Defaults to `10`.
#' @param fmax Maximum frequency in kHz. Defaults to `10`.
#' @param wl FFT window length (samples). Defaults to `2048`.
#' @param ovlp FFT window overlap in percent. Defaults to `75`.
#' @param dyn_range Dynamic range of the colour scale in dB. Defaults to `40`.
#' @param width,height Frame size in pixels. Both must be even (required by
#'   the `yuv420p` pixel format).
#' @param pal Colour palette (vector of 256 colours).
#' @param ffmpeg Name or full path of the ffmpeg executable.
#' @param keep_frames Logical. Keep the temporary PNG frames?
#' @param cores Number of cores used to render frames. Forced to `1` on
#'   Windows.
#' @return Invisibly, the path of the mp4 file.
#' @importFrom tuneR readWave mono
#' @importFrom seewave spectro
#' @importFrom graphics abline axis box image mtext par plot
#' @importFrom grDevices dev.off png colorRampPalette
#' @export
#'
#' @examples
#' \dontrun{
#' wav2video(system.file("extdata", "20211220_064253.wav", package = "MonitoR"))
#' }
wav2video <- function(
    wav,
    out        = sub("\\.wav$", ".mp4", wav, ignore.case = TRUE),
    start      = 0,
    dur        = NULL,
    fps        = 25,
    window_s   = 10,
    fmax       = 10,
    wl         = 2048,
    ovlp       = 75,
    dyn_range  = 40,
    width      = 1280,
    height     = 540,
    pal        = colorRampPalette(c("#000000", "#000123", "#000537",
                                               "#051586", "#0e9276", "#1dd752", "#1afe36"),
                                             bias = 1.6)(256),
    ffmpeg     = "ffmpeg",
    keep_frames = FALSE,
    cores = 1) {

  ## Checks --------------------------------------------------------------------
  stopifnot(file.exists(wav))
  if (!nzchar(Sys.which(ffmpeg)) && !file.exists(ffmpeg)) {
    stop("ffmpeg not found. Specify ffmpeg in function call or add to PATH")
  }

  ## Read Audio ----------------------------------------------------------------
  wav <- tools::file_path_as_absolute(wav)
  w <- tuneR::readWave(wav, from = start,
                       to = if (is.null(dur)) Inf else start + dur,
                       units = "seconds")
  if (w@stereo) w <- mono(w, "left")
  total <- length(w@left) / w@samp.rate

  ## Compute spektrogram -------------------------------------------------------
  sp   <- spectro(w, wl = wl, ovlp = ovlp, plot = FALSE, dB = "max0")
  keep <- sp$freq <= fmax
  fr   <- sp$freq[keep]
  tt   <- sp$time
  z    <- (pmax(sp$amp[keep, , drop = FALSE], -dyn_range) + dyn_range) / dyn_range
  rm(sp)

  ## rendre Frames -------------------------------------------------------------
  tmp <- tempfile("frames_"); dir.create(tmp)
  dev <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else png
  n_frames <- ceiling(total * fps)

  render <- function(i) {
    tp <- (i - 1) / fps
    t0 <- tp - window_s / 2
    t1 <- tp + window_s / 2
    cols <- which(tt >= t0 & tt <= t1)

    dev(file.path(tmp, sprintf("f%06d.png", i)), width, height)

    par(mar = c(3, 3.5, 1, 1), bg = "black", fg = "gray75",
        col.axis = "white", col.lab = "white")

    plot(NA, xlim = c(t0, t1) + start, ylim = c(0, fmax),
         xaxs = "i", yaxs = "i", axes = FALSE, xlab = "", ylab = "")

    if (length(cols) > 1) {
      image(tt[cols] + start, fr, t(z[, cols, drop = FALSE]),
            zlim = c(0, 1), col = pal, add = TRUE, useRaster = TRUE)
    }

    axis(1, col = "gray75", col.ticks = "gray75", col.axis = "white")
    axis(2, at = seq(0, fmax, 3), col = "gray75", col.ticks = "gray75",
         col.axis = "white", las = 1)
    mtext("kHz", side = 3, adj = 0, line = -0.5, col = "white", cex = 0.8)
    abline(v = tp + start, col = "white", lwd = 1.5)
    box(col = "white")
    dev.off()
    invisible(NULL)
  }

  message("Render ", n_frames, " Frames ...")
  invisible(parallel::mclapply(seq_len(n_frames), render, mc.cores = cores))

  ## Combine video + Audio with ffmpeg -----------------------------------------
  args <- c("-y",
            "-framerate", fps, "-i", shQuote(file.path(tmp, "f%06d.png")),
            "-ss", start, "-t", total, "-i", shQuote(wav),
            "-c:v", "libx264", "-pix_fmt", "yuv420p", "-crf", 20,
            "-c:a", "aac", "-strict", "-2", "-b:a", "192k", "-shortest",
            shQuote(out))
  status <- system2(ffmpeg, args)
  if (status != 0) stop("ffmpeg failed (Status ", status, ")")

  if (!keep_frames) unlink(tmp, recursive = TRUE) else message("Frames: ", tmp)
  message("done: ", out)
  invisible(out)
}
