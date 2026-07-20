# Paper-to-speech R pipeline: reads a published-paper PDF aloud in a smooth,
# human-sounding narration (single neural voice, natural pacing/pauses).
#
# What this does that a naive "extract text -> TTS" pipeline doesn't:
#   1. Reconstructs correct reading order for two-column academic layouts
#      (pdftools' raw text extraction reads left-to-right across both
#      columns, which scrambles two-column papers).
#   2. Detects and removes running headers/footers, journal names, DOIs,
#      and page numbers that repeat on every page, so they aren't read
#      out over and over.
#   3. Repairs words that were hyphenated across a line/page break.
#   4. Detects section headings (Abstract, Introduction, 2.1 Methods, ...)
#      and gives them a distinct, slightly slower/lower delivery plus a
#      longer pause, so the structure of the paper is audible.
#   5. Optionally strips inline citations ([12], (Smith et al., 2020)) that
#      read awkwardly aloud, and optionally stops before the References /
#      Bibliography section.
#   6. Reuses the sentence-aware chunking + punctuation-tiered pause timing
#      + per-line jitter from the podcast pipeline, which is what actually
#      keeps long-form TTS from sounding flat and metronomic.
#   7. Also produces a separate Markdown report (paper_media.md by default)
#      listing every detected table, figure, diagram, and map alongside its
#      caption. Tables and vector-graphic diagrams/charts can't be read
#      aloud meaningfully (see limitations below), so instead of narrating
#      garbled cell text, this script narrates the caption only and puts a
#      picture of the actual item in the markdown file for you to look at:
#        - Any embedded raster image (photo/scan) on that page is copied
#          out directly via pdftools::pdf_images() - sharp, exact crop.
#        - As a fallback (and for vector-drawn charts/diagrams, which are
#          NOT embedded raster images and pdf_images() can't see), the
#          whole page is rendered to PNG via pdftools::pdf_convert(), so
#          the table/figure is visible even if not tightly cropped.
#
# Requirements:
#   - Python package: edge-tts        (pip install edge-tts)
#   - ffmpeg on PATH (or in a common install location)
#   - R packages: tuneR, seewave, stringr, pdftools
#       install.packages(c("tuneR","seewave","stringr","pdftools"))
#     pdftools needs poppler installed at the OS level, e.g.:
#       Ubuntu/Debian: sudo apt-get install libpoppler-cpp-dev
#       macOS (Homebrew): brew install poppler
#       Windows: handled automatically by the pdftools binary package
#
# Usage:
#   1. Put the PDF in the same folder as this script (or set pdf_path below).
#   2. Rscript paper_to_speech.R
#   3. Output: paper_reading.mp3 (44.1 kHz, 192 kbps)
#
# Known limitations (heuristic, not a full PDF layout parser):
#   - Column detection is per-page and works well for standard single- or
#     two-column academic layouts. Complex multi-panel layouts, sidebars,
#     or heavily figure-interspersed pages may reorder imperfectly.
#   - Heading detection is pattern-based (numbered sections, ALL CAPS
#     lines, known section names). Unusual heading styles may be missed
#     (read as body text) or, rarely, a short ALL-CAPS sentence may be
#     mistaken for a heading.
#   - Citation stripping is a regex heuristic; unusual citation styles may
#     partially survive.
#   - Table bodies, figures/diagrams/maps, and complex multi-line equations
#     are NOT narrated as data - the audio speaks only the caption text
#     (e.g. "Table 3: ..."), not the table's cells or the figure's content,
#     since text-position heuristics can't reliably reconstruct a grid or a
#     rendered chart. See paper_media.md for the actual tables/figures.
#   - Caption detection looks for lines starting "Figure N" / "Fig. N" /
#     "Table N"; captions using other conventions ("Diagram 1", "Map A")
#     without that prefix won't be picked up automatically.

library(tuneR)
library(seewave)
library(stringr)

if (!requireNamespace("pdftools", quietly = TRUE)) {
  stop(
    "The 'pdftools' package is required.\n",
    "Install it with: install.packages('pdftools')\n",
    "(pdftools needs the 'poppler' library installed at the OS level; ",
    "see the comment header of this script for platform-specific install commands.)"
  )
}

# ---------- Configuration ----------
pdf_path <- "paper.pdf"
output_mp3 <- "paper_reading.mp3"
temp_dir <- "tmp_audio_paper"
dir.create(temp_dir, showWarnings = FALSE, recursive = TRUE)

# Single narrator voice for body text. Run `edge-tts --list-voices` for options.
reading_voice <- list(voice = "en-US-AriaNeural", rate = "+0%", pitch = "+0Hz")
# Headings get a touch slower and lower - a subtle cue that this is a
# structural marker, not a sentence, without resorting to a jingle/tone.
heading_voice <- list(voice = "en-US-AriaNeural", rate = "-10%", pitch = "-2Hz")

# ---- Content handling toggles ----
skip_references_section <- TRUE   # stop narrating once References/Bibliography is reached
strip_inline_citations <- TRUE    # drop "[12]" and "(Smith et al., 2020)" style citations
read_figure_table_captions <- TRUE # if TRUE, speak each caption in the audio too ("Figure 3: ..."); captions are always captured into the media report regardless of this setting
read_pdf_title_as_intro <- TRUE   # speak the PDF's metadata title first, if present
enable_column_detection <- TRUE   # reconstruct two-column reading order (recommended for papers)

# ---- Table/figure media report (separate deliverable from the audio) ----
media_report_md <- "paper_media.md"       # markdown file listing every table/figure with its caption
media_images_dir <- "paper_media_images"  # extracted/rendered images referenced by the markdown file
media_render_dpi <- 150                   # resolution for full-page renders (higher = sharper, bigger files)

# ---- Header/footer detection tuning ----
header_lines_to_check <- 3   # how many lines from the top of each page to consider "header zone"
footer_lines_to_check <- 3   # how many lines from the bottom of each page to consider "footer zone"
header_footer_freq_threshold <- 0.4  # a line repeating on >= this fraction of pages is boilerplate

sample_rate <- 44100
mp3_bitrate <- "192k"

# ---------- Locate edge-tts ----------
find_edge_tts_bin <- function() {
  on_path <- Sys.which("edge-tts")
  if (nzchar(on_path)) return(unname(on_path))

  candidates <- c(
    "C:/Python39/Scripts/edge-tts.exe",
    "C:/Python310/Scripts/edge-tts.exe",
    paste0(Sys.getenv("APPDATA"), "\\Python\\Python310\\Scripts\\edge-tts.exe"),
    "/usr/local/bin/edge-tts",
    "/home/linuxbrew/.linuxbrew/bin/edge-tts"
  )
  found <- candidates[file.exists(candidates)]
  if (length(found) > 0) return(found[1])

  stop(
    "edge-tts was not found on PATH.\n",
    "Please open a terminal and run: pip install edge-tts"
  )
}

edge_tts_bin <- find_edge_tts_bin()
cat("Using edge-tts at:", edge_tts_bin, "\n")

# ---------- Locate ffmpeg ----------
find_ffmpeg_bin <- function() {
  on_path <- Sys.which("ffmpeg")
  if (nzchar(on_path)) return(unname(on_path))

  candidates <- c(
    "C:/ffmpeg/bin/ffmpeg.exe",
    "C:/Program Files/ffmpeg/bin/ffmpeg.exe",
    "/opt/homebrew/bin/ffmpeg",
    "/usr/local/bin/ffmpeg",
    "/usr/bin/ffmpeg"
  )
  found <- candidates[file.exists(candidates)]
  if (length(found) > 0) return(found[1])

  stop(
    "ffmpeg was not found on PATH or in common install locations.\n",
    "Install it from https://ffmpeg.org/download.html and ensure it's on PATH."
  )
}

ffmpeg_bin <- find_ffmpeg_bin()
cat("Using ffmpeg at:", ffmpeg_bin, "\n")

# ---------- Natural delivery variation ----------
# Small randomized jitter per line avoids the flat, metronomic quality that
# gives long-form TTS away as synthetic. Kept subtle on purpose.
jitter_rate <- function(base_rate_pct, spread_pct = 4) {
  base_num <- as.numeric(gsub("[+%]", "", base_rate_pct))
  jittered <- base_num + stats::runif(1, -spread_pct, spread_pct)
  sprintf("%+.0f%%", jittered)
}

jitter_pitch <- function(base_pitch_hz, spread_hz = 3) {
  base_num <- as.numeric(gsub("[+Hz]", "", base_pitch_hz))
  jittered <- base_num + stats::runif(1, -spread_hz, spread_hz)
  sprintf("%+.0fHz", jittered)
}

# ---------- Academic-text cleanup ----------
# Common math/Greek symbols that survive PDF text extraction and would
# otherwise be silently dropped or read as garbage by TTS.
.symbol_map <- c(
  "\u00b1" = " plus or minus ", "\u00d7" = " times ", "\u00f7" = " divided by ",
  "\u2248" = " approximately ", "\u2260" = " not equal to ",
  "\u2264" = " less than or equal to ", "\u2265" = " greater than or equal to ",
  "\u2192" = " leads to ", "\u2190" = " from ", "\u221e" = " infinity ",
  "\u221a" = " square root of ", "\u2211" = " sum of ", "\u222b" = " integral of ",
  "\u00b0" = " degrees ", "%" = " percent ",
  "\u03b1" = " alpha ", "\u03b2" = " beta ", "\u03b3" = " gamma ",
  "\u03b4" = " delta ", "\u0394" = " delta ", "\u03b8" = " theta ",
  "\u03bb" = " lambda ", "\u03bc" = " mu ", "\u03c0" = " pi ",
  "\u03c3" = " sigma ", "\u03c6" = " phi ", "\u03c9" = " omega ", "\u03c7" = " chi "
)

# Removes citation clutter that reads awkwardly aloud: numeric bracket
# citations ("[12]", "[3, 4]", "[3-5]") and author-year parentheticals
# ("(Smith, 2020)", "(Smith et al., 2020)", "(Smith, 2020; Jones, 2021)").
# Heuristic regex, not a full citation parser - unusual styles may partly survive.
strip_citations <- function(s) {
  s <- gsub("\\[\\s*\\d+(\\s*[-,]\\s*\\d+)*\\s*\\]", " ", s)
  s <- gsub(
    "\\([A-Z][A-Za-z.'-]*(?:\\s+(?:et al\\.?|&|and)\\s+[A-Za-z.'-]*)?,?\\s*\\d{4}[a-z]?(?:\\s*;\\s*[A-Z][A-Za-z.'-]*(?:\\s+(?:et al\\.?|&|and)\\s+[A-Za-z.'-]*)?,?\\s*\\d{4}[a-z]?)*\\)",
    " ", s, perl = TRUE
  )
  gsub("\\s{2,}", " ", s)
}

clean_paper_text <- function(s, do_strip_citations = TRUE) {
  if (is.na(s) || !nzchar(s)) return("")

  s <- chartr("\u2018\u2019", "''", s)
  s <- chartr("\u201C\u201D", '""', s)
  s <- gsub("[\u2013\u2014]", "-", s)

  # Ligature glyphs that occasionally survive PDF extraction
  s <- gsub("\ufb00", "ff", s); s <- gsub("\ufb01", "fi", s)
  s <- gsub("\ufb02", "fl", s); s <- gsub("\ufb03", "ffi", s); s <- gsub("\ufb04", "ffl", s)

  for (sym in names(.symbol_map)) {
    s <- gsub(sym, .symbol_map[[sym]], s, fixed = TRUE)
  }

  # Readable expansions for common academic abbreviations
  s <- gsub("\\bFig\\.\\s*(\\d)", "Figure \\1", s)
  s <- gsub("\\bEq\\.\\s*(\\d)", "Equation \\1", s)
  s <- gsub("\\bSec\\.\\s*(\\d)", "Section \\1", s)
  s <- gsub("\\bTab\\.\\s*(\\d)", "Table \\1", s)

  if (do_strip_citations) s <- strip_citations(s)

  # Drop any stray LaTeX math delimiters
  s <- gsub("\\$\\$[^$]*\\$\\$", " ", s)
  s <- gsub("\\$[^$]*\\$", " ", s)

  # Strip control characters (not normal accented/Unicode letters, which
  # edge-tts handles fine and which we want to keep for author names etc.)
  s <- gsub("[\u0000-\u001F\u007F]", " ", s, perl = TRUE)

  s <- gsub("[ \t]+", " ", s)
  trimws(s)
}

is_speakable_text <- function(text) {
  if (is.null(text) || is.na(text) || !nzchar(trimws(text))) return(FALSE)
  if (!grepl("[A-Za-z0-9]", text)) return(FALSE)
  TRUE
}

# ---------- Section-heading detection ----------
.known_headings_re <- paste0(
  "^(abstract|introduction|background|related work|literature review|",
  "materials and methods|methods|methodology|experimental setup|",
  "results|results and discussion|discussion|conclusion|conclusions|",
  "acknowledge?ments?|references|bibliography|works cited|",
  "appendix( [a-z0-9]+)?|supplementary material|limitations|future work|",
  "data availability( statement)?|author contributions|",
  "conflicts? of interest|declaration of interests|funding)\\.?$"
)

is_heading_line <- function(ln) {
  t <- trimws(ln)
  if (!nzchar(t) || nchar(t) > 90) return(FALSE)

  if (grepl(.known_headings_re, tolower(t))) return(TRUE)

  # Numbered headings: "1. Introduction", "2.3 Data Collection", "IV. Results"
  if (grepl("^(\\d{1,2}(\\.\\d{1,2}){0,3}\\.?|[IVXLC]{1,6}\\.)\\s+[A-Z].{0,70}$", t) &&
      !grepl("[.!?]$", t)) {
    return(TRUE)
  }

  # Short ALL-CAPS line with no terminal sentence punctuation
  letters_only <- gsub("[^A-Za-z]", "", t)
  if (nchar(letters_only) >= 3 && letters_only == toupper(letters_only) &&
      nchar(t) <= 60 && !grepl("[.!?]$", t)) {
    return(TRUE)
  }

  FALSE
}

is_reference_heading <- function(ln) {
  grepl("^(references|bibliography|works cited)\\.?$", tolower(trimws(ln)))
}

# ---------- Table/figure caption detection ----------
# Matches the start of a caption line: "Figure 3: ...", "Fig. 4 - ...",
# "Table 2. ...". This is the standard captioning convention in academic
# papers; diagrams and maps are almost always captioned as "Figure N" too.
.caption_start_re <- "^(figure|fig\\.|table)\\s*[.:]?\\s*([0-9]+[a-z]?|[ivxlc]+)\\b[.:]?\\s*(.*)$"

match_caption_start <- function(ln) {
  m <- regmatches(ln, regexec(.caption_start_re, ln, ignore.case = TRUE, perl = TRUE))[[1]]
  if (length(m) < 4) return(NULL)
  kind <- if (grepl("^table", m[2], ignore.case = TRUE)) "table" else "figure"
  list(kind = kind, number = m[3], rest = trimws(m[4]))
}

# ---------- Sentence-aware chunking (as in the podcast pipeline) ----------
split_into_sentences <- function(text) {
  pieces <- strsplit(text, "(?<=[.!?])\\s+(?=[A-Z0-9\"'])", perl = TRUE)[[1]]
  pieces <- pieces[nzchar(trimws(pieces))]
  if (length(pieces) == 0) pieces <- text
  pieces
}

split_long_sentence_into_clauses <- function(sentence, soft_limit = 180) {
  if (nchar(sentence) <= soft_limit) return(sentence)
  parts <- strsplit(
    sentence,
    "(?<=[,;])\\s+(?=(?:and|but|so|because|which|while|however|though)\\b)|(?<=[,;])\\s+",
    perl = TRUE
  )[[1]]
  parts <- parts[nzchar(trimws(parts))]
  if (length(parts) <= 1) return(sentence)
  parts
}

pack_sentences <- function(text, max_chars = 380, clause_soft_limit = 180) {
  sentences <- split_into_sentences(text)
  expanded <- unlist(lapply(sentences, split_long_sentence_into_clauses, soft_limit = clause_soft_limit))

  chunks <- c()
  current <- ""
  for (piece in expanded) {
    candidate <- if (nzchar(current)) paste(current, piece) else piece
    if (nchar(candidate) > max_chars && nzchar(current)) {
      chunks <- c(chunks, current)
      current <- piece
    } else {
      current <- candidate
    }
  }
  if (nzchar(current)) chunks <- c(chunks, current)
  chunks
}

# ---------- Audio helpers ----------
ffmpeg_convert_wav <- function(in_wav, out_wav, sr = sample_rate, trim_silence = FALSE) {
  if (trim_silence) {
    filter <- paste0(
      "silenceremove=start_periods=1:start_duration=0.05:start_threshold=-50dB:",
      "detection=peak,",
      "areverse,",
      "silenceremove=start_periods=1:start_duration=0.05:start_threshold=-50dB:",
      "detection=peak,",
      "areverse"
    )
    cmd <- sprintf(
      "%s -y -i %s -af %s -ar %d -ac 1 -c:a pcm_s16le %s",
      shQuote(ffmpeg_bin), shQuote(in_wav), shQuote(filter), sr, shQuote(out_wav)
    )
  } else {
    cmd <- sprintf(
      "%s -y -i %s -ar %d -ac 1 -c:a pcm_s16le %s",
      shQuote(ffmpeg_bin), shQuote(in_wav), sr, shQuote(out_wav)
    )
  }
  res <- system(cmd, ignore.stdout = TRUE, ignore.stderr = TRUE)
  if (res != 0 || !file.exists(out_wav)) {
    if (trim_silence) {
      cat("  Silence trim failed for ", in_wav, ", falling back to untrimmed conversion.\n", sep = "")
      return(ffmpeg_convert_wav(in_wav, out_wav, sr = sr, trim_silence = FALSE))
    }
    stop("ffmpeg conversion failed for: ", in_wav)
  }
  w <- tryCatch(readWave(out_wav), error = function(e) NULL)
  if (is.null(w) || length(w@left) == 0 || all(w@left == 0)) {
    if (trim_silence) {
      cat("  Silence trim left an empty/silent clip for ", in_wav, ", falling back to untrimmed conversion.\n", sep = "")
      return(ffmpeg_convert_wav(in_wav, out_wav, sr = sr, trim_silence = FALSE))
    }
    warning("ffmpeg_convert_wav produced a suspiciously silent file: ", out_wav)
  } else if (trim_silence) {
    orig <- tryCatch(readWave(in_wav), error = function(e) NULL)
    if (!is.null(orig) && length(orig@left) > 0) {
      orig_dur <- length(orig@left) / orig@samp.rate
      trimmed_dur <- length(w@left) / w@samp.rate
      if (orig_dur > 0.15 && trimmed_dur < orig_dur * 0.15) {
        cat("  Silence trim removed ", round(100 * (1 - trimmed_dur / orig_dur)),
            "% of '", in_wav, "', looks like over-trimming; using untrimmed conversion instead.\n", sep = "")
        return(ffmpeg_convert_wav(in_wav, out_wav, sr = sr, trim_silence = FALSE))
      }
    }
  }
  out_wav
}

synthesize_chunk <- function(text, out_wav, voice, rate, pitch, sr = sample_rate, max_attempts = 2) {
  if (!is_speakable_text(text)) {
    stop("synthesize_chunk called with non-speakable text: '", text, "'")
  }

  attempt <- 1
  last_err <- NULL
  while (attempt <= max_attempts) {
    tmp_txt <- tempfile(fileext = ".txt")
    writeLines(text, tmp_txt, useBytes = TRUE)
    tmp_media <- tempfile(fileext = ".mp3")

    cmd <- sprintf(
      "%s --voice %s --rate=%s --pitch=%s -f %s --write-media %s",
      shQuote(edge_tts_bin), voice, rate, pitch, shQuote(tmp_txt), shQuote(tmp_media)
    )
    cat(sprintf("Neural TTS (attempt %d/%d): %s\n", attempt, max_attempts, cmd))
    res <- system(cmd, ignore.stdout = TRUE, ignore.stderr = FALSE)
    unlink(tmp_txt)

    if (res == 0 && file.exists(tmp_media) && file.info(tmp_media)$size > 0) {
      ffmpeg_convert_wav(tmp_media, out_wav, sr = sr, trim_silence = TRUE)
      unlink(tmp_media)
      return(out_wav)
    }

    last_err <- sprintf("exit code %s, media exists: %s", res, file.exists(tmp_media))
    if (file.exists(tmp_media)) unlink(tmp_media)
    attempt <- attempt + 1
    if (attempt <= max_attempts) {
      cat("  TTS attempt failed (", last_err, "), retrying...\n")
      Sys.sleep(1)
    }
  }

  stop(
    "Neural TTS failed after ", max_attempts, " attempt(s).\n",
    "  Voice: ", voice, "  Rate: ", rate, "  Pitch: ", pitch, "\n",
    "  Text (first 200 chars): '", substr(text, 1, 200), "'\n",
    "  Last error: ", last_err
  )
}

generate_silence <- function(out_wav, duration = 1, sr = sample_rate) {
  n <- max(1, round(duration * sr))
  w <- Wave(left = as.integer(rep(0, n)), samp.rate = sr, bit = 16)
  writeWave(w, filename = out_wav)
  out_wav
}

concat_wavs <- function(wav_list, out_wav) {
  if (length(wav_list) == 0) stop("No WAV files to concatenate.")
  waves <- list()
  for (f in wav_list) {
    if (!file.exists(f)) stop("File not found: ", f)
    w <- tryCatch(readWave(f), error = function(e) NULL)
    if (is.null(w) || length(w@left) == 0 || any(is.na(w@left))) {
      stop("Corrupt or invalid audio file detected: ", f,
           ". Delete the '", temp_dir, "' folder and run the script again.")
    }
    waves[[f]] <- w
  }
  to_mono_int <- function(w) {
    if (w@stereo) as.integer(round((as.numeric(w@left) + as.numeric(w@right)) / 2)) else as.integer(w@left)
  }
  ref_sr <- waves[[1]]@samp.rate
  ref_bit <- waves[[1]]@bit
  all_samples <- unlist(lapply(waves, to_mono_int))
  combined <- Wave(left = all_samples, samp.rate = ref_sr, bit = ref_bit)
  writeWave(combined, filename = out_wav)
  if (!file.exists(out_wav)) stop("Concatenation failed writing: ", out_wav)
  out_wav
}

normalize_audio <- function(in_wav, out_wav) {
  sox_path <- Sys.which("sox")
  if (nzchar(sox_path)) {
    cmd <- sprintf('sox "%s" "%s" gain -n -3', in_wav, out_wav)
    system(cmd, ignore.stdout = TRUE, ignore.stderr = TRUE)
  } else {
    wave_obj <- readWave(in_wav)
    peak <- max(abs(wave_obj@left))
    if (peak == 0) {
      file.copy(in_wav, out_wav, overwrite = TRUE)
    } else {
      target_peak <- 0.7079 * 32767
      gain_factor <- target_peak / peak
      wave_obj@left <- as.integer(wave_obj@left * gain_factor)
      writeWave(wave_obj, filename = out_wav)
    }
  }
  if (!file.exists(out_wav)) stop("Normalization failed.")
  out_wav
}

# ---------- Pause design ----------
# A punctuation-tiered pause hierarchy plus jitter, matching what real
# speech rhythm sounds like (no two pauses of the "same kind" are equal).
pause_for_chunk_end <- function(chunk_text) {
  t <- trimws(chunk_text)
  if (grepl("[?]\"?$", t)) return(stats::runif(1, 0.30, 0.42))
  if (grepl("[!]\"?$", t)) return(stats::runif(1, 0.22, 0.32))
  if (grepl("[.]\"?$", t)) return(stats::runif(1, 0.24, 0.36))
  if (grepl("[,;:]$", t)) return(stats::runif(1, 0.08, 0.14))
  stats::runif(1, 0.06, 0.10)
}
pause_before_heading <- function() stats::runif(1, 0.50, 0.75)
pause_after_heading <- function() stats::runif(1, 0.35, 0.55)
pause_for_paragraph_break <- function() stats::runif(1, 0.45, 0.65)

# ---------- PDF extraction with column-aware reading order ----------
# Reconstructs each page's lines in correct reading order. For two-column
# layouts (the academic-paper norm) this reads the full left column top to
# bottom, then the full right column - not left-to-right across both,
# which is what naive pdf_text() extraction does.
assemble_column_text <- function(texts, ys) {
  if (length(texts) == 0) return(character(0))
  ord <- order(ys)
  texts <- texts[ord]; ys <- ys[ord]
  deltas <- diff(ys)
  typical <- if (length(deltas) > 0) stats::median(deltas) else 0
  out <- texts[1]
  if (length(texts) > 1) {
    for (k in 2:length(texts)) {
      gap <- ys[k] - ys[k - 1]
      if (typical > 0 && gap > typical * 1.6) out <- c(out, "")  # paragraph-break marker
      out <- c(out, texts[k])
    }
  }
  out
}

reorder_page_columns <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(character(0))

  # Group words into visual lines by y-position (tolerant of small jitter)
  df <- df[order(df$y, df$x), ]
  tol <- max(1, stats::median(df$height) * 0.6)
  group <- integer(nrow(df))
  group[1] <- 1
  cur_group <- 1
  last_y <- df$y[1]
  if (nrow(df) > 1) {
    for (i in 2:nrow(df)) {
      if (abs(df$y[i] - last_y) > tol) {
        cur_group <- cur_group + 1
        last_y <- df$y[i]
      }
      group[i] <- cur_group
    }
  }
  df$line_group <- group

  line_ids <- unique(df$line_group)
  lines_info <- lapply(line_ids, function(gid) {
    sub <- df[df$line_group == gid, , drop = FALSE]
    sub <- sub[order(sub$x), ]
    list(
      text = paste(sub$text, collapse = " "),
      min_x = min(sub$x),
      max_x = max(sub$x + sub$width),
      y = mean(sub$y)
    )
  })

  page_width <- max(df$x + df$width)
  mid <- page_width / 2
  widths <- vapply(lines_info, function(l) l$max_x - l$min_x, numeric(1))
  full_width_frac <- mean(widths > 0.55 * page_width)

  texts <- vapply(lines_info, function(l) l$text, character(1))
  ys <- vapply(lines_info, function(l) l$y, numeric(1))

  if (full_width_frac > 0.5) {
    # Single-column-looking page (title page, single-column body, etc.)
    return(assemble_column_text(texts, ys))
  }

  centers <- vapply(lines_info, function(l) (l$min_x + l$max_x) / 2, numeric(1))
  is_left <- centers < mid
  c(
    assemble_column_text(texts[is_left], ys[is_left]),
    assemble_column_text(texts[!is_left], ys[!is_left])
  )
}

extract_pages_ordered <- function(pdf_path, use_column_detection = TRUE) {
  if (use_column_detection) {
    pd <- tryCatch(pdftools::pdf_data(pdf_path), error = function(e) NULL)
    if (!is.null(pd)) return(lapply(pd, reorder_page_columns))
    cat("  Column-aware extraction unavailable, falling back to plain text order.\n")
  }
  pages <- pdftools::pdf_text(pdf_path)
  lapply(pages, function(p) strsplit(p, "\n")[[1]])
}

# ---------- Header/footer (boilerplate) detection ----------
normalize_for_compare <- function(line) {
  t <- tolower(trimws(line))
  t <- gsub("[0-9]+", "#", t)   # collapse digits so page numbers/years don't block a match
  gsub("\\s+", " ", t)
}

detect_boilerplate <- function(page_lines_list, top_n, bottom_n, freq_threshold) {
  n_pages <- length(page_lines_list)
  if (n_pages < 3) return(character(0))  # too few pages to trust a repetition pattern

  counts <- new.env()
  for (lines in page_lines_list) {
    nz <- lines[nzchar(trimws(lines))]
    if (length(nz) == 0) next
    candidates <- unique(c(utils::head(nz, top_n), utils::tail(nz, bottom_n)))
    for (ln in candidates) {
      key <- normalize_for_compare(ln)
      if (!nzchar(key) || nchar(key) > 90) next  # boilerplate is short; long lines are body text
      cur <- if (exists(key, envir = counts, inherits = FALSE)) get(key, envir = counts, inherits = FALSE) else 0
      assign(key, cur + 1, envir = counts)
    }
  }

  keys <- ls(counts)
  if (length(keys) == 0) return(character(0))
  freqs <- vapply(keys, function(k) get(k, envir = counts, inherits = FALSE), numeric(1))
  keys[freqs >= max(2, ceiling(freq_threshold * n_pages))]
}

strip_boilerplate_and_page_numbers <- function(page_lines_list, boiler_keys) {
  lapply(page_lines_list, function(lines) {
    keep <- vapply(lines, function(ln) {
      t <- trimws(ln)
      if (!nzchar(t)) return(TRUE)                              # keep paragraph-break markers
      if (grepl("^[0-9]{1,4}$", t)) return(FALSE)                # bare page number
      if (grepl("^[ivxlcdm]{1,6}$", tolower(t))) return(FALSE)   # roman-numeral folio
      !(normalize_for_compare(t) %in% boiler_keys)
    }, logical(1))
    lines[keep]
  })
}

# ---------- Build narration tokens + media list from cleaned page lines ----------
# Walks the document page by page (so each table/figure caption can be
# tagged with the page it came from, for the media report) while still
# carrying the paragraph buffer across page boundaries for hyphenation and
# sentence continuity. Returns list(tokens = ..., media = ...):
#   tokens - narration stream (headings + paragraphs) fed to the TTS engine
#   media  - every detected table/figure caption, kept separate from the
#            narration since the table/figure content itself isn't spoken
build_tokens_from_pages <- function(page_lines_list, do_skip_references, do_strip_citations, do_read_captions) {
  tokens <- list()
  media <- list()
  buffer <- ""
  stop_all <- FALSE

  flush_buffer <- function() {
    if (nzchar(trimws(buffer))) {
      txt <- clean_paper_text(buffer, do_strip_citations)
      if (nzchar(txt)) tokens[[length(tokens) + 1]] <<- list(type = "para", text = txt)
    }
    buffer <<- ""
  }

  for (page_idx in seq_along(page_lines_list)) {
    if (stop_all) break
    lines <- page_lines_list[[page_idx]]
    i <- 1
    n <- length(lines)

    while (i <= n) {
      ln <- trimws(lines[i])
      i <- i + 1

      if (!nzchar(ln)) { flush_buffer(); next }  # blank line = paragraph break

      cap <- match_caption_start(ln)
      if (!is.null(cap)) {
        flush_buffer()
        # Pull in any continuation lines of the caption (up to a small cap,
        # so a caption never accidentally swallows the whole next paragraph)
        cap_lines <- if (nzchar(cap$rest)) cap$rest else character(0)
        extra <- 0
        while (i <= n && extra < 6) {
          nxt <- trimws(lines[i])
          if (!nzchar(nxt) || !is.null(match_caption_start(nxt)) || is_heading_line(nxt)) break
          cap_lines <- c(cap_lines, nxt)
          i <- i + 1
          extra <- extra + 1
        }
        label <- paste0(toupper(substr(cap$kind, 1, 1)), substr(cap$kind, 2, nchar(cap$kind)), " ", cap$number)
        caption_text <- clean_paper_text(paste(cap_lines, collapse = " "), do_strip_citations = FALSE)
        media[[length(media) + 1]] <- list(kind = cap$kind, label = label, caption = caption_text, page = page_idx)

        if (do_read_captions) {
          spoken <- clean_paper_text(paste(label, caption_text), do_strip_citations = FALSE)
          if (nzchar(spoken)) tokens[[length(tokens) + 1]] <- list(type = "para", text = spoken)
        }
        next
      }

      if (is_heading_line(ln)) {
        flush_buffer()
        if (do_skip_references && is_reference_heading(ln)) { stop_all <- TRUE; break }
        heading_clean <- clean_paper_text(ln, do_strip_citations = FALSE)
        if (nzchar(heading_clean)) tokens[[length(tokens) + 1]] <- list(type = "heading", text = heading_clean)
        next
      }

      # Repair hyphenation across a line/page break: "informa-" + "tion" -> "information"
      if (grepl("[A-Za-z]-$", buffer) && grepl("^[a-z]", ln)) {
        buffer <- paste0(sub("-$", "", buffer), ln)
      } else if (nzchar(buffer)) {
        buffer <- paste(buffer, ln)
      } else {
        buffer <- ln
      }
    }
  }
  flush_buffer()
  list(tokens = tokens, media = media)
}

# ---------- Media report: extract/render images and write the markdown ----------
# For each page that contains at least one table/figure caption: (a) copy
# out any embedded raster images via pdf_images() - exact, sharp crops,
# available for photos/scans; (b) render the whole page to PNG via
# pdf_convert() as a fallback, since vector-drawn charts/diagrams aren't
# embedded raster images and pdf_images() can't extract them.
extract_and_render_media <- function(pdf_path, media_entries, images_dir, dpi = 150) {
  if (length(media_entries) == 0) return(media_entries)
  dir.create(images_dir, showWarnings = FALSE, recursive = TRUE)

  pages_needed <- sort(unique(vapply(media_entries, function(m) m$page, numeric(1))))
  cat("Rendering", length(pages_needed), "page(s) containing tables/figures to PNG...\n")

  page_png_map <- new.env()
  for (p in pages_needed) {
    out_png <- file.path(images_dir, sprintf("page_%03d.png", p))
    ok <- tryCatch({
      pdftools::pdf_convert(pdf_path, format = "png", pages = p, filenames = out_png, dpi = dpi, verbose = FALSE)
      TRUE
    }, error = function(e) {
      cat("  WARNING: could not render page", p, ":", conditionMessage(e), "\n")
      FALSE
    })
    if (ok) assign(as.character(p), out_png, envir = page_png_map)
  }

  raster_map <- new.env()
  for (p in pages_needed) {
    imgs <- tryCatch(pdftools::pdf_images(pdf_path, pages = p), error = function(e) character(0))
    if (length(imgs) > 0) {
      dest_paths <- character(length(imgs))
      for (k in seq_along(imgs)) {
        ext <- tools::file_ext(imgs[k])
        if (!nzchar(ext)) ext <- "png"
        dest <- file.path(images_dir, sprintf("page_%03d_raster_%02d.%s", p, k, ext))
        file.copy(imgs[k], dest, overwrite = TRUE)
        dest_paths[k] <- dest
      }
      assign(as.character(p), dest_paths, envir = raster_map)
    }
  }

  for (idx in seq_along(media_entries)) {
    key <- as.character(media_entries[[idx]]$page)
    media_entries[[idx]]$page_image <- if (exists(key, envir = page_png_map, inherits = FALSE)) get(key, envir = page_png_map, inherits = FALSE) else NA
    media_entries[[idx]]$raster_images <- if (exists(key, envir = raster_map, inherits = FALSE)) get(key, envir = raster_map, inherits = FALSE) else character(0)
  }
  media_entries
}

write_media_report <- function(media_entries, pdf_path, out_md) {
  lines <- c(paste0("# Tables & Illustrations \u2014 ", basename(pdf_path)), "")

  if (length(media_entries) == 0) {
    lines <- c(lines, "_No captioned tables, figures, diagrams, or maps were detected in this PDF._")
  } else {
    append_section <- function(lines, title, entries) {
      if (length(entries) == 0) return(lines)
      lines <- c(lines, paste0("## ", title), "")
      for (m in entries) {
        lines <- c(lines, paste0("### ", m$label, " (page ", m$page, ")"), "")
        if (nzchar(m$caption)) lines <- c(lines, paste0("*", m$caption, "*"), "")
        if (length(m$raster_images) > 0) {
          for (img in m$raster_images) lines <- c(lines, sprintf("![%s](%s)", m$label, img), "")
        } else if (!is.na(m$page_image)) {
          lines <- c(
            lines,
            sprintf("![%s - full page render](%s)", m$label, m$page_image), "",
            "_(Rendered from the full page; not cropped to just this item.)_", ""
          )
        } else {
          lines <- c(lines, "_(No image could be extracted for this item.)_", "")
        }
        lines <- c(lines, "---", "")
      }
      lines
    }

    figs <- Filter(function(m) m$kind == "figure", media_entries)
    tabs <- Filter(function(m) m$kind == "table", media_entries)
    lines <- append_section(lines, "Figures, Diagrams & Maps", figs)
    lines <- append_section(lines, "Tables", tabs)
  }

  writeLines(lines, out_md, useBytes = TRUE)
  out_md
}

# ---------- Main pipeline ----------
if (!file.exists(pdf_path)) stop("PDF not found: ", pdf_path)

cat("Extracting text from PDF (column-aware:", enable_column_detection, ")...\n")
page_lines_list <- extract_pages_ordered(pdf_path, enable_column_detection)

cat("Detecting repeated headers/footers across", length(page_lines_list), "pages...\n")
boiler_keys <- detect_boilerplate(page_lines_list, header_lines_to_check, footer_lines_to_check, header_footer_freq_threshold)
if (length(boiler_keys) > 0) {
  cat("  Removing", length(boiler_keys), "repeated header/footer line(s).\n")
}
page_lines_list <- strip_boilerplate_and_page_numbers(page_lines_list, boiler_keys)

build_result <- build_tokens_from_pages(page_lines_list, skip_references_section, strip_inline_citations, read_figure_table_captions)
tokens <- build_result$tokens
media_entries <- build_result$media

if (read_pdf_title_as_intro) {
  info <- tryCatch(pdftools::pdf_info(pdf_path), error = function(e) NULL)
  title <- info$keys$Title
  if (!is.null(title) && nzchar(trimws(title)) && !grepl("^(untitled|microsoft word)", tolower(title))) {
    tokens <- c(list(list(type = "heading", text = clean_paper_text(title, do_strip_citations = FALSE))), tokens)
  }
}

if (length(tokens) == 0) stop("No narratable text was extracted from the PDF. Check the file and enable_column_detection setting.")

cat("Found", length(media_entries), "table/figure caption(s). Building media report...\n")
media_entries <- extract_and_render_media(pdf_path, media_entries, media_images_dir, dpi = media_render_dpi)
write_media_report(media_entries, pdf_path, media_report_md)
cat("  Wrote", media_report_md, "\n")

cat("Built", length(tokens), "narration segments. Synthesizing audio...\n")

wav_sequence <- c()
seg_index <- 0

for (tk in tokens) {
  seg_index <- seg_index + 1

  if (tk$type == "heading") {
    sil_pre <- file.path(temp_dir, sprintf("sil_pre_head_%03d.wav", seg_index))
    generate_silence(sil_pre, duration = pause_before_heading(), sr = sample_rate)
    wav_sequence <- c(wav_sequence, sil_pre)

    for (ci in seq_along(chunks <- pack_sentences(tk$text, max_chars = 200))) {
      chunk_text <- chunks[ci]
      if (!is_speakable_text(chunk_text)) next
      out_wav <- file.path(temp_dir, sprintf("head_%03d_%02d.wav", seg_index, ci))
      ok <- tryCatch({
        synthesize_chunk(
          chunk_text, out_wav,
          voice = heading_voice$voice,
          rate = jitter_rate(heading_voice$rate, spread_pct = 2),
          pitch = jitter_pitch(heading_voice$pitch, spread_hz = 1),
          sr = sample_rate
        )
        TRUE
      }, error = function(e) { cat("  WARNING: heading synth failed: ", conditionMessage(e), "\n"); FALSE })
      if (ok) wav_sequence <- c(wav_sequence, out_wav)
    }

    sil_post <- file.path(temp_dir, sprintf("sil_post_head_%03d.wav", seg_index))
    generate_silence(sil_post, duration = pause_after_heading(), sr = sample_rate)
    wav_sequence <- c(wav_sequence, sil_post)
    next
  }

  if (tk$type == "para") {
    chunks <- pack_sentences(tk$text, max_chars = 380)
    for (ci in seq_along(chunks)) {
      chunk_text <- chunks[ci]
      if (!is_speakable_text(chunk_text)) {
        cat("  Skipping non-speakable chunk (seg ", seg_index, ", chunk ", ci, ")\n", sep = "")
        next
      }
      rate_j <- jitter_rate(reading_voice$rate)
      pitch_j <- jitter_pitch(reading_voice$pitch)
      out_wav <- file.path(temp_dir, sprintf("para_%03d_%02d.wav", seg_index, ci))
      ok <- tryCatch({
        synthesize_chunk(chunk_text, out_wav, voice = reading_voice$voice, rate = rate_j, pitch = pitch_j, sr = sample_rate)
        TRUE
      }, error = function(e) { cat("  WARNING: paragraph synth failed: ", conditionMessage(e), "\n"); FALSE })
      if (!ok) next
      wav_sequence <- c(wav_sequence, out_wav)

      pause_dur <- pause_for_chunk_end(chunk_text)
      silc <- file.path(temp_dir, sprintf("sil_para_%03d_%02d.wav", seg_index, ci))
      generate_silence(silc, duration = pause_dur, sr = sample_rate)
      wav_sequence <- c(wav_sequence, silc)
    }
    sil_break <- file.path(temp_dir, sprintf("sil_break_%03d.wav", seg_index))
    generate_silence(sil_break, duration = pause_for_paragraph_break(), sr = sample_rate)
    wav_sequence <- c(wav_sequence, sil_break)
  }
}

# ---------- Concatenate and finalize ----------
if (length(wav_sequence) == 0) stop("No audio segments were generated.")
final_wav <- file.path(temp_dir, "final_full.wav")
concat_wavs(wav_sequence, final_wav)

normalized_wav <- file.path(temp_dir, "final_normalized.wav")
normalize_audio(final_wav, normalized_wav)

mp3_cmd <- sprintf(
  "%s -y -i %s -ar %d -c:a libmp3lame -b:a %s %s",
  shQuote(ffmpeg_bin), shQuote(normalizePath(normalized_wav)), sample_rate, mp3_bitrate, shQuote(output_mp3)
)
cat("Export:", mp3_cmd, "\n")
system(mp3_cmd, ignore.stdout = TRUE, ignore.stderr = TRUE)
if (!file.exists(output_mp3)) stop("MP3 export failed. Check ffmpeg installation.")

cat("Done.\n  Audio:        ", output_mp3, "\n")
cat("  Media report: ", media_report_md, " (", length(media_entries), " table/figure entries)\n", sep = "")
