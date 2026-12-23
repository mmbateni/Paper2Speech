#!/usr/bin/env Rscript
# Paper2Speech, revised from mmbateni/Paper2Speech at aa9bdcf (MIT).
# Save as UTF-8. R >= 4.1. Run in RStudio with source("paper_to_speech.R").
# install.packages("pdftools")
# paper_to_speech("paper.pdf", dry_run = TRUE)
# paper_to_speech("paper.pdf", model = "en_US-lessac-medium.onnx", resume = TRUE)
#
# CLI examples
# Rscript paper_to_speech.R --self-test
# Rscript paper_to_speech.R paper.pdf --dry-run
# Rscript paper_to_speech.R paper.pdf --model=en_US-lessac-medium.onnx --resume
# Rscript paper_to_speech.R paper.pdf --engine=flite
# Rscript paper_to_speech.R paper.pdf --engine=edge --allow-online
#
# Offline synthesis requires a local Piper executable, a local English ONNX model
# and its adjacent .onnx.json file. Set PIPER_MODEL or use --model. No downloads.
# Flite is another offline option in FFmpeg builds with the flite filter.
# Audio needs FFmpeg with libmp3lame and loudnorm. Only Edge sends text
# to Microsoft. Its use requires explicit consent for each invocation.
# A dry run requires pdftools or Poppler's pdftotext (and pdftocairo for PNGs).
# Poppler's pdfimages is optional. Use --help for the full list of options.
#
# Outputs in out_dir: narration.txt, paper_media.md, paper_media_images/,
# paper_reading.mp3 (audio runs only). A dry run never replaces an existing MP3.
# The transcript, images, report and optional .paper_audio_cache contain local
# copies of manuscript material. Choose a private directory per paper.
# Text-based English PDFs only. Check the transcript for ambiguous layouts,
# equations, dates and citations. No OCR, remote parser or model downloads.

.require_pkg <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE))
    stop("Install the R package '", pkg, "' to use this feature.", call. = FALSE)
}

.find_bin <- function(name, optional = FALSE) {
  override <- Sys.getenv(paste0(toupper(gsub("-", "_", name, fixed = TRUE)), "_BIN"))
  candidates <- if (nzchar(override)) override else
    c(unname(Sys.which(name)), file.path(c("/opt/homebrew/bin", "/usr/local/bin",
                                           "/usr/bin"), name),
      file.path("C:/ffmpeg/bin", paste0(name, ".exe")))
  ok <- nzchar(candidates) & file.exists(candidates) & !dir.exists(candidates)
  if (any(ok)) return(normalizePath(candidates[which(ok)[1L]], winslash = "/"))
  if (optional) return(NULL)
  stop("Executable unavailable: ", name, ". Check PATH or the corresponding *_BIN setting.",
       call. = FALSE)
}

.write_utf8 <- function(x, path) {
  con <- file(path, "wb")
  on.exit(close(con))
  writeLines(enc2utf8(x), con, useBytes = TRUE)
  invisible(path)
}

.nonempty <- function(path) isTRUE(file.size(path) > 0) && !dir.exists(path)

# Replace the previous file only after the new file has passed all checks.
.publish <- function(from, to) {
  if (!.nonempty(from) || dir.exists(to)) stop("Invalid output: ", basename(to))
  if (suppressWarnings(file.rename(from, to))) return(invisible(to))
  if (!file.exists(to)) stop("Cannot publish ", basename(to))
  backup <- tempfile("old-", tmpdir = dirname(to))
  if (!file.rename(to, backup)) stop("Cannot replace ", basename(to))
  if (!file.rename(from, to)) {
    if (!file.rename(backup, to)) stop("Previous output retained at ", backup)
    stop("Could not replace ", basename(to), ". Previous output restored.")
  }
  unlink(backup)
  invisible(to)
}

# Never pass manuscript text on the command line. All arguments are quoted.
.run <- function(bin, args, label, stdout = FALSE, stderr = FALSE, timeout = 300L,
                 stdin = "") {
  status <- suppressWarnings(system2(bin, args = shQuote(as.character(args)),
                                     stdout = stdout, stderr = stderr, timeout = timeout,
                                     stdin = stdin))
  if (!isTRUE(status == 0L)) stop(label, " failed (exit ", status, ").", call. = FALSE)
  invisible(TRUE)
}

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

.symbol_map <- c(.symbol_map, "\u2212" = " minus ", "\u00b5" = " micro ",
                 "<" = " less than ", ">" = " greater than ", "=" = " equals ",
                 "\u00b2" = " squared ", "\u00b3" = " cubed ")

# Require a recognizable author and year. Preserve calendar dates and numbers
# in contexts such as a concentration interval. Ambiguous bare brackets are optional.
.author <- r"((?:(?:van|von|de|del|den|der|da|di|la|le|du)\s+)*\p{Lu}[\p{L}\p{M}'’.-]*)"
.month <- paste(c(month.name, month.abb, "Sept"), collapse = "|")
.cite_one <- paste0(
  "(?!(?i:", .month, ")\\.?\\s*,?\\s+\\d{4}\\b)", .author,
  "(?:\\s+(?:et\\s+al\\.?|(?:&|and)\\s+", .author, "))?",
  "(?:,\\s*|\\s+)[12]\\d{3}[a-z]?",
  "(?:,\\s*pp?\\.\\s*\\d+(?:[-–]\\d+)?)?"
)
.cite_re <- paste0("\\(\\s*", .cite_one, "(?:\\s*;\\s*", .cite_one, ")*\\s*\\)")

strip_citations <- function(s, numeric_citations = TRUE) {
  s <- gsub(.cite_re, " ", s, perl = TRUE)
  if (numeric_citations) {
    # Avoid two-value intervals immediately after CI and a few common qualifiers.
    rx <- paste0(r"((?i:\b(?:CI|IQR|range|interval))\s*\[[^][]*\](*SKIP)(*F)|)",
                 r"((?<![\p{L}\d])\[\s*\d{1,3}(?:\s*[-–,]\s*\d{1,3})*\s*\])")
    s <- gsub(rx, " ", s, perl = TRUE)
  }
  s <- gsub("\\s+([,.;:!?])", "\\1", s, perl = TRUE)
  trimws(gsub("\\s+", " ", s, perl = TRUE))
}

.science <- function(s) {
  # Resolve compound units before expanding individual symbols, especially mu.
  s <- gsub("(?<=\\d)\\s*°\\s*C\\b", " degrees Celsius ", s, perl = TRUE)
  s <- gsub("(?<=\\d)\\s*°\\s*F\\b", " degrees Fahrenheit ", s, perl = TRUE)
  compounds <- c("NO₃⁻" = "nitrate", "NO₂⁻" = "nitrite", "NH₄⁺" = "ammonium",
                 "CO₂" = "carbon dioxide", "CH₄" = "methane",
                 "N₂O" = "nitrous oxide", "NO₂" = "nitrogen dioxide",
                 "SO₂" = "sulfur dioxide", "O₂" = "oxygen", "H₂O" = "water",
                 "R²" = "R squared", "r²" = "r squared",
                 "<=" = "less than or equal to", ">=" = "greater than or equal to",
                 "!=" = "not equal to")
  for (sym in names(compounds))
    s <- gsub(sym, paste0(" ", compounds[[sym]], " "), s, fixed = TRUE)
  s <- gsub(r"((?<!\p{L})[µμ](?=mol|g|m|L|l))", "µ", s, perl = TRUE)
  units <- c("µmol" = "micromoles", "µg" = "micrograms", "µm" = "micrometres",
             "µL" = "microlitres", "µl" = "microlitres", "mg" = "milligrams",
             "ng" = "nanograms", "mmol" = "millimoles", "kg" = "kilograms")
  denominators <- c("m³" = "cubic metre", "m3" = "cubic metre", "m²" = "square metre",
                    "kg" = "kilogram", "L" = "litre", "l" = "litre")
  for (unit in names(denominators)) {
    # Restrict slash substitutions to quantities, e.g. mg/L, rather than URLs.
    pat <- paste0("(?<=[0-9gGlL])\\s*/\\s*", unit, "(?![\\p{L}\\d])")
    s <- gsub(pat, paste0(" per ", denominators[[unit]], " "), s, perl = TRUE)
  }
  s <- gsub(r"(\bm(?:⁻³|\^?[−-]3)(?!\d))", " per cubic metre ", s, perl = TRUE)
  s <- gsub(r"(\bm(?:⁻²|\^?[−-]2)(?!\d))", " per square metre ", s, perl = TRUE)
  s <- gsub(r"(\bkg(?:⁻¹|\^?[−-]1)(?!\d))", " per kilogram ", s, perl = TRUE)
  s <- gsub(r"(\b[Ll](?:⁻¹|\^?[−-]1)(?!\d))", " per litre ", s, perl = TRUE)
  for (unit in names(units)) {
    pat <- paste0("(?<!\\p{L})", unit, "(?![\\p{L}\\d])")
    s <- gsub(pat, paste0(" ", units[[unit]], " "), s, perl = TRUE)
  }
  s <- gsub("\\bCI\\b", "confidence interval", s, perl = TRUE)
  s <- gsub("(?<![\\p{L}\\d])-([0-9])", " minus \\1", s, perl = TRUE)
  for (sym in names(.symbol_map)) s <- gsub(sym, .symbol_map[[sym]], s, fixed = TRUE)
  s
}

clean_paper_text <- function(s, do_strip_citations = TRUE, numeric_citations = TRUE) {
  if (!length(s) || is.na(s) || !nzchar(s)) return("")
  s <- gsub("[[:cntrl:]]", " ", enc2utf8(s))
  s <- gsub("[\u00A0\u202F]", " ", s)
  s <- gsub("\u00ad", "", s, fixed = TRUE)
  s <- chartr("‘’“”", "''\"\"", s)
  lig <- c("ﬀ" = "ff", "ﬁ" = "fi", "ﬂ" = "fl", "ﬃ" = "ffi", "ﬄ" = "ffl")
  for (glyph in names(lig)) s <- gsub(glyph, lig[[glyph]], s, fixed = TRUE)
  if (do_strip_citations) s <- strip_citations(s, numeric_citations)
  s <- .science(s)
  # Dollar-delimited contents are preserved, including monetary ranges.
  s <- gsub("\\bFig\\.\\s*(\\d)", "Figure \\1", s)
  s <- gsub("\\bEq\\.\\s*(\\d)", "Equation \\1", s)
  s <- gsub("\\bSec\\.\\s*(\\d)", "Section \\1", s)
  s <- gsub("\\bTab\\.\\s*(\\d)", "Table \\1", s)
  s <- gsub("\\s+([,.;:!?])", "\\1", s, perl = TRUE)
  trimws(gsub("\\s+", " ", s, perl = TRUE))
}

is_speakable_text <- function(text) {
  length(text) == 1L && !is.na(text) && grepl("[\\p{L}\\p{N}]", text, perl = TRUE)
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

.section_name <- function(s) {
  sub(r"(^(?:\d+(?:\.\d+)*|[ivxlcdm]+)[.):]?\s+)", "", tolower(trimws(s)), perl = TRUE)
}
is_reference_heading <- function(s) {
  grepl("^(references|bibliography|works cited|literature cited|references cited)[.:]?$",
        .section_name(s))
}
.is_appendix <- function(s) {
  # Preserve case in a subtitle so "Appendix A shows ..." remains prose.
  s <- sub(r"(^(?:\d+(?:\.\d+)*|[IVXLCDM]+)[.):]?\s+)", "", trimws(s),
           ignore.case = TRUE, perl = TRUE)
  nchar(s) <= 90L && grepl(paste0(
    r"(^(?i:appendi(?:x|ces)|supplement(?:ary|al)?(?: materials?| information)?|supporting information))",
    r"((?:\s+(?:[a-zA-Z]\d{0,2}|\d+|[IVX]+)\b)?+(?:\s*[:.–—-].*|\s+\p{Lu}[^.!?]*)?$)"
  ), s, perl = TRUE)
}

.caption_start_re <- paste0(
  r"(^(?i:(figure|fig\.?|table))\s*[.:]?\s*)",
  r"(((?:[Ss]?\d+[a-zA-Z]?|[IVXLCDMivxlcdm]+))\b)",
  r"((?:\s*[.:–—-]\s*|\s+(?=\p{Lu})|(?=\s*$))(.*)$)"
)

match_caption_start <- function(ln) {
  ln <- trimws(ln)
  m <- regmatches(ln, regexec(.caption_start_re, ln, perl = TRUE))[[1L]]
  if (length(m) != 4L) return(NULL)
  kind <- if (tolower(m[2L]) == "table") "table" else "figure"
  list(kind = kind, number = m[3L], rest = trimws(m[4L]))
}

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

# Keep paragraphs intact when short, split at sentence then clause boundaries,
# then at whitespace. Even one exceptionally long URL must obey the hard limit.
pack_sentences <- function(text, max_chars = 380L, clause_soft_limit = 180L) {
  stopifnot(length(max_chars) == 1L, is.finite(max_chars), max_chars >= 1)
  text <- trimws(text)
  if (!nzchar(text)) return(character())
  if (nchar(text) <= max_chars) return(text)
  pieces <- unlist(lapply(split_into_sentences(text), function(s)
    if (nchar(s) > max_chars) split_long_sentence_into_clauses(s, clause_soft_limit) else s),
    use.names = FALSE)
  out <- list()
  current <- ""
  for (piece in pieces) {
    candidate <- if (nzchar(current)) paste(current, piece) else piece
    if (nchar(candidate) <= max_chars) {
      current <- candidate
      next
    }
    if (nzchar(current)) out[[length(out) + 1L]] <- current
    while (nchar(piece) > max_chars) {
      cut <- regexpr("\\s+\\S*$", substr(piece, 1, max_chars + 1L), perl = TRUE)[1L]
      end <- if (cut > 1L) cut - 1L else max_chars
      out[[length(out) + 1L]] <- substr(piece, 1, end)
      piece <- trimws(substring(piece, end + 1L))
    }
    current <- piece
  }
  if (nzchar(current)) out[[length(out) + 1L]] <- current
  unlist(out, use.names = FALSE)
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

# ---------- PDF layout ----------
# Coordinates are points from the upper left, in the same frame as pdf_data().
# Optional exclusions are a data frame or a CSV with page,xmin,ymin,xmax,ymax.
# A box is excluded when its centre falls in a specified rectangle.
.read_regions <- function(regions, n) {
  if (is.null(regions)) return(NULL)
  if (is.character(regions) && length(regions) == 1L) {
    if (!file.exists(regions)) stop("Missing local exclusions CSV.")
    regions <- utils::read.csv(regions)
  }
  cols <- c("page", "xmin", "ymin", "xmax", "ymax")
  if (!is.data.frame(regions) || !all(cols %in% names(regions)))
    stop("Exclusions require columns page,xmin,ymin,xmax,ymax.")
  regions <- regions[cols]
  if (!all(vapply(regions, is.numeric, logical(1))) ||
      !all(is.finite(as.matrix(regions))) ||
      any(regions$page != floor(regions$page) | regions$page < 1 | regions$page > n |
          regions$xmin < 0 | regions$ymin < 0 |
          regions$xmax <= regions$xmin | regions$ymax <= regions$ymin))
    stop("Invalid page number or exclusion coordinates.")
  regions
}

.mask_boxes <- function(df, regions) {
  if (is.null(regions) || !nrow(regions) || !nrow(df)) return(df)
  x <- df$x + df$width / 2
  y <- df$y + df$height / 2
  keep <- rep(TRUE, nrow(df))
  for (i in seq_len(nrow(regions))) {
    a <- regions[i, ]
    keep <- keep & !(x >= a$xmin & x <= a$xmax & y >= a$ymin & y <= a$ymax)
  }
  df[keep, , drop = FALSE]
}

.rows <- function(df) {
  if (is.null(df) || !nrow(df)) return(list())
  cols <- c("x", "y", "width", "height", "text")
  if (!all(cols %in% names(df))) stop("Unexpected pdf_data() columns.")
  df <- df[stats::complete.cases(df[cols]) & df$height > 0 &
             df$width >= 0 & nzchar(trimws(df$text)), , drop = FALSE]
  if (!nrow(df)) return(list())
  df$cy <- df$y + df$height / 2
  df <- df[order(df$cy, df$x), , drop = FALSE]
  tol <- max(1, 0.48 * stats::median(df$height))
  id <- integer(nrow(df))
  first <- 1L
  group <- 1L
  for (i in seq_len(nrow(df))) {
    if (df$cy[i] - df$cy[first] > tol) {
      group <- group + 1L
      first <- i
    }
    id[i] <- group
  }
  # Rows still contain the original boxes. Do not merge aligned columns here.
  lapply(split(df, id), function(z) z[order(z$x), , drop = FALSE])
}

.box_text <- function(z) {
  if (nrow(z) == 1L) return(trimws(z$text[1L]))
  gap <- z$x[-1L] - head(z$x + z$width, -1L)
  sep <- if ("space" %in% names(z))
    head(z$space %in% TRUE, -1L) | gap > 0.18 * stats::median(z$height) else
    rep(TRUE, nrow(z) - 1L)
  trimws(paste0(z$text, c(ifelse(sep, " ", ""), ""), collapse = ""))
}

# Find a persistent central strip of whitespace. Require multiple rows on
# both sides with overlapping vertical coverage. Full-width rows can cross it.
.spanning_title <- function(z, width, h) {
  x0 <- min(z$x)
  x1 <- max(z$x + z$width)
  centred <- abs((x0 + x1 - width) / 2) < 0.06 * width
  gap <- z$x[-1L] - head(z$x + z$width, -1L)
  centred && (x1 - x0 < 0.38 * width || stats::median(z$height) > 1.2 * h) &&
    !any(gap > h * 0.85)
}

.gutter <- function(rows, width, h) {
  if (length(rows) < 2L) return(NA_real_)
  z <- do.call(rbind, rows)
  ids <- rep(seq_along(rows), vapply(rows, nrow, integer(1)))
  centre <- width / 2
  grid <- seq(0.32 * width, 0.68 * width, length.out = 61L)
  # Do not infer a newspaper layout from a page of mostly numeric table rows.
  prose <- vapply(rows, function(r) {
    gaps <- r$x[-1L] - head(r$x + r$width, -1L)
    sum(gaps > 1.15 * h) < 2L && !.spanning_title(r, width, h) &&
      any(grepl("\\p{L}{2}", r$text, perl = TRUE))
  }, logical(1))
  valid <- prose[ids]
  letters <- grepl("\\p{L}{2}", z$text, perl = TRUE)
  count <- sum(prose)
  if (count < 2L) return(NA_real_)
  required <- max(2L, ceiling(0.19 * count))
  score <- vapply(grid, function(x) {
    left <- z$x + z$width <= x - h * 0.42
    right <- z$x >= x + h * 0.42
    blocked <- unique(ids[valid & !left & !right])
    a <- setdiff(ids[valid & left & letters], blocked)
    b <- setdiff(ids[valid & right & letters], blocked)
    if (min(length(a), length(b)) < required || length(blocked) > 0.48 * count)
      return(-Inf)
    overlap <- min(max(a), max(b)) - max(min(a), min(b))
    if (overlap < 1) return(-Inf)
    (length(intersect(a, b)) + 0.6 * min(length(a), length(b)) -
       1.5 * length(blocked)) / count - 0.6 * abs(x - centre) / width
  }, numeric(1))
  if (max(score) <= 0) NA_real_ else grid[which.max(score)]
}

.line <- function(z, col, page_height) {
  h <- stats::median(z$height)
  y <- stats::median(z$cy)
  gaps <- z$x[-1L] - head(z$x + z$width, -1L)
  big <- which(gaps > 1.15 * h)
  starts <- z$x[c(1L, big + 1L)]
  list(text = .box_text(z), x = min(z$x), right = max(z$x + z$width),
       y = y, h = h, col = col, rel = y / page_height,
       starts = starts, cells = length(starts),
       numbers = sum(grepl("^[<(±+−-]*[0-9]", z$text, perl = TRUE)),
       words = nrow(z), omit = FALSE, reason = "")
}

reorder_page_columns <- function(df, width, height, detect = TRUE) {
  rows <- .rows(df)
  if (!length(rows)) return(list())
  h <- stats::median(vapply(rows, function(z) stats::median(z$height), numeric(1)))
  mid <- if (detect) .gutter(rows, width, h) else NA_real_
  parts <- list()
  band <- 0L
  add <- function(z, col, band_number) {
    item <- .line(z, col, height)
    item$band <- band_number
    item$centred <- abs((item$x + item$right) / 2 - width / 2) < width * 0.07
    parts[[length(parts) + 1L]] <<- item
  }
  for (z in rows) {
    if (is.na(mid)) {
      add(z, 1L, band)
      next
    }
    left <- z$x + z$width <= mid
    right <- z$x >= mid
    split_ok <- any(left) && any(right) &&
      min(z$x[right]) - max((z$x + z$width)[left]) >= 0.85 * h
    if (.spanning_title(z, width, h) || any(!left & !right) ||
        (any(left) && any(right) && !split_ok)) {
      # Spanning headings, abstracts and single-column bands keep vertical order.
      add(z, 0L, band + 1L)
      band <- band + 2L
    } else {
      if (any(left)) add(z[left, , drop = FALSE], 1L, band)
      if (any(right)) add(z[right, , drop = FALSE], 2L, band)
    }
  }
  ord <- order(vapply(parts, function(a) a$band, integer(1)),
               vapply(parts, function(a) a$col, integer(1)),
               vapply(parts, function(a) a$y, numeric(1)))
  parts[ord]
}

.margin_key <- function(a) {
  zone <- if (a$rel < 0.09) "top" else if (a$rel > 0.91) "bottom" else ""
  if (!nzchar(zone) || nchar(a$text) > 120L) return("")
  norm <- gsub("\\s+", " ", gsub("[0-9]+", "#", tolower(trimws(a$text))))
  paste(zone, norm)
}

strip_boilerplate_and_page_numbers <- function(pages, threshold = 0.4) {
  keys <- lapply(pages, function(lines) vapply(lines, .margin_key, character(1)))
  counts <- table(unlist(lapply(keys, unique), use.names = FALSE))
  boiler <- if (length(pages) >= 3L)
    names(counts)[counts >= max(2, ceiling(threshold * length(pages)))] else character()
  Map(function(lines, k) {
    keep <- vapply(seq_along(lines), function(i) {
      a <- lines[[i]]
      if (!nzchar(k[i])) return(TRUE)
      folio <- grepl(r"(^(?:page\s+)?(?:\d{1,4}|[ivxl]{1,7})(?:\s*(?:of|/)\s*\d+)?$)",
                     a$text, ignore.case = TRUE, perl = TRUE)
      !folio && !(k[i] %in% boiler)
    }, logical(1))
    lines[keep]
  }, pages, keys)
}

# Mark repeated cell boundaries and sparse plot labels next to a caption.
# This is deliberately conservative. Use explicit rectangles for complex pages.
.mark_nonprose <- function(lines) {
  n <- length(lines)
  if (n < 2L) return(lines)
  caps <- lapply(lines, function(a) match_caption_start(a$text))
  kind <- vapply(caps, function(a) if (is.null(a)) "" else a$kind, character(1))
  typical <- stats::median(vapply(lines, function(a) a$h, numeric(1)))
  for (i in seq_len(n)) {
    a <- lines[[i]]
    if (nzchar(kind[i])) next
    near <- seq.int(max(1L, i - 10L), min(n, i + 10L))
    near <- near[vapply(near, function(j)
      abs(a$y - lines[[j]]$y) <= 14 * typical &&
        (a$col == lines[[j]]$col || lines[[j]]$col == 0L), logical(1))]
    near_table <- any(kind[near] == "table")
    near_fig <- any(kind[near] == "figure")
    adjacent <- intersect(near, c(i - 1L, i + 1L))
    grid <- a$cells >= 2L && any(vapply(adjacent, function(j) {
      b <- lines[[j]]
      if (nzchar(kind[j]) || b$cells < 2L || abs(a$y - b$y) > 2.4 * typical)
        return(FALSE)
      aligned <- sum(vapply(a$starts, function(x) any(abs(x - b$starts) <= typical),
                            logical(1)))
      aligned >= 2L && (near_table || (a$cells >= 3L && b$cells >= 3L &&
                                        a$numbers + b$numbers >= 2L))
    }, logical(1)))
    tabular <- near_table && a$numbers >= 2L && a$numbers >= a$words / 2 &&
      !grepl("[.!?]$", a$text)
    label <- near_fig && a$words <= 6L && a$h < 0.87 * typical &&
      !grepl("[.!?]$", a$text) && !is_heading_line(a$text)
    if (grid || tabular || label) {
      lines[[i]]$omit <- TRUE
      lines[[i]]$reason <- if (label) "plot label" else "table row"
    }
  }
  lines
}

# Read Poppler's fixed -bbox output when the R bindings are unavailable.
# Only the local command's page and word records are used. No XML entities
# are fetched or evaluated. Fail on an unexpected format rather than dropping words.
.poppler_data <- function(pdf_path, stage) {
  path <- file.path(stage, "layout.html")
  .run(.find_bin("pdftotext"), c("-bbox", "-cropbox", "-enc", "UTF-8", pdf_path, path),
       "Poppler text extraction")
  s <- trimws(readLines(path, warn = FALSE, encoding = "UTF-8"))
  unescape <- function(x) {
    for (key in c("&quot;", "&apos;", "&#39;", "&lt;", "&gt;", "&amp;")) {
      val <- switch(key, "&quot;" = '"', "&apos;" = "'", "&#39;" = "'",
                    "&lt;" = "<", "&gt;" = ">", "&amp;" = "&")
      x <- gsub(key, val, x, fixed = TRUE)
    }
    x
  }
  attr_num <- function(tags, key) {
    pat <- paste0('^.*\\s', key, '="([-+.0-9]+)".*$')
    val <- suppressWarnings(as.numeric(sub(pat, "\\1", tags, perl = TRUE)))
    if (any(!is.finite(val))) stop("Invalid Poppler coordinate.")
    val
  }
  starts <- grep("^<page\\s", s)
  ends <- grep("^</page>", s)
  if (!length(starts) || length(starts) != length(ends) || any(ends <= starts))
    stop("Unrecognized Poppler page records.")
  sizes <- data.frame(width = attr_num(s[starts], "width"),
                      height = attr_num(s[starts], "height"))
  pages <- lapply(seq_along(starts), function(i) {
    tags <- grep("^<word\\s", s[starts[i]:ends[i]], value = TRUE)
    if (any(!grepl("</word>$", tags))) stop("Unrecognized Poppler word record.")
    x <- attr_num(tags, "xMin")
    y <- attr_num(tags, "yMin")
    data.frame(x = x, y = y, width = attr_num(tags, "xMax") - x,
               height = attr_num(tags, "yMax") - y,
               text = unescape(sub("^<word[^>]*>(.*)</word>$", "\\1", tags)))
  })
  title <- grep("^<title>.*</title>$", s, value = TRUE)
  title <- if (length(title)) unescape(sub("^<title>(.*)</title>$", "\\1", title[1L])) else ""
  list(pages = pages, sizes = sizes, title = title, backend = "poppler")
}

.pdf_data <- function(pdf_path, stage, backend) {
  if (backend == "poppler" || (backend == "auto" && !requireNamespace("pdftools", quietly = TRUE)))
    return(.poppler_data(pdf_path, stage))
  .require_pkg("pdftools")
  tryCatch({
    title <- tryCatch(pdftools::pdf_info(pdf_path)$keys$Title, error = function(e) NULL)
    list(pages = pdftools::pdf_data(pdf_path), sizes = pdftools::pdf_pagesize(pdf_path),
         title = title, backend = "pdftools")
  }, error = function(e) {
    if (backend != "auto" || is.null(.find_bin("pdftotext", TRUE))) stop(e)
    warning("pdftools extraction failed. Using local Poppler bounding boxes.")
    .poppler_data(pdf_path, stage)
  })
}

extract_pages_ordered <- function(data, use_column_detection = TRUE, regions = NULL,
                                  skip_tables = TRUE) {
  pd <- data$pages
  sizes <- data$sizes
  if (nrow(sizes) != length(pd) || !length(pd) ||
      any(!is.finite(sizes$width) | !is.finite(sizes$height) |
          sizes$width <= 0 | sizes$height <= 0)) stop("Invalid PDF page dimensions.")
  regions <- .read_regions(regions, length(pd))
  empty <- which(vapply(pd, nrow, integer(1)) == 0L)
  if (length(empty) == length(pd)) stop("No text layer detected. Apply OCR locally first.")
  if (length(empty)) warning("Pages without a text layer: ", paste(empty, collapse = ", "))
  pages <- lapply(seq_along(pd), function(i) {
    mask <- if (!is.null(regions)) regions[regions$page == i, , drop = FALSE]
    boxes <- .mask_boxes(pd[[i]], mask)
    reorder_page_columns(boxes, sizes$width[i], sizes$height[i], use_column_detection)
  })
  pages <- strip_boilerplate_and_page_numbers(pages)
  if (skip_tables) pages <- lapply(pages, .mark_nonprose)
  pages
}

# ---------- Narration tokens and media ----------
.caption_continues <- function(a, b, caption) {
  if (b$omit || a$col != b$col || a$band != b$band ||
      b$y <= a$y || b$y - a$y > 1.55 * a$h || abs(b$h - a$h) > 0.13 * a$h ||
      abs(b$x - a$x) > 2.0 * a$h || b$cells > 1L ||
      !is.null(match_caption_start(b$text)) || is_heading_line(b$text) ||
      is_reference_heading(b$text) || .is_appendix(b$text)) return(FALSE)
  !nzchar(caption) || (!grepl("[.!?]$", caption) &&
                         grepl("^[\\p{Ll}(]", b$text, perl = TRUE))
}

build_tokens_from_pages <- function(pages, do_skip_references = TRUE,
                                    do_strip_citations = TRUE, do_read_captions = TRUE,
                                    numeric_citations = TRUE) {
  tokens <- list()
  media <- list()
  removed <- list()
  in_refs <- FALSE
  buffer <- character()
  last <- NULL
  emit <- function(type, text, strip = FALSE) {
    txt <- clean_paper_text(text, strip, numeric_citations)
    if (is_speakable_text(txt))
      tokens[[length(tokens) + 1L]] <<- list(type = type, text = txt)
  }
  flush <- function() {
    if (length(buffer)) emit("para", paste(buffer, collapse = " "), do_strip_citations)
    buffer <<- character()
    last <<- NULL
  }
  for (p in seq_along(pages)) {
    lines <- pages[[p]]
    i <- 1L
    while (i <= length(lines)) {
      a <- lines[[i]]
      i <- i + 1L
      ln <- a$text
      if (do_skip_references && is_reference_heading(ln)) {
        flush()
        in_refs <- TRUE
        next
      }
      appendix <- .is_appendix(ln)
      if (appendix) in_refs <- FALSE
      if (in_refs) next
      if (a$omit) {
        flush()
        removed[[length(removed) + 1L]] <- list(page = p, text = ln, reason = a$reason)
        next
      }
      cap <- match_caption_start(ln)
      if (!is.null(cap)) {
        flush()
        caption <- cap$rest
        extra <- 0L
        while (i <= length(lines) && extra < 3L &&
               .caption_continues(a, lines[[i]], caption)) {
          a <- lines[[i]]
          caption <- trimws(paste(caption, a$text))
          i <- i + 1L
          extra <- extra + 1L
        }
        label <- paste(if (cap$kind == "table") "Table" else "Figure", cap$number)
        media[[length(media) + 1L]] <- list(kind = cap$kind, label = label,
                                            caption = caption, page = p)
        if (do_read_captions) emit("caption", paste(label, caption), do_strip_citations)
        next
      }
      title <- p == 1L && i == 2L && isTRUE(a$centred) && a$rel < 0.33 &&
        nchar(ln) < 180L && !grepl("[.!]$", ln)
      if (title || appendix || is_heading_line(ln)) {
        flush()
        emit("heading", ln)
        next
      }
      if (!is.null(last)) {
        same <- last$page == p && last$col == a$col
        if (!same && (last$col == 0L || a$col == 0L)) flush()
        else if (same && a$y - last$y > 1.85 * max(a$h, last$h)) flush()
        else if (!same && grepl("[.!?]$", last$text)) flush()
      }
      k <- length(buffer)
      if (k && grepl("\\p{L}-$", buffer[k], perl = TRUE) &&
          grepl("^\\p{Ll}", ln, perl = TRUE)) {
        buffer[k] <- paste0(sub("-$", "", buffer[k]), ln)
      } else buffer <- c(buffer, ln)
      a$page <- p
      last <- a
    }
  }
  flush()
  list(tokens = tokens, media = media, removed = removed)
}

# ---------- Media report ----------
.md_text <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("[", "&#91;", x, fixed = TRUE)
  gsub("]", "&#93;", x, fixed = TRUE)
}

write_media_report <- function(result, pdf_path, out_dir, stage, backend, dpi = 150L,
                               extract_rasters = TRUE) {
  entries <- result$media
  doc <- c(paste("# Tables and figures in", .md_text(basename(pdf_path))), "")
  pages <- sort(unique(vapply(entries, function(m) m$page, integer(1))))
  bin <- if (extract_rasters && length(pages)) .find_bin("pdfimages", optional = TRUE)
  folder <- "paper_media_images"
  dest <- file.path(out_dir, folder)
  if (length(pages) && !dir.exists(dest) && !dir.create(dest, mode = "0700"))
    stop("Cannot create the media folder.")
  if (!length(pages)) doc <- c(doc, "No captions detected.", "")
  for (p in pages) {
    doc <- c(doc, paste("## Page", p), "")
    for (m in entries) if (m$page == p)
      doc <- c(doc, paste0("**", m$label, "** ", .md_text(m$caption)), "")
    stem <- sprintf("page_%04d", p)
    path <- file.path(stage, paste0(stem, ".png"))
    ok <- tryCatch({
      if (backend == "pdftools")
        pdftools::pdf_convert(pdf_path, format = "png", pages = p,
                              filenames = path, dpi = dpi, verbose = FALSE)
      else
        .run(.find_bin("pdftocairo"), c("-png", "-singlefile", "-f", p, "-l", p,
                                       "-r", dpi, pdf_path, file.path(stage, stem)),
             "Page rendering")
      .nonempty(path)
    }, error = function(e) FALSE)
    if (ok) {
      .publish(path, file.path(dest, basename(path)))
      doc <- c(doc, sprintf("![Full page %d](%s/%s)", p, folder, basename(path)), "")
    } else {
      warning("Full-page rendering failed on page ", p, ".")
      doc <- c(doc, "_Full-page render unavailable._", "")
    }
    # An embedded image may be a logo, mask or panel. Keep the full page
    # regardless, and never claim to have matched rasters to specific captions.
    if (!is.null(bin)) {
      root <- file.path(stage, paste0(stem, "_raster"))
      success <- tryCatch({
        .run(bin, c("-f", p, "-l", p, "-png", pdf_path, root), "pdfimages")
        TRUE
      }, error = function(e) FALSE)
      if (!success) {
        warning("Raster extraction failed on page ", p, ".")
        next
      }
      imgs <- list.files(stage, paste0("^", stem, "_raster-[0-9]+\\.png$"), full.names = TRUE)
      for (img in imgs) if (.nonempty(img)) {
        .publish(img, file.path(dest, basename(img)))
        doc <- c(doc, sprintf("[Embedded image on page %d](%s/%s)", p, folder, basename(img)), "")
      }
    }
  }
  if (length(result$removed)) {
    doc <- c(doc, "## Automatically excluded lines", "",
             "Review these candidates. Use --keep-tables to disable automatic exclusions.", "")
    for (a in result$removed)
      doc <- c(doc, sprintf("- Page %d (%s) %s", a$page, a$reason, .md_text(a$text)))
  }
  path <- file.path(stage, "paper_media.md")
  .write_utf8(doc, path)
  .publish(path, file.path(out_dir, basename(path)))
}

# ---------- Deterministic synthesis plan ----------
.plan <- function(tokens, seed = 2026L, voice = "en-US-AriaNeural") {
  saved <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
    get(".Random.seed", envir = .GlobalEnv)
  on.exit({
    if (is.null(saved)) {
      if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
        rm(".Random.seed", envir = .GlobalEnv)
    } else assign(".Random.seed", saved, envir = .GlobalEnv)
  })
  set.seed(seed)
  plan <- list()
  for (tk in tokens) {
    heading <- tk$type == "heading"
    pieces <- pack_sentences(tk$text, if (heading) 200L else 380L)
    pieces <- pieces[vapply(pieces, is_speakable_text, logical(1))]
    for (j in seq_along(pieces)) {
      rate <- if (heading) jitter_rate("-10%", 2) else jitter_rate("+0%", 4)
      pitch <- if (heading) jitter_pitch("-2Hz", 1) else jitter_pitch("+0Hz", 3)
      pre <- if (heading && j == 1L) pause_before_heading() else 0
      post <- if (heading && j == length(pieces)) pause_after_heading() else
        pause_for_chunk_end(pieces[j])
      if (!heading && j == length(pieces)) post <- post + pause_for_paragraph_break()
      plan[[length(plan) + 1L]] <- list(text = pieces[j], voice = voice, rate = rate,
                                        pitch = pitch, before = pre, after = post)
    }
  }
  if (!length(plan)) stop("No speakable chunks in the narration.")
  plan
}

# ---------- Short, fixed-format audio clips ----------
# Keep only one speech chunk in RAM. Decode to mono signed 16-bit PCM first,
# measure the untrimmed signal and retain a margin before and after activity.
.sr <- 24000L
.trim_pcm <- function(x, sr = .sr) {
  if (!length(x) || anyNA(x)) stop("Missing or damaged audio.")
  active <- which(abs(x) >= 104L)  # about -50 dBFS
  if (length(active) < ceiling(0.005 * sr)) stop("Silent or near-empty speech clip.")
  pad <- round(0.08 * sr)
  first <- max(1L, active[1L] - pad)
  last <- min(length(x), active[length(active)] + pad)
  if (length(x) > 0.15 * sr && last - first + 1L < 0.15 * length(x)) return(x)
  x[seq.int(first, last)]
}

# Canonical RIFF PCM header for the short clips only. All clips, including
# pauses, have the same codec, time base, sample rate and channel count.
.wav_header <- function(n, sr = .sr) {
  stopifnot(n > 0, n <= 1e8)
  le <- function(x, size = 4L) writeBin(as.integer(x), raw(), size = size, endian = "little")
  c(charToRaw("RIFF"), le(36 + 2 * n), charToRaw("WAVEfmt "), le(16L),
    le(c(1L, 1L), 2L), le(c(sr, 2L * sr)), le(c(2L, 16L), 2L),
    charToRaw("data"), le(2 * n))
}

.write_wav <- function(x, path) {
  if (!length(x) || anyNA(x) || any(x < -32768L | x > 32767L)) stop("Invalid PCM data.")
  con <- file(path, "wb")
  on.exit(close(con))
  writeBin(.wav_header(length(x)), con)
  writeBin(as.integer(x), con, size = 2L, endian = "little")
  invisible(length(x))
}

.read_speech <- function(path) {
  bytes <- file.size(path)
  if (is.na(bytes) || bytes <= 44 || bytes > 2e8 + 44 || bytes %% 2 != 0)
    stop("Invalid clip length.")
  n <- (bytes - 44) / 2
  con <- file(path, "rb")
  on.exit(close(con))
  if (!identical(readBin(con, raw(), 44L), .wav_header(n))) stop("Incorrect WAV format.")
  x <- readBin(con, integer(), n = n, size = 2L, signed = TRUE, endian = "little")
  if (length(x) != n || sum(abs(x) >= 104L) < ceiling(0.005 * .sr))
    stop("Silent or truncated cached speech.")
  x
}

.hash_file <- function(path) {
  key <- unname(tools::md5sum(path))
  if (length(key) != 1L || is.na(key)) stop("Could not calculate a file checksum.")
  key
}

.engine_config <- function(engine, model, allow_online, stage) {
  if (engine == "edge" && !isTRUE(allow_online))
    stop("Edge sends text to Microsoft. Online synthesis requires --allow-online.")
  ff <- .find_bin("ffmpeg")
  if (engine == "piper") {
    if (!nzchar(model) || !.nonempty(model) || !.nonempty(paste0(model, ".json")))
      stop("Set PIPER_MODEL or --model to a local .onnx file with an adjacent .onnx.json file.")
    model <- normalizePath(model, winslash = "/", mustWork = TRUE)
    bin <- .find_bin("piper")
    version <- c(.hash_file(model), .hash_file(paste0(model, ".json")))
  } else if (engine == "flite") {
    bin <- ff
    version <- "flite-slt"
  } else {
    bin <- .find_bin("edge-tts")
    ver <- file.path(stage, "edge-version.txt")
    .run(bin, "--version", "Edge version check", stdout = ver, stderr = ver)
    version <- paste(readLines(ver, warn = FALSE), collapse = " ")
    if (grepl("7\\.2\\.[0-9]+\\b", version))
      warning("Older Edge versions can fail during synthesis. Check the installed release.")
    message("Online mode enabled. Narration text will be sent to Microsoft.")
  }
  list(engine = engine, bin = bin, ff = ff, model = model,
       identity = c("pcm24-v1", engine, version, .hash_file(bin), .hash_file(ff)))
}

.flite <- function(ff, work, speed) {
  # Relative filenames keep FFmpeg filter syntax independent of the user's path.
  previous <- setwd(work)
  on.exit(setwd(previous))
  tempo <- formatC(speed, format = "f", digits = 5L, decimal.mark = ".")
  .run(ff, c("-nostdin", "-v", "error", "-xerror", "-f", "lavfi", "-i",
             "flite=textfile=input.txt:voice=slt", "-af", paste0("atempo=", tempo),
             "-c:a", "pcm_s16le", "speech.wav"), "FFmpeg Flite synthesis")
}

.synthesize_once <- function(item, cfg, stage, dest) {
  # A separate work directory per attempt prevents reuse of stale/partial audio.
  work <- tempfile("speech-", tmpdir = stage)
  if (!dir.create(work, mode = "0700")) stop("Cannot create audio work directory.")
  on.exit(unlink(work, recursive = TRUE, force = TRUE))
  txt <- file.path(work, "input.txt")
  .write_utf8(item$text, txt)
  speed <- 1 + as.numeric(sub("%", "", item$rate, fixed = TRUE)) / 100
  if (cfg$engine == "piper") {
    media <- file.path(work, "speech.wav")
    scale <- formatC(1 / speed, format = "f", digits = 5L, decimal.mark = ".")
    .run(cfg$bin, c("-m", cfg$model, "-f", media, "--length_scale", scale),
         "Piper", stdin = txt)
  } else if (cfg$engine == "flite") {
    media <- file.path(work, "speech.wav")
    .flite(cfg$ff, work, speed)
  } else {
    media <- file.path(work, "speech.mp3")
    .run(cfg$bin, c("--voice", item$voice, paste0("--rate=", item$rate),
                    paste0("--pitch=", item$pitch), "-f", txt, "--write-media", media),
         "Edge synthesis")
  }
  if (!.nonempty(media)) stop("The engine produced no audio.")
  raw_path <- file.path(work, "decoded.pcm")
  .run(cfg$ff, c("-nostdin", "-v", "error", "-xerror", "-i", media, "-map", "0:a:0",
                 "-vn", "-ar", .sr, "-ac", 1L, "-c:a", "pcm_s16le", "-f", "s16le",
                 raw_path), "Audio decoding")
  bytes <- file.size(raw_path)
  if (is.na(bytes) || bytes <= 0 || bytes %% 2 != 0 || bytes > 2e8)
    stop("Unexpected decoded audio length.")
  samples <- readBin(raw_path, integer(), n = bytes / 2, size = 2L, endian = "little")
  if (length(samples) != bytes / 2) stop("Truncated PCM data.")
  out <- file.path(work, "checked.wav")
  n <- .write_wav(.trim_pcm(samples), out)
  if (file.size(out) != 44 + n * 2) stop("Incomplete audio write.")
  .publish(out, dest)
  n
}

.cache_key <- function(item, cfg, stage) {
  # Content identifier only. Pacing silence is regenerated independently.
  path <- tempfile(tmpdir = stage)
  on.exit(unlink(path))
  fields <- if (cfg$engine == "edge") c("text", "voice", "rate", "pitch") else c("text", "rate")
  writeBin(serialize(list(cfg$identity, item[fields]), NULL, version = 2L), path)
  .hash_file(path)
}

.speech_clip <- function(item, cfg, stage, dest, cache, index, attempts = 2L) {
  if (!is.null(cache)) {
    key <- .cache_key(item, cfg, stage)
    wav <- file.path(cache, paste0(key, ".wav"))
    sumfile <- paste0(wav, ".md5")
    if (.nonempty(wav) && .nonempty(sumfile)) {
      hit <- tryCatch({
        if (!identical(readLines(sumfile, n = 1L, warn = FALSE), .hash_file(wav)))
          stop("Checksum mismatch.")
        x <- .read_speech(wav)
        .write_wav(x, dest)
      }, error = function(e) NULL)
      if (!is.null(hit)) return(hit)
      warning("Replacing invalid cached audio for chunk ", index, ".")
    }
  }
  for (attempt in seq_len(attempts)) {
    n <- tryCatch(.synthesize_once(item, cfg, stage, dest), error = function(e) {
      if (attempt == attempts)
        stop("Synthesis aborted at chunk ", index, " after ", attempts, " attempts. ",
             conditionMessage(e), call. = FALSE)
      message("Retrying chunk ", index, ".")
      Sys.sleep(1)
      NULL
    })
    if (!is.null(n)) break
  }
  if (!is.null(cache)) {
    tmp <- tempfile("clip-", tmpdir = stage)
    if (!file.copy(dest, tmp)) stop("Cannot stage the cache entry.")
    digest <- .hash_file(tmp)
    .publish(tmp, wav)
    .write_utf8(digest, tmp)
    .publish(tmp, sumfile)
  }
  n
}

# FFmpeg concatenates in manifest order. A repeated filename must play again.
.export_audio <- function(ff, manifest, output, expected, stage, bitrate = "96k") {
  tmp <- file.path(stage, "validated.mp3")
  .run(ff, c("-nostdin", "-v", "error", "-xerror", "-f", "concat", "-safe", "1",
             "-i", manifest, "-map", "0:a:0", "-af", "loudnorm=I=-18:TP=-2:LRA=9",
             "-ar", .sr, "-ac", 1L, "-c:a", "libmp3lame", "-b:a", bitrate, tmp),
       "FFmpeg concatenation and encoding", timeout = 0L)
  if (!.nonempty(tmp)) stop("The encoder produced no MP3.")
  # Decode the whole staged MP3. Compare sample counts and reject pure silence.
  log <- file.path(stage, "audio-check.log")
  .run(ff, c("-nostdin", "-hide_banner", "-v", "info", "-xerror", "-i", tmp,
             "-map", "0:a:0", "-af", "volumedetect", "-f", "null", "-"),
       "MP3 verification", stderr = log, timeout = 0L)
  lines <- readLines(log, warn = FALSE)
  metric <- function(field) {
    pat <- paste0(".*", field, ":\\s*([-0-9.]+).*")
    v <- grep(pat, lines, value = TRUE, perl = TRUE)
    if (!length(v)) return(NA_real_)
    as.numeric(sub(pat, "\\1", tail(v, 1L), perl = TRUE))
  }
  peak <- metric("max_volume")
  count <- metric("n_samples")
  if (!is.finite(peak) || peak <= -85 || !is.finite(count) ||
      abs(count - expected) > max(0.12 * .sr, expected * 0.0001))
    stop("MP3 verification failed. Output is silent, incomplete or has an unexpected duration.")
  .publish(tmp, output)
  invisible(count / .sr)
}

.render_audio <- function(plan, cfg, stage, output, resume, bitrate) {
  cache <- NULL
  if (resume) {
    cache <- file.path(dirname(output), ".paper_audio_cache")
    if (!dir.exists(cache) && !dir.create(cache, mode = "0700"))
      stop("Cannot create local audio cache.")
  }
  files <- character(3L * length(plan))
  used <- 0L
  total <- 0
  add <- function(name, n) {
    used <<- used + 1L
    files[used] <<- paste("file", name)
    total <<- total + n
  }
  pause <- function(seconds) {
    if (seconds <= 0) return(invisible(NULL))
    n <- round(.sr * seconds)
    name <- sprintf("pause_%06d.wav", n)
    path <- file.path(stage, name)
    if (!file.exists(path)) .write_wav(integer(n), path)
    add(name, n)
  }
  for (i in seq_along(plan)) {
    item <- plan[[i]]
    message("Speech chunk ", i, "/", length(plan))
    pause(item$before)
    name <- sprintf("speech_%07d.wav", i)
    n <- .speech_clip(item, cfg, stage, file.path(stage, name), cache, i)
    add(name, n)
    pause(item$after)
  }
  manifest <- file.path(stage, "audio.ffconcat")
  .write_utf8(c("ffconcat version 1.0", files[seq_len(used)]), manifest)
  .export_audio(cfg$ff, manifest, output, total, stage, bitrate)
}

# ---------- Public R and command-line entry points ----------
paper_to_speech <- function(pdf_path = "paper.pdf", out_dir = ".", dry_run = FALSE,
                            engine = "piper", model = Sys.getenv("PIPER_MODEL"),
                            allow_online = FALSE, resume = FALSE, backend = "auto",
                            enable_column_detection = TRUE, skip_references_section = TRUE,
                            strip_inline_citations = TRUE, numeric_citations = TRUE,
                            read_figure_table_captions = TRUE, read_pdf_title_as_intro = TRUE,
                            skip_tables = TRUE, regions = NULL, extract_rasters = TRUE,
                            media_render_dpi = 150L, voice = "en-US-AriaNeural",
                            seed = 2026L, bitrate = "96k") {
  if (!engine %in% c("piper", "flite", "edge")) stop("Choose piper, flite or edge.")
  if (!backend %in% c("auto", "pdftools", "poppler")) stop("Invalid PDF backend.")
  if (engine == "edge" && !isTRUE(allow_online) && !dry_run)
    stop("Online synthesis requires allow_online = TRUE or --allow-online.")
  if (length(pdf_path) != 1L || !.nonempty(pdf_path) || !grepl("\\.pdf$", pdf_path, TRUE))
    stop("Supply an existing, nonempty local PDF.")
  if (length(seed) != 1L || !is.finite(seed) || seed < 0 || seed > .Machine$integer.max ||
      seed != floor(seed)) stop("Supply an integer seed between 0 and 2147483647.")
  if (length(media_render_dpi) != 1L || !is.finite(media_render_dpi) ||
      media_render_dpi < 36 || media_render_dpi > 600) stop("DPI must be between 36 and 600.")
  if (!grepl("^(48|56|64|80|96|112|128|144|160)k$", bitrate))
    stop("Unsupported 24 kHz MP3 bitrate. Use, for example, 96k.")
  if (!dir.exists(out_dir) && !dir.create(out_dir, recursive = TRUE, mode = "0700"))
    stop("Cannot create the output directory.")
  pdf_path <- normalizePath(pdf_path, winslash = "/", mustWork = TRUE)
  out_dir <- normalizePath(out_dir, winslash = "/", mustWork = TRUE)
  stage <- tempfile(".paper-run-", tmpdir = out_dir)
  if (!dir.create(stage, mode = "0700")) stop("Cannot create a private work directory.")
  on.exit(unlink(stage, recursive = TRUE, force = TRUE), add = TRUE)

  data <- .pdf_data(pdf_path, stage, backend)
  pages <- extract_pages_ordered(data, enable_column_detection, regions, skip_tables)
  result <- build_tokens_from_pages(pages, skip_references_section, strip_inline_citations,
                                    read_figure_table_captions, numeric_citations)
  tokens <- result$tokens
  if (!length(tokens)) stop("No narratable body text. Check the text layer and exclusions.")
  title <- data$title
  if (read_pdf_title_as_intro && length(title) == 1L && !is.na(title) &&
      !grepl("^(untitled|microsoft word|r graphics output)", trimws(title), ignore.case = TRUE)) {
    intro <- clean_paper_text(title, FALSE)
    norm <- function(s) gsub("[^\\p{L}\\p{N}]", "", tolower(s), perl = TRUE)
    first <- paste(vapply(head(tokens, 3L), function(a) a$text, character(1)), collapse = " ")
    if (is_speakable_text(intro) && !startsWith(norm(first), norm(intro)))
      tokens <- c(list(list(type = "heading", text = intro)), tokens)
  }

  plan <- .plan(tokens, seed, voice)
  transcript <- file.path(out_dir, "narration.txt")
  report <- file.path(out_dir, "paper_media.md")
  output <- file.path(out_dir, "paper_reading.mp3")
  # A blank line separates tokens before sentence splitting and pacing.
  tmp <- file.path(stage, "narration.txt")
  .write_utf8(paste(vapply(tokens, function(a) a$text, character(1)), collapse = "\n\n"), tmp)
  .publish(tmp, transcript)
  write_media_report(result, pdf_path, out_dir, stage, data$backend,
                     media_render_dpi, extract_rasters)
  message("Transcript: ", transcript, "\nMedia report: ", report,
          "\n", length(plan), " speech chunks, ", length(result$media), " captions, ",
          length(result$removed), " automatically excluded rows.")
  info <- list(transcript = transcript, report = report, chunks = length(plan),
               captions = length(result$media), excluded = length(result$removed),
               backend = data$backend, audio = NULL, seconds = NULL)
  if (dry_run) {
    message("Dry run complete. No speech calls or MP3 changes.")
    return(invisible(info))
  }
  cfg <- .engine_config(engine, model, allow_online, stage)
  seconds <- .render_audio(plan, cfg, stage, output, resume, bitrate)
  info$audio <- output
  info$seconds <- seconds
  message(sprintf("Verified audio: %s (%.1f seconds)", output, seconds))
  invisible(info)
}

# Base R regression tests. No PDF, add-on packages, network, or speech engine needed.
paper_self_test <- function() {
  stopifnot(
    identical(clean_paper_text("From $5 to $10"), "From $5 to $10"),
    identical(clean_paper_text("water\tquality\nat site"), "water quality at site"),
    identical(clean_paper_text("CO₂, −3.5 °C, 25 µg/m³, 10 μmol/L, 5 mg kg⁻¹."),
              "carbon dioxide, minus 3.5 degrees Celsius, 25 micrograms per cubic metre, 10 micromoles per litre, 5 milligrams per kilogram."),
    identical(clean_paper_text("p < 0.05; R² = 0.87"), "p less than 0.05; R squared equals 0.87"),
    identical(strip_citations("Data (Smith et al., 2020)."), "Data."),
    identical(strip_citations("(García et al., 2020; Jones & Smith, 2021b)"), ""),
    identical(strip_citations("(Darwin, 1859) (van der Waals, 1910)"), ""),
    identical(strip_citations("(May 2020) (June 2015)"), "(May 2020) (June 2015)"),
    identical(strip_citations("95% CI [10, 20]"), "95% CI [10, 20]"),
    identical(strip_citations("Result [1, 3-5]."), "Result."),
    is.null(match_caption_start("Table 2 shows the results.")),
    is.null(match_caption_start("Figure 3 illustrates the trend.")),
    identical(match_caption_start("TABLE II. Data")$kind, "table"),
    identical(match_caption_start("Fig. 4: Results")$number, "4"),
    is_reference_heading("7. References"), is_reference_heading("IV. Works cited"),
    !is_reference_heading("References to previous studies."),
    .is_appendix("Appendix A. Methods"), .is_appendix("Supplementary material"),
    !.is_appendix("Appendix A shows the data"), !.is_appendix("Supplementary materials were used.")
  )
  text <- paste("The measured value was", strrep("a", 830), "units.")
  chunks <- pack_sentences(text, 80L)
  stopifnot(all(nchar(chunks) <= 80L),
            identical(gsub(" ", "", paste0(chunks, collapse = "")), gsub(" ", "", text)))
  boxes <- data.frame(x = c(260, 40, 340, 40, 340), y = c(40, 100, 100, 115, 115),
                      width = c(80, 200, 200, 160, 160), height = c(16, rep(10, 4)),
                      text = c("Study title", "Left one", "Right one", "Left two", "Right two"))
  lines <- reorder_page_columns(boxes, 600, 800)
  stopifnot(identical(vapply(lines, function(a) a$text, character(1)),
                      c("Study title", "Left one", "Left two", "Right one", "Right two")))
  make_page <- function(txt) {
    reorder_page_columns(data.frame(x = 40, y = 100 + 13 * seq_along(txt),
                                     width = 210, height = 10, text = txt), 600, 800, FALSE)
  }
  body <- make_page(c("1990", "cm", "mL", "mm"))
  stopifnot(length(strip_boilerplate_and_page_numbers(list(body))[[1L]]) == 4L)
  p <- list(make_page(c("Before.", "7. References", "Reference to omit.")),
            make_page(c("More citations.", "Appendix A", "Informa-", "tion retained.")))
  result <- build_tokens_from_pages(p)
  stopifnot(identical(vapply(result$tokens, function(a) a$text, character(1)),
                      c("Before.", "Appendix A", "Information retained.")))
  p <- list(make_page(c("Table 2. Annual flux.", "The data were collected locally.")))
  z <- build_tokens_from_pages(p, do_read_captions = FALSE)
  stopifnot(length(z$media) == 1L, identical(z$tokens[[1]]$text, "The data were collected locally."))
  grid <- data.frame(x = c(40, 40, 140, 240, 40, 140, 240),
                     y = c(100, rep(c(115, 130), each = 3)), width = 25, height = 10,
                     text = c("Table 1. Sites", "Site", "Age", "Depth", "West", "12", "60"))
  rows <- .mark_nonprose(reorder_page_columns(grid, 600, 800, TRUE))
  stopifnot(identical(vapply(rows, function(a) a$omit, logical(1)), c(FALSE, TRUE, TRUE)))
  old <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
    get(".Random.seed", envir = .GlobalEnv)
  stopifnot(identical(.plan(result$tokens), .plan(result$tokens)),
            identical(old, get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)))
  x <- as.integer(c(integer(12000), rep(500L, 24000L), integer(12000)))
  stopifnot(length(.trim_pcm(x)) == 27840L,
            inherits(try(.trim_pcm(integer(24000L)), silent = TRUE), "try-error"),
            inherits(try(.engine_config("edge", "", FALSE, "."), silent = TRUE), "try-error"))
  tmp <- tempfile(fileext = ".wav")
  on.exit(unlink(tmp))
  .write_wav(x, tmp)
  stopifnot(identical(.read_speech(tmp), x))
  message("All local regression tests passed.")
  invisible(TRUE)
}

.paper_cli <- function(args) {
  if ("--help" %in% args || "-h" %in% args) {
    cat(paste(c(
      "Rscript paper_to_speech.R [paper.pdf] [options]",
      "  --dry-run              Write the transcript and media report only",
      "  --self-test            Run local regression tests only",
      "  --out=DIR              Use a separate output folder for each paper",
      "  --engine=piper         Default local neural voice, requires --model=FILE",
      "  --engine=flite         Local FFmpeg Flite English voice, no model file",
      "  --engine=edge          Microsoft speech, also requires --allow-online",
      "  --model=FILE           Local Piper .onnx file, or set PIPER_MODEL",
      "  --voice=NAME           Edge voice, default en-US-AriaNeural",
      "  --resume               Retain and reuse validated speech chunks locally",
      "  --backend=auto         auto, pdftools or poppler",
      "  --regions=FILE         CSV exclusions in PDF points, origin at top left",
      "                         page,xmin,ymin,xmax,ymax (page numbers start at 1)",
      "  --single-column        Disable column detection",
      "  --keep-tables          Disable automatic table/plot line exclusions",
      "  --keep-references      Include references",
      "  --keep-citations       Leave all inline citations in place",
      "  --keep-numeric         Preserve bracketed numbers and intervals",
      "  --skip-captions        Record captions only in the report",
      "  --no-title             Do not add the PDF metadata title",
      "  --no-rasters           Render pages without extracting embedded images",
      "  --seed=2026            Reproducible rate, pitch and pause variation",
      "  --dpi=150              Media render resolution",
      "  --bitrate=96k          Final mono MP3 bitrate"
    ), collapse = "\n"), "\n")
    return(invisible(NULL))
  }
  if ("--self-test" %in% args) return(paper_self_test())
  flags <- c("--dry-run" = "dry_run", "--allow-online" = "allow_online",
             "--resume" = "resume", "--single-column" = "enable_column_detection",
             "--keep-tables" = "skip_tables", "--keep-references" = "skip_references_section",
             "--keep-citations" = "strip_inline_citations", "--keep-numeric" = "numeric_citations",
             "--skip-captions" = "read_figure_table_captions", "--no-title" = "read_pdf_title_as_intro",
             "--no-rasters" = "extract_rasters")
  keys <- c(out = "out_dir", model = "model", engine = "engine", voice = "voice",
            backend = "backend", regions = "regions", seed = "seed",
            dpi = "media_render_dpi", bitrate = "bitrate")
  config <- list()
  for (arg in args) {
    if (arg %in% names(flags)) {
      config[[flags[[arg]]]] <- arg %in% c("--dry-run", "--allow-online", "--resume")
    } else if (startsWith(arg, "--")) {
      key <- sub("=.*$", "", substring(arg, 3L))
      if (!key %in% names(keys) || !grepl("^[^=]+=.+$", arg))
        stop("Unrecognized option. Run with --help for usage.")
      value <- sub("^[^=]+=", "", arg)
      if (key %in% c("seed", "dpi")) value <- suppressWarnings(as.numeric(value))
      config[[keys[[key]]]] <- value
    } else {
      if (!is.null(config$pdf_path)) stop("Supply one input PDF per invocation.")
      config$pdf_path <- arg
    }
  }
  invisible(do.call(paper_to_speech, config))
}

# For B boxes and L rows per page, ordering uses O(B log B + L log L)
# sorting plus a fixed grid of O(B) gutter scans. Text and page data for the
# paper remain in memory. Audio work is linear in total PCM samples. Peak
# audio memory scales with the longest chunk plus the manifest, not the paper's
# duration. Temporary WAV storage scales with duration, as does optional caching.
# Ambiguous word breaks, tables, inline citations and scientific notation require
# human review. The local engines use speed changes. Only Edge supports pitch.
if (!interactive() && sys.nframe() == 0L) .paper_cli(commandArgs(trailingOnly = TRUE))
