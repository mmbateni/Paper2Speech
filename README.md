# Paper to Speech

Turn a published paper (PDF) into a natural-sounding narrated audio file,
using Microsoft Edge's neural voices. Built specifically for academic
papers rather than generic PDFs: it reconstructs correct reading order for
two-column layouts, strips repeated headers/footers/page numbers, repairs
hyphenated line breaks, gives section headings a distinct delivery, and
produces a companion Markdown report of every table, figure, diagram, and
map with its caption (since those can't be meaningfully read aloud).

## What it produces

Running the script on a PDF gives you two things:

1. **`paper_reading.mp3`** — the paper narrated aloud in one neural voice,
   with human-like pacing: punctuation-tiered pauses (a comma is a short
   breath, a full stop is a longer beat, a paragraph break is longer
   still), small randomized jitter in rate/pitch per line so it doesn't
   sound metronomic, and a distinct slower/lower delivery for section
   headings.
2. **`paper_media.md`** — every detected `Figure N` / `Table N` caption,
   grouped by type, each with an extracted or rendered image so you can
   actually see the table/chart/diagram/map the audio only mentions by
   caption.

## Why not just read everything, including tables and equations?

Text extracted from a PDF has no concept of a table grid, a chart, or a
multi-line equation layout — it's just words at x/y positions. Reading
that layout naively produces garbled nonsense (table cells strung together
as a run-on sentence, equation fragments scattered out of order). Instead,
this pipeline narrates the *caption* only ("Figure 3: regional distribution
of...") and puts an actual picture of the item in `paper_media.md`.

## Requirements

- **R** (>= 4.0), with packages: `tuneR`, `seewave`, `stringr`, `pdftools`
- **[edge-tts](https://github.com/rany2/edge-tts)** (Python): `pip install edge-tts`
- **ffmpeg** on your `PATH`
- **poppler** (system library `pdftools` depends on for PDF parsing/rendering)

### Installing poppler

| Platform | Command |
|---|---|
| Ubuntu/Debian | `sudo apt-get install libpoppler-cpp-dev` |
| macOS (Homebrew) | `brew install poppler` |
| Windows | handled automatically by the `pdftools` binary package |

### Installing the R packages

```r
install.packages(c("tuneR", "seewave", "stringr", "pdftools"))
```

## Usage

```bash
# 1. Clone the repo
git clone https://github.com/<your-username>/paper-to-speech.git
cd paper-to-speech

# 2. Put your PDF in this folder (or point pdf_path at it)
cp ~/Downloads/some-paper.pdf paper.pdf

# 3. Run
Rscript paper_to_speech.R
```

Output files appear in the same folder: `paper_reading.mp3`,
`paper_media.md`, and a `paper_media_images/` folder the markdown file
references.

## Configuration

All settings are plain variables near the top of `paper_to_speech.R` —
no command-line flags, just edit and re-run.

| Variable | Default | Meaning |
|---|---|---|
| `pdf_path` | `"paper.pdf"` | Input PDF |
| `output_mp3` | `"paper_reading.mp3"` | Audio output filename |
| `reading_voice` | Aria (en-US) | Neural voice/rate/pitch for body text — run `edge-tts --list-voices` for options |
| `heading_voice` | Aria, -10% rate, -2Hz pitch | Delivery used for section headings |
| `skip_references_section` | `TRUE` | Stop narrating once References/Bibliography is reached |
| `strip_inline_citations` | `TRUE` | Drop `[12]` and `(Smith et al., 2020)` style citations from the audio |
| `read_figure_table_captions` | `TRUE` | Speak captions in the audio too (captions are always captured into the media report regardless) |
| `read_pdf_title_as_intro` | `TRUE` | Speak the PDF's metadata title first, if present |
| `enable_column_detection` | `TRUE` | Reconstruct two-column reading order (turn off for single-column PDFs if you see odd reordering) |
| `header_lines_to_check` / `footer_lines_to_check` | `3` | How many lines from the top/bottom of each page count as the "header/footer zone" |
| `header_footer_freq_threshold` | `0.4` | A line repeating on ≥ this fraction of pages is treated as boilerplate and removed |
| `media_report_md` | `"paper_media.md"` | Markdown report filename |
| `media_images_dir` | `"paper_media_images"` | Folder for extracted/rendered images |
| `media_render_dpi` | `150` | Resolution for full-page renders used as a fallback image |

## How it works (short version)

1. **Extract** — `pdftools::pdf_data()` gets word-level positions per page.
2. **Reorder** — for two-column pages, reads the full left column top to
   bottom, then the full right column, instead of interleaving both.
3. **Clean** — removes lines that repeat across pages (running headers,
   journal name, DOI, page numbers), repairs hyphenated line breaks, and
   expands common math symbols/abbreviations.
4. **Structure** — detects section headings (numbered, ALL-CAPS, or known
   names like "Discussion") and table/figure captions, and pulls the
   captions out into a separate media stream.
5. **Media report** — for each page with a caption, extracts embedded
   raster images (`pdf_images()`) and/or renders the full page to PNG
   (`pdf_convert()`) as a fallback for vector-drawn charts/diagrams.
6. **Narrate** — sentence-aware chunking (never splits mid-sentence),
   punctuation-tiered pause lengths, and small per-line jitter, fed to
   `edge-tts`, then concatenated, normalized, and exported to MP3.

## Known limitations

- Column detection is a per-page heuristic. Complex multi-panel layouts or
  heavily figure-interspersed pages may reorder imperfectly.
- Heading detection is pattern-based; unusual heading styles may be missed
  (read as body text) or an occasional short ALL-CAPS sentence may be
  mistaken for a heading.
- Table bodies, figures, and complex multi-line equations are **not**
  narrated as data — only their captions are spoken. See `paper_media.md`
  for the actual visual content.
- Caption detection looks for lines starting `Figure N` / `Fig. N` /
  `Table N`; captions using other conventions won't be picked up
  automatically.
- Citation stripping is a regex heuristic; unusual citation styles may
  partially survive.

## License

MIT — see [LICENSE](LICENSE).
