# Paper to Speech

Turn a published paper (PDF) into a narrated MP3. Built for academic papers:
it reconstructs two-column reading order, removes running headers, footers and
page numbers, repairs hyphenated line breaks, reads scientific notation aloud,
and produces a Markdown report of table and figure captions with page images.

Speech can be generated **entirely offline** (Piper or Flite). Microsoft Edge
voices are optional and require explicit consent on every run.

Works with text-based English PDFs. There is no OCR.

## What it produces

Files are written to the output folder (the current folder by default).

| Output | Contents |
|---|---|
| `narration.txt` | The exact text to be narrated |
| `paper_media.md` | Captions by page, full-page images, any extracted embedded images, and automatically excluded lines |
| `paper_media_images/` | Images referenced by the report (created when captions are found) |
| `paper_reading.mp3` | The narration (not written on a dry run) |
| `.paper_audio_cache/` | Reusable speech clips (only with `--resume`) |

An existing MP3 is replaced only after the new one passes verification.
The transcript, report and images are rewritten on each run, even if audio
synthesis later fails.

**Privacy:** these outputs contain copies of manuscript material. Use a
separate, private output folder for each paper. Only the `edge` engine sends
text off your machine (to Microsoft).

## Requirements

- **R** (>= 4.1)
- **PDF reading:** the R package `pdftools`, or Poppler's `pdftotext`
  (plus `pdftocairo` for page images)
- **Optional:** Poppler's `pdfimages`, to extract embedded images
- **For audio:** FFmpeg with `libmp3lame` and `loudnorm`, plus one engine:

| Engine | Needs | Runs |
|---|---|---|
| `piper` (default) | Piper executable, a local English `.onnx` model and its `.onnx.json` file | Offline |
| `flite` | An FFmpeg build with the `flite` filter | Offline |
| `edge` | [edge-tts](https://github.com/rany2/edge-tts) (`pip install edge-tts`) and `--allow-online` | Online |

The script downloads no models.

### Installing the PDF tools

```r
install.packages("pdftools")
```

| Platform | System packages |
|---|---|
| Ubuntu/Debian | `sudo apt-get install libpoppler-cpp-dev poppler-utils` |
| macOS (Homebrew) | `brew install poppler` |
| Windows | The `pdftools` binary package includes its Poppler library; command-line tools are installed separately |

### Locating executables

Programs are searched for on `PATH` and in common locations. To point to a
specific one, set `FFMPEG_BIN`, `PIPER_BIN`, `EDGE_TTS_BIN`, `PDFTOTEXT_BIN`,
`PDFTOCAIRO_BIN` or `PDFIMAGES_BIN`.

## Usage

```bash
git clone https://github.com/<your-username>/paper-to-speech.git
cd paper-to-speech
```

### Command line

```bash
# Run the built-in regression tests (no PDF or speech engine needed)
Rscript paper_to_speech.R --self-test

# Preview the transcript and media report
Rscript paper_to_speech.R paper.pdf --dry-run

# Offline neural voice
Rscript paper_to_speech.R paper.pdf --model=en_US-lessac-medium.onnx --resume

# Offline, no model file
Rscript paper_to_speech.R paper.pdf --engine=flite

# Microsoft online voices
Rscript paper_to_speech.R paper.pdf --engine=edge --allow-online
```

The default engine is Piper, so an audio run needs `--model` or the
`PIPER_MODEL` environment variable.

### From R or RStudio

```r
source("paper_to_speech.R")
paper_to_speech("paper.pdf", dry_run = TRUE)
paper_to_speech("paper.pdf", model = "en_US-lessac-medium.onnx", resume = TRUE)
```

## Options

No need to edit the script. Use command-line options or function arguments.

| CLI option | R argument | Default | Meaning |
|---|---|---|---|
| `paper.pdf` | `pdf_path` | `"paper.pdf"` | Input PDF |
| `--out=DIR` | `out_dir` | `"."` | Output folder |
| `--dry-run` | `dry_run` | off | Transcript and media report only |
| `--engine=NAME` | `engine` | `piper` | `piper`, `flite` or `edge` |
| `--model=FILE` | `model` | `PIPER_MODEL` | Piper model |
| `--voice=NAME` | `voice` | `en-US-AriaNeural` | Edge voice only |
| `--allow-online` | `allow_online` | off | Consent to send text to Microsoft |
| `--resume` | `resume` | off | Cache and reuse validated speech clips |
| `--backend=NAME` | `backend` | `auto` | `auto`, `pdftools` or `poppler` |
| `--regions=FILE` | `regions` | none | Page areas to exclude (see below) |
| `--single-column` | `enable_column_detection = FALSE` | detection on | Disable column detection |
| `--keep-tables` | `skip_tables = FALSE` | exclusion on | Keep suspected table rows and plot labels |
| `--keep-references` | `skip_references_section = FALSE` | skipped | Narrate references |
| `--keep-citations` | `strip_inline_citations = FALSE` | stripped | Keep inline citations |
| `--keep-numeric` | `numeric_citations = FALSE` | stripped | Keep bracketed numbers |
| `--skip-captions` | `read_figure_table_captions = FALSE` | read | Put captions in the report only |
| `--no-title` | `read_pdf_title_as_intro = FALSE` | added | Don't add the PDF metadata title |
| `--no-rasters` | `extract_rasters = FALSE` | extracted | Skip embedded image extraction |
| `--seed=N` | `seed` | `2026` | Seed for reproducible pacing variation |
| `--dpi=N` | `media_render_dpi` | `150` | Page image resolution (36–600) |
| `--bitrate=RATE` | `bitrate` | `96k` | MP3 bitrate (`48k` to `160k`, standard steps) |

Run with `--help` for the built-in summary.

### Excluding page regions

For complex pages, supply a CSV (or, from R, a data frame). Coordinates are
PDF points measured from the top left. Text whose centre falls inside a
rectangle is excluded.

```csv
page,xmin,ymin,xmax,ymax
3,50,80,560,320
```

## How it works

1. **Extract** word positions using `pdftools` or Poppler.
2. **Order** the text, reading two columns in turn while keeping full-width
   titles and headings in place.
3. **Clean** repeated margin lines and page numbers, hyphenation, ligatures,
   citations, units, chemical formulas and math symbols.
4. **Filter** likely table rows and plot labels. Excluded lines are listed in
   the report for review.
5. **Structure** headings and captions. Narration stops at the references and
   resumes at an appendix or supplementary section.
6. **Report** each captioned page with a full-page image. Embedded images are
   listed by page and are not matched to individual captions.
7. **Narrate** in chunks, split at sentences, then clauses, then spaces if
   needed, with varied pauses and speaking rate. Pitch variation applies to
   Edge only.
8. **Verify** each speech clip (with one retry), then join, loudness-normalize
   and check the final MP3.

## Known limitations

- Check `narration.txt` before relying on the audio. Layouts, equations, dates
  and citations can be misread.
- Column, heading, table and plot-label detection are heuristics.
- Table bodies and figures are not meant to be narrated, but some text from
  them may slip through.
- Captions must begin with `Figure`, `Fig.` or `Table`. Labels such as
  `Table A1` are missed, and `Figure 2.1` is read as Figure 2.
- A caption spanning several sentences or capitalized lines may be cut short,
  with the rest narrated as body text.
- Some citations remain, including those attached directly to a word
  (`results[12]`) or beginning with words such as "see".
- Scanned pages need OCR first.

## License

MIT — see [LICENSE](LICENSE).
