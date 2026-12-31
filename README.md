[![License: CC BY 4.0](https://img.shields.io/badge/License-CC_BY_4.0-lightgrey.svg)](https://creativecommons.org/licenses/by/4.0/)

# Applied Economics: course website

Source of the course website, built as a [Quarto](https://quarto.org/) book and served by GitHub Pages from the `docs/` folder.

## Layout

- `_quarto.yml`: site configuration and chapter order
- `index.qmd`: landing page
- `chapters/`: one `.qmd` page per session (numbered 01–09, matching the slide folders)
- `slides/`, `code/`, `data/`: files the pages link to
- `docs/`: the rendered site (generated, do not edit by hand)

### `slides/` vs `docs/slides/`

There are two slides folders. Only edit the top-level `slides/` folder:

- `slides/` holds the originals: the LaTeX `.tex` sources, the compiled PDFs and LaTeX's auxiliary files, plus the older `AE_weekXX_*` decks.
- `docs/slides/` is a copy that `quarto render` makes. It holds only the session PDFs the website links to, and is overwritten on every render.

After you recompile a deck in `slides/`, the website keeps showing the old PDF until you render again and push `docs/`.

## Update the site

1. Edit the `.qmd` files in `chapters/`, or add files to `slides/`, `code/` or `data/`.
2. Render: `quarto render` (or `quarto preview` to check it in the browser first).
3. Commit everything, including `docs/`, and push.

Quarto ships with RStudio. If `quarto` is not found in a terminal, use the Terminal tab inside RStudio or run
`"C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe" render`.
