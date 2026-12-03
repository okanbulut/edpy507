# EDPY 507: Measurement Theory I

Course website for EDPY 507 at the University of Alberta, prepared by [Dr. Okan Bulut](https://www.okanbulut.com).
The site is live at <https://www.okanbulut.com/edpy507/>.

## How the site is built

The site is a [Quarto](https://quarto.org) website. Analyses in the labs run with the
[mirtverse](https://www.okanbulut.com/mirtverse/) R package.

| Path | What it holds |
|------|---------------|
| `_quarto.yml`, `theme.scss` | Site settings and the mirtverse colour theme |
| `index.qmd`, `schedule.qmd`, `getting-started.qmd`, `resources.qmd` | Main pages |
| `weeks/` | One page per lecture (weeks 1 to 10) |
| `labs/` | CTT and IRT labs |
| `data_and_codes/` | Data sets and R scripts used in the labs |
| `docs/` | Rendered site, served by GitHub Pages from the `main` branch |
| `archive/2025/` | The Winter 2025 site, kept online as it was |
| `archive/source-2025/` | Source files of the Winter 2025 site |

To rebuild the site, run `quarto render` in this folder and commit the updated `docs/` folder.
Old links (`ctt.html`, `irt.html`, `learning-r.html`) redirect to the new pages.
