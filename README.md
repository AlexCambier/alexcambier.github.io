# Alexandre Benjamin Cambier: portfolio

Source of **[alexcambier.github.io](https://alexcambier.github.io)**. A static site: one page, no build step, published by GitHub Pages from `main`.

## Structure

```text
index.html                          the whole site: content, styles and scripts
assets/
├── profile/                        portrait
└── projects/
    ├── bloomberg-data-pipeline/    demo video
    ├── cloud-technologies/         slides
    ├── fundamentals-of-statistics/ slides, R code
    ├── itadatahack-2025/           slides, Python code
    ├── mobile-technologies/        demo video
    └── non-relational-databases/   report
```

Every project folder uses the same names:

| Name | Content |
| --- | --- |
| `slides.pdf`, `report.pdf` | the original document |
| `slides/`, `pages/` | one image per page, shown by the viewer on the site |
| `slides/thumbnails/` | the small previews under each slide |
| `code/` | the scripts |
| `demo.mp4` | the video |

The thesis has its own repository: [seriea-agentic-search](https://github.com/AlexCambier/seriea-agentic-search).

## Run it locally

```bash
python3 -m http.server 8000
```

Then open <http://localhost:8000>.
