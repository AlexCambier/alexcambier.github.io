# The website

Everything behind [alexcambier.github.io](https://alexcambier.github.io). GitHub Pages publishes this folder, and only
accepts the name `docs` for it.

| Here | What it does |
| --- | --- |
| `index.html` | The text and the order of the page |
| `styles/` | How it looks: colours, type and spacing |
| `scripts/` | What moves: project windows, slide viewer, ITADATAhack walkthrough and app demo |
| `images/` | Portrait and covers |
| `slides/` | Slides and report pages as images, so that they open quickly in the browser |
| `videos/` | The two project demos |

The original documents and the code are in [projects](../projects).

## Run it locally

There is nothing to install or build. From this folder:

```bash
python3 -m http.server 8000
```

Then open <http://localhost:8000>.
