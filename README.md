# Portfolio

The personal site of Alexandre Benjamin Cambier: AI and data science projects, experience and education.

**[Visit alexcambier.github.io](https://alexcambier.github.io)**

<a href="https://alexcambier.github.io"><img src="assets/preview.jpg" alt="The top of the home page: name, field and current role" width="480"></a>

## Projects

| Project | What it is about | Files |
| --- | --- | --- |
| **Keeping LLMs Current** | Master's thesis: seven ways to help a language model answer questions about today | [separate repository](https://github.com/AlexCambier/seriea-agentic-search) |
| **ITADATAhack 2025** | Two classifiers that predict the category and type of anomalies in HDFS logs, 6th out of 15 in a national hackathon | [slides](assets/projects/itadatahack-2025/slides.pdf) · [Python code](assets/projects/itadatahack-2025/code) |
| **Bloomberg Data Pipeline** | Screening instruments on Bloomberg and checking the exported data with Excel VBA | [video](assets/projects/bloomberg-data-pipeline/demo.mp4) |
| **Mobile Technologies** | Aura, an iPhone app that brings mood, sleep, activity and weather into a daily score | [video](assets/projects/mobile-technologies/demo.mp4) |
| **Machine Learning** | Which schools will stop buying trips from a travel agency, and why the first score was too good | [slides](assets/projects/machine-learning/slides.pdf) · [notebook](assets/projects/machine-learning/code/notebook.ipynb) · [results](assets/projects/machine-learning) |
| **Cloud Technologies** | A study of 100,000 particle collisions recorded at CERN | [slides](assets/projects/cloud-technologies/slides.pdf) |
| **Non-Relational Databases** | Moving the Netflix catalogue into MongoDB and exploring it with queries | [report](assets/projects/non-relational-databases/report.pdf) |
| **Fundamentals of Statistics** | Which audio features and genres go with popularity on Spotify | [slides](assets/projects/fundamentals-of-statistics/slides.pdf) · [R code](assets/projects/fundamentals-of-statistics/code) |

## Structure

```text
index.html              the content of the page
assets/
├── css/style.css       the design
├── js/
│   ├── main.js         navigation, animations and project windows
│   ├── deck.js         viewer for slides and reports
│   ├── code-viewer.js  colours for the code shown on the page
│   ├── itadatahack.js  ITADATAhack case study
│   └── app-demo.js     demo of the Mobile Technologies app
├── profile/            portrait
└── projects/           one folder per project
```

Inside each project folder, `slides.pdf` or `report.pdf` is the original document, `slides/` or `pages/` holds the
images shown on the site, `code/` the scripts and `demo.mp4` the video.

## Run it locally

Plain HTML, CSS and JavaScript, with nothing to install or build:

```bash
python3 -m http.server 8000
```

Then open <http://localhost:8000>.
