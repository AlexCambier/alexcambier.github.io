# ITADATAhack 2025

HDFS stores large files across many machines, and every operation leaves a trace: a row of numbers. The challenge was
to read those numbers and tell whether something had gone wrong, and what. Our team of three finished 6th out of 15 in
this national competition.

**[Slides](slides.pdf) · [Task 1](task-1.py) · [Task 2](task-2.py)**

| | Task 1 | Task 2 |
| --- | --- | --- |
| Question | What kind of problem is it? | Which exact fault is it? |
| Answers | 5 categories | 15 types |
| Training data | 119,860 traces | 140,824 traces |
| Model | Random Forest | Five LightGBM models, averaged |

The [website](https://alexcambier.github.io) walks through both tasks step by step. The competition data is not included.
