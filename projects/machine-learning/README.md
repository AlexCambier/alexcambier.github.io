# Machine Learning: The Return at the Yeti

Yeti Travel, the agency in this course case, organises school trips and is losing repeat clients. The project finds
which schools are likely not to come back, and what sets them apart.

Group project for the Machine Learning course at Politecnico di Milano, by Alexandre Benjamin Cambier,
Simone Cobuccio, Giancarlo Ferrara and Davide Tissino. This is a revised version.

**[Slides](slides.pdf) · [Notebook](notebook.ipynb)**

## Results

| Model | ROC-AUC, random split | ROC-AUC, twins together | F1, twins together |
| --- | --- | --- | --- |
| Always "retained" | 0.500 | 0.500 | 0.755 |
| Logistic regression | 0.819 | 0.789 | 0.784 |
| Gradient boosting | 0.868 | 0.812 | 0.790 |
| **Random forest** | 0.940 | **0.822** | **0.797** |

ROC-AUC says how well a model ranks the schools: 0.5 is chance, 1 is perfect. Each score is the average of 25 tests
on trips the model has never seen.

- **The model is useful as a ranking.** Among the riskiest fifth of the trips, about 79% really left, against 39%
  overall.
- **Groups that mix several school grades are the most at risk.** 32% of them come back, against 80% of the groups
  with a single grade.
- **Small groups come next.** The smallest quarter comes back 39% of the time, the largest 81%.

## Why the first score was too good

The first version reported 0.92. Most trips have a near-twin in the data: the same profile, slightly different
numbers, and almost always the same outcome. A random split puts one twin in training and the other in the test, so
the model can remember the answer. Keeping the twins on the same side gives the honest score.

## Method

1. Join sales, finance and CRM data on the number hidden in their three ID formats.
2. Clean the data and build new features, such as lead times and the mix of grades.
3. Group the near-twins, so that they never sit on both sides of a test.
4. Compare the models, then measure what the best one relies on.

## Limits

- One agency and one season: the model still has to be checked on a later year.
- The mixed-grade signal was found while exploring this same data.
- The results show patterns, not causes.

## Running it

The course data is not included, so the notebook can be read with all its results but not run again. It was made with
pandas 2.3.3 and scikit-learn 1.6.1.
