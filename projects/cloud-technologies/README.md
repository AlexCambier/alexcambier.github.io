# Cloud Technologies: collisions at CERN

A study of 100,000 particle collisions that produced a pair of electrons, to separate real physical signals from
noise. The analysis runs on PySpark, in Google Colab.

Group project for the Cloud Technologies course at Politecnico di Milano, by Alexandre Benjamin Cambier,
Simone Cobuccio, Giancarlo Ferrara and Davide Tissino.

**[Slides](slides.pdf) · [Notebook](notebook.ipynb) · [Data, from CERN](https://opendata.cern.ch/record/304)**

## What we found

A real pair has one negative and one positive electron. Two electrons with the same sign are a sign of noise.

| Question | Answer |
| --- | --- |
| How much of the data is noise of this kind? | 42.9% of the pairs have the same sign |
| Which run has the most Z boson candidates, with a mass between 80 and 100 GeV? | Run 149181, with 1,981 |
| How many opposite-sign pairs fly apart in opposite directions with similar momentum? | 4.7% |
| Where is the detector cleanest? | In the centre: 68.3% of the pairs have opposite signs, against 53% to 55% elsewhere |

## Running it

The data is not copied here. Download `dielectron.csv` from CERN, put it in Google Drive, open the notebook in Colab
and set the path in the fourth code cell.
