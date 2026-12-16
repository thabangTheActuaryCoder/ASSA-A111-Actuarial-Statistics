<p align="center">
  <img alt="Khalanga — The Actuary Coder Crest" src="./style/logos/khalanga-crest.png" width="190" />
</p>

<h1 align="center">ASSA Subject A111 — Actuarial Statistics</h1>

<p align="center">
  <strong>Khalanga — The Actuary Coder</strong> · Complete Foundation Technical Study Notes, Formal Proofs, Visual Diagrams, R Paper B Reference, Python Labs &amp; Beamer Slides · <strong>Actuarial Society of South Africa (ASSA)</strong>
</p>

<p align="center">
  <a href="https://thabangtheactuarycoder.github.io/ASSA-A111-Actuarial-Statistics/"><img src="https://img.shields.io/badge/Course%20Notes%20%26%20Slides-Read%20Online-C31330?style=flat-square" alt="Read Online" /></a>
  <img src="https://img.shields.io/badge/ASSA%20Syllabus-2027%20A111%20(CS1A%20%2B%20CS1B)-4E5A7A?style=flat-square" alt="ASSA 2027 Syllabus" />
  <img src="https://img.shields.io/badge/Stack-Quarto%20%7C%20LaTeX%20%7C%20R%20%7C%20Python-1B7A78?style=flat-square" alt="Stack" />
  <a href="./LICENSE"><img src="https://img.shields.io/badge/License-MIT-C98A2B?style=flat-square" alt="MIT License" /></a>
</p>

<p align="center">
  <em>&ldquo;All models are wrong, but some are useful.&rdquo;</em> &mdash; George E. P. Box
</p>

---

Complete Quarto Book and LaTeX Beamer lecture slide suite for **ASSA Subject A111 — Actuarial Statistics**, aligned 100% to the **2027 ASSA Syllabus** (Paper A / CS1A, 3h 20m online + Paper B / CS1B, 1h 50m R-based data analysis), the **2019 ActEd CS1 CMP (Chapters 1–15 & Assignments X1–X4)**, **CS1 R Summary Sheets**, and **2023–2025 CS1A/CS1B Examinations**.

- **Interactive Study Notes (GitHub Pages):** https://thabangtheactuarycoder.github.io/ASSA-A111-Actuarial-Statistics/
- **Compiled Lecture Slides (PDF):** [`pdf/`](./pdf/)
- **LaTeX Slide Sources:** [`slides/`](./slides/)
- **Quarto Book Sources:** [`notes/`](./notes/)

## ASSA A111 Syllabus Alignment & 2019 CS1 CMP Crosswalk

| Deck | Part | 2027 ASSA Syllabus | 2019 CS1 CMP | Chapter | Slides PDF |
| :--- | :--- | :--- | :--- | :--- | :---: |
| `L01_Data_Analysis_EDA` | Part I: Data Analysis (10%) | 1.1 – 1.2 | Ch. 10 | Data Analysis & Exploratory Visualisation | [PDF](./pdf/L01_Data_Analysis_EDA.pdf) |
| `L02_Univariate_Distributions` | Part II: Random Variables & Distributions (20%) | 2.1 | Ch. 1 | Univariate Distributions & Simulation | [PDF](./pdf/L02_Univariate_Distributions.pdf) |
| `L03_Joint_Distributions_Expectations` | Part II: Random Variables & Distributions (20%) | 2.2 – 2.4 | Ch. 2, 3, 4 | Joint Distributions, Conditional Expectations & Generating Functions | [PDF](./pdf/L03_Joint_Distributions_Expectations.pdf) |
| `L04_CLT_Sampling_Distributions` | Part II: Random Variables & Distributions (20%) | 2.5 – 2.6 | Ch. 5, 6 | Central Limit Theorem & Sampling Distributions | [PDF](./pdf/L04_CLT_Sampling_Distributions.pdf) |
| `L05_Estimation_MLE_Bootstrap` | Part III: Statistical Inference (25%) | 3.1 | Ch. 7 | Point Estimation, MLE & Bootstrap | [PDF](./pdf/L05_Estimation_MLE_Bootstrap.pdf) |
| `L06_CI_Hypothesis_Testing` | Part III: Statistical Inference (25%) | 3.2 – 3.3 | Ch. 8, 9 | Confidence Intervals, Hypothesis Testing & Goodness of Fit | [PDF](./pdf/L06_CI_Hypothesis_Testing.pdf) |
| `L07_Linear_Regression` | Part IV: Regression Theory & Applications (30%) | 4.1 | Ch. 11, 11b | Simple & Multiple Linear Regression | [PDF](./pdf/L07_Linear_Regression.pdf) |
| `L08_Generalised_Linear_Models` | Part IV: Regression Theory & Applications (30%) | 4.2 | Ch. 12 | Generalised Linear Models (GLMs) | [PDF](./pdf/L08_Generalised_Linear_Models.pdf) |
| `L09_Bayesian_Credibility` | Part V: Bayesian Statistics & Credibility (15%) | 5.1 | Ch. 13, 14, 15 | Bayesian Inference & Credibility Theory | [PDF](./pdf/L09_Bayesian_Credibility.pdf) |
| `L10_Past_Papers_Paper_B` | Part VI: Past-Paper & Exam Mastery | All (CS1A + CS1B) | Ch. 1–15 & X1–X4 | Past-Paper Patterns, MCQ Traps & Paper B (R Lab) | [PDF](./pdf/L10_Past_Papers_Paper_B.pdf) |

## Building Locally

```bash
# Rebuild all LaTeX Beamer slide PDFs
make -B all

# Render Quarto Book (with Python 3.14 + Jupyter/Matplotlib)
cd notes && QUARTO_PYTHON=/opt/homebrew/bin/python3.14 quarto render
```

## License

Released under the [MIT License](./LICENSE) © 2026–2027 Thabang Bongani Junior Baloyi (*Khalanga — The Actuary Coder*).
