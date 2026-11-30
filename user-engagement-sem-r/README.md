# Does AI personalization drive engagement in a recipe app?

A structural equation modeling (SEM) project on simulated survey data. It tests whether the perceived quality of an app's AI recommendations raises user engagement, and whether perceived usefulness explains how.

> \\\*\\\*Data note.\\\*\\\* The 200 survey responses are simulated with ChatGPT. This project demonstrates an analysis workflow and does not provide evidence about real users.

Course project for Advanced Statistics, MSc in Management, UPF Barcelona School of Management. Completed as a team of two.
**My contribution:** survey design, model setup and R analysis.

## The business question

A video-first recipe app offers AI-personalized recommendations, short tutorials, an instant recipe generator and a co-cooking mode. If the product team invests in better personalization, will people use the app more often, for longer, and keep using it?

## Headline findings (simulated data)

|Finding|Evidence|
|-|-|
|Better AI personalization is strongly linked to perceived usefulness|Standardized path 0.65|
|Perceived usefulness is strongly linked to engagement|Standardized path 0.57|
|After controlling for cooking skill, AI quality has no significant direct effect on engagement|Standardized path 0.10, p about 0.15|
|The effect of AI quality on engagement runs through perceived usefulness|Indirect effect about 0.27 (full mediation pattern)|
|Cooking skill predicts engagement on its own|Standardized path 0.34, p < 0.001|
|Content quality feeds usefulness but not engagement directly|CQ to PU 0.50, CQ to ENG 0.04 (not significant)|
|AI quality and content quality are distinct drivers|Latent correlation about 0.10|

Model fit for the Model 2 (core model plus cooking skill): chi-square 53.6 on 40 degrees of freedom (p=0.073), CFI 0.996, RMSEA 0.041, SRMR 0.085.

## What this would mean for a product team (if real data showed the same pattern)

1. **Measure usefulness, not only accuracy.** If personalization works through perceived usefulness, track whether users feel the app saves time and makes decisions easier (for example, a short in-app survey or time to decide what to cook), alongside offline recommendation metrics.
2. **Segment by skill.** Experienced cooks engage more regardless of the AI. Novice users are where personalization has to earn its keep, so onboarding and recommendation tuning can be tested separately for each group.
3. **Treat content and AI as separate levers.** They are nearly uncorrelated and both lift usefulness.
4. **Validate with behavioural data.** The next step would be an A/B test or analysis of real session logs and retention.

## Approach

1. **Data checks.** Completeness, ranges, distributions, correlations, reliability (Cronbach's alpha).
2. **Measurement model (CFA).** Four latent constructs, fit indices, loadings, AVE, composite reliability, discriminant validity.
3. **Mediation model (SEM).** Bootstrap inference (5,000 draws) for the indirect effect. Three models compared: core hypotheses, core plus cooking skill (preferred), and an extension with content quality.
4. **Model refinement review.** Appendix A runs a modification index check and shows why the suggested change is a specification fix and not new evidence.
5. **Limitations.** Simulated data with unrealistically clean measurement, cross-sectional design, ordinal items treated as continuous.

Full analysis with code and commentary: [analysis.md](analysis.md) (knitted from [analysis.Rmd](analysis.Rmd)).

## Data

`data/survey\\\_responses.csv`: 200 rows, 14 survey items, all on a 7-point scale.

|Construct|Items|Meaning|
|-|-|-|
|AIQ, AI personalization quality|AIQ1, AIQ2, AIQ3|Recommendations match preferences, suit dietary needs, improve over time|
|CQ, content quality|CQ1, CQ2, CQ3|Videos are clear, visuals attractive, instructions well structured|
|PU, perceived usefulness|PU1, PU2, PU3|Easier to decide what to cook, saves time, improves cooking experience|
|CS, cooking skills|CS|Self-rated cooking ability|
|ENG, engagement|FREQ, TIME, INTENT1, INTENT2|Usage frequency, time spent, intention to continue, intention to use regularly|

AIQ, CQ, PU, INTENT1 and INTENT2 are agreement ratings (1 = strongly disagree, 7 = strongly agree). FREQ runs from 1 (never) to 7 (daily or almost daily). TIME runs from 1 (under 5 minutes) to 7 (over an hour). CS runs from 1 (very poor) to 7 (very skilled).

**How the data was generated.** ChatGPT was given this prompt: "Generate 200 synthetic survey responses representing users of an AI-powered Recipe App. Respondents should represent frequent home cooks and users of digital platforms for meal planning and recipe discovery. Ensure realistic variability across responses and avoid extreme uniformity. All attitude items should as per provided and rated on 7-scale rating." The items and scales were supplied with it. No relationships between constructs were specified, so the correlation structure reflects the generator's own assumptions.

## How to reproduce

1. Install R (4.1 or later) and RStudio.
2. Install packages: `install.packages(c("lavaan", "psych", "ggplot2", "tidyr", "semPlot", "knitr", "rmarkdown"))`
3. Open `analysis.Rmd` and click Knit. The default output is `analysis.md` with figures in `figures/`. Lower `n\\\_boot` near the top to 500 for a quick run.

## Repository structure

```
.
├── README.md
├── analysis.Rmd           # full analysis, code and commentary
├── analysis.md            # knitted output (created when you knit)
├── data/
│   └── survey\\\_responses.csv
└── figures/               # created when you knit
```

## Tools

R, lavaan (CFA and SEM with bootstrap), psych, ggplot2, tidyr, semPlot.

