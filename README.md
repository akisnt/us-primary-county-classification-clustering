# Classification and Clustering of U.S. Counties: 2016 Republican Primary

An end-to-end statistical analysis in **R** of how the geographic, demographic and economic profile of a U.S. county relates to the 2016 Republican presidential primary result.

The project has two parts:

1. **Supervised learning** — predict whether Donald Trump won more than 50% of the Republican primary vote in a county (logistic regression with LASSO variable selection, Naïve Bayes, decision tree).
2. **Unsupervised learning** — group the counties into demographic clusters with k-means and describe each cluster using economic indicators.

This is the 2nd project for the course *Statistics for Business Analytics II* (MSc in Business Analytics, Athens University of Economics and Business). The full report is in [`report/Project_II_Report.pdf`](report/Project_II_Report.pdf).

## Key results

| | |
|---|---|
| Final dataset | 2,786 counties, 56 variables (44 states) |
| Target | `trump_majority`: 1 if Trump's share of the Republican vote in the county was above 50% |
| Class balance | 63% No (1,766) / 37% Yes (1,020) |
| Train / test split | 70 / 30, stratified (1,951 / 835 counties) |
| Best classifier | LASSO-selected logistic regression |
| Clusters | 5 demographic groups, average silhouette width 0.30 |

### Classification — test-set performance

| Model | Accuracy | Sensitivity | Specificity | AUC |
|---|---|---|---|---|
| **Logistic regression (LASSO, 17 variables)** | 0.711 | 0.422 | 0.879 | **0.761** |
| Naïve Bayes | 0.684 | 0.382 | 0.858 | 0.704 |
| Decision tree (cp = 0.017) | **0.717** | **0.477** | 0.856 | 0.719 |

The logistic regression also had the best cross-validated AUC on the training set (0.786 with 5-fold CV). It is chosen as the final model because of its higher AUC, its interpretability, and the tendency of trees to overfit. Naïve Bayes performs worst, which is consistent with its independence assumption being strongly violated by the many correlated predictors.

All three models predict the "No" class better than the "Yes" class, which reflects the mild class imbalance.

**What drives the predictions**

- **Region** is the strongest signal. Roughly 75% of Northeastern counties gave Trump a majority of the Republican vote, against about 10% in the Southwest.
- Counties with a larger share of **foreign-born, Hispanic or Asian residents** and **denser, more urban** counties were less likely to give Trump a majority.
- Counties with a **higher share of residents aged 65 or over** were more likely to.
- The decision tree's most important variables were region, the share of foreign-born residents (`POP645213`) and the Asian share (`RHI425214`).

### Clustering — five types of U.S. county

K-means (k = 5, 25 random starts, standardised variables) on 15 demographic variables. Cluster names are descriptive labels based on the cluster profiles.

| Cluster | Demographic profile | Most represented states | Economic profile |
|---|---|---|---|
| 1 — African American South | ~40% Black population, lowest bachelor's-degree share, shrinking population | GA, MS, LA | Poor: lowest median household income ($36k), poverty rate ~24% |
| 2 — Educated and affluent | Highest bachelor's share (~32%), growing population | TX, VA, OK | Best off: per capita income ~$29k, poverty ~13.5%, highest density |
| 3 — Hispanic Southwest | ~49% Hispanic, young population, most foreign-born and non-English speakers | TX, CA, NM | Moderate income, high business activity, large households |
| 4 — Rural White | ~89% non-Hispanic white, oldest population, slow depopulation | KY, MO, TX | Stable: poverty ~15%, highest homeownership (75%) |
| 5 — Native American | ~59% American Indian / Alaska Native, very young | AK, SD, MT, ND | Poorest: per capita income ~$19k, poverty ~28%, very low density, huge land area |

Removing three uninformative variables (`SEX255214`, `RHI525214`, `POP715213`) raised the average silhouette width from 0.28 (k = 4) to 0.30 (k = 5). Model-based clustering (`mclust`) and hierarchical clustering with Ward linkage and Mahalanobis distance were also tried and discarded: the latter was dominated by outliers, with one cluster holding 3,137 of the counties.

## Data

The data comes from the public Kaggle dataset [2016 US Election](https://www.kaggle.com/benhamner/2016-us-election) (primary results plus U.S. Census county facts), supplied for the course as a single Excel workbook with three sheets (`data/raw/county_facts_and_votes_2016.xlsx`):

| Sheet | Content |
|---|---|
| `county_facts` | 3,195 geographic units × 51 socioeconomic and demographic variables (age, race, education, income, poverty, housing, business activity...) |
| `votes` | 24,611 rows of 2016 primary results per area and candidate |
| `dictionary` | Description of each `county_facts` variable |

The two sheets are linked by the **FIPS county code**. Town-to-county tables used during preprocessing are in `data/crosswalks/`.

## Methodology

**1. Data preprocessing** (the most delicate part of the project)

The vote and county tables do not use the same geographic units everywhere, so they were reconciled state by state:

| State | Problem in the votes data | Fix |
|---|---|---|
| NH | Missing FIPS codes (9 duplicates) | Filled from `county_facts` by county name |
| CT, MA, RI, VT | Results reported per town | Mapped towns to counties with external lookup tables; recalculated Trump votes and the Republican vote fraction at county level |
| IL | Chicago and Cook suburbs reported separately | Combined into Cook County (FIPS 17031) |
| WY | Counties reported in pairs (e.g. "Albany-Natrona") | Split the pair, both counties get the pair's share |
| AK, KS | State House / Congressional districts, not comparable to counties | Excluded (under 2% of counties) |

An inner join on FIPS leaves 2,786 counties. The 223 counties dropped by the join are mostly in states with no county-level Republican primary data in the file (CO, ME, ND, MN) plus Hawaii.

**2. Exploratory analysis** — descriptive statistics and density plots, Lilliefors normality tests (all rejected), Spearman correlations (about 60 variable pairs above 0.9), boxplots of every predictor against the target, and a regional breakdown. A five-level `region` variable replaces the 44-level state variable to avoid 43 dummy variables.

**3. Classification**

- Stratified 70/30 split with `caret`, seed 42. Scaling uses training-set statistics only.
- Multicollinearity removal: 14 variables with adjusted GVIF above 3.16 were removed one by one.
- LASSO (`glmnet`, 10-fold CV, `lambda.1se`) in two versions, one tuned on misclassification error (26 variables) and one on AUC (17 variables). The AUC version is slightly better (accuracy 71.1% vs 70.4%) and more parsimonious.
- Models compared with 5-fold CV (AUC, sensitivity, specificity) and on the held-out test set.
- The final logistic regression is refit on unscaled data so coefficients and odds ratios can be interpreted.

**4. Clustering** — demographic variables standardised, highly correlated count variables dropped, number of clusters chosen with silhouette and elbow plots, clusters then described with the economic variables.

## Limitations

- Wyoming's county pairs share one vote fraction, so the individual counties are not observed separately.
- Alaska and Kansas are excluded because their results cannot be matched to counties.
- The outcome is the share of the **Republican primary** vote only, not the general election.
- Sensitivity is low (about 0.42 on the test set): the models are better at ruling out Trump-majority counties than at finding them.
- The `county_facts` variables come from different years (roughly 2007–2014), not all contemporary with the primary.

## Repository structure

```
.
├── code/
│   └── us_primary_county_analysis.R     # full analysis, from cleaning to clustering
├── data/
│   ├── raw/
│   │   └── county_facts_and_votes_2016.xlsx
│   └── crosswalks/
│       ├── ct-town-county-fips-list.csv
│       └── list-cities-massachusetts-178j.csv
└── report/
    └── Project_II_Report.pdf            # full report with tables and figures
```

## How to run

1. Install [R](https://cran.r-project.org/) and optionally RStudio.
2. Clone or download this repository.
3. Set the working directory to the **repository root** (in RStudio: *Session → Set Working Directory → Choose Directory*). All file paths in the script are relative to it.
4. Run `code/us_primary_county_analysis.R`. The script installs missing packages with `install.packages()`.

Main packages: `readxl`, `psych`, `nortest`, `corrplot`, `caret`, `car`, `glmnet`, `MLeval`, `pROC`, `e1071`, `naivebayes`, `rpart`, `rpart.plot`, `cluster`, `mclust`.

Random seeds are fixed (`set.seed(42)`), so splits and clusters are reproducible.

## Sources

- Primary results and county socioeconomic data (U.S. Census): Kaggle, [2016 US Election](https://www.kaggle.com/benhamner/2016-us-election), by Ben Hamner. Provided for the course as an Excel workbook.
- Connecticut and Massachusetts town-to-county tables (Massachusetts list derived from Wikipedia's *List of cities in Massachusetts*), Rhode Island towns from [LocalWiki](https://localwiki.org/ri/Cities_&_Towns), Vermont towns from [healthvermont.gov](https://www.healthvermont.gov/sites/default/files/documents/pdf/Towns%20by%20geographic%20area_COUNTY_DO_HSA.pdf).
- Kuhn, M. (2008). *Building Predictive Models in R Using the caret Package.* Journal of Statistical Software, 28.

## Author

Apostolos Georgios Ntouros — [GitHub: akisnt](https://github.com/akisnt)
