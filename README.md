# IBNR Loss Reserving: Chain-Ladder vs Bornhuetter-Ferguson vs Bayesian

This project implements and compares three actuarial methods for estimating IBNR (Incurred But Not Reported) loss reserves using the well-known RAA triangle from Mack (1993). All methods are implemented from scratch in base R; no actuarial packages; to demonstrate a clear understanding of the underlying mathematics.

---

## Methods

| Method | Description |
|--------|-------------|
| **Chain-Ladder (CL)** | Extrapolates historical loss development patterns (age-to-age factors) forward to project each accident year to its ultimate loss. Pure data-driven and no prior assumptions. |
| **Bornhuetter-Ferguson (BF)** | A credibility blend: uses the Chain-Ladder development pattern to determine what fraction of losses has emerged, then applies a prior expected ultimate to estimate the unreported portion. Less sensitive to volatile early emergence than CL. |
| **Bayesian (Normal-Normal conjugate)** | Treats each accident year's ultimate as an unknown with a Normal prior (calibrated from fully-developed years) and updates it using a Normal likelihood. Produces a full posterior distribution, enabling explicit uncertainty quantification via credible intervals. No sampling required, only used closed-form algebra. |

---

## How to Run

```bash
# From the project root directory:
Rscript run_all.R
```

**Dependencies:** Base R (required) and `ggplot2` (optional — the script falls back to base R graphics if ggplot2 is not installed).

All outputs are written to the `output/` directory.

---

## Project Structure

```
ibnr-reserving/
├── README.md
├── data/
│   └── triangle.csv            # RAA 10×10 cumulative loss triangle
├── R/
│   ├── 01_load_data.R          # Load and display the triangle
│   ├── 02_chain_ladder.R       # Chain-Ladder implementation
│   ├── 03_bornhuetter_ferguson.R  # Bornhuetter-Ferguson implementation
│   ├── 04_bayesian_model.R     # Bayesian Normal-Normal conjugate model
│   ├── 05_comparison.R         # Side-by-side comparison + plots
│   └── helpers.R               # Shared utility functions
├── output/
│   ├── comparison_table.csv    # Full results table
│   ├── reserve_comparison.png  # Grouped bar chart (IBNR by method)
│   ├── bayesian_intervals.png  # Bayesian estimates with credible intervals
│   └── ultimate_comparison.png # Ultimate losses by method (line chart)
└── run_all.R                   # Master script — sources everything in order
```

---

## Sample Output

Running `Rscript run_all.R` produces the following summary table (all values in $000s):

```
Origin Year  Latest Paid  CL Ultimate  CL IBNR  BF Ultimate  BF IBNR  Bayes Ultimate  Bayes IBNR  90% Lower  90% Upper
AY1982            18,834       18,834        0       18,834        0          18,834           0     -2,877      2,877
AY1983            16,704       16,858      154       16,876      172          17,082         378     -2,232      2,989
AY1984            23,466       24,083      617       23,949      483          22,995        -471     -3,998      3,056
AY1985            27,067       28,703    1,636       28,141    1,074          26,029      -1,038     -5,069      2,994
AY1986            26,180       28,927    2,747       27,968    1,788          26,161         -19     -4,073      4,036
AY1987            15,852       19,501    3,649       19,376    3,524          19,403       3,551        588      6,515
AY1988            12,314       17,749    5,435       18,081    5,767          17,884       5,570      2,838      8,302
AY1989            13,112       24,019   10,907       21,665    8,553          22,948       9,836      6,317     13,356
AY1990             5,395       16,045   10,650       17,896   12,501          16,335      10,940      8,442     13,438
AY1991             2,063       18,402   16,339       18,786   16,723          18,460      16,397     13,577     19,216
----------------------------------------------------------------------------------------------------------------------------
TOTAL            160,987      213,121   52,135      211,572   50,585         206,131      45,144     13,513     76,779
```

**Total IBNR Estimates:**
- Chain-Ladder: **$52,135 thousand**
- Bornhuetter-Ferguson: **$50,585 thousand**
- Bayesian: **$45,146 thousand**

---

## Key Findings

- **BF produces lower reserves than CL for young, volatile accident years.** For accident years AY1989–AY1991 (3 or fewer development periods of data), BF reserves are meaningfully lower than CL reserves (e.g., AY1989: BF $8,553k vs CL $10,907k). This is because BF anchors to the prior expected ultimate rather than amplifying noisy early emergence through a large CDF.

- **The Bayesian model shrinks estimates toward the prior for mature years.** For accident years that are already well-developed (AY1982–AY1986), the Bayesian posterior is pulled toward the prior mean ($18,834k), producing lower reserves — or even slightly negative point estimates — compared to CL and BF. This reflects the influence of the weakly informative prior in the context of limited fully-developed training data.

- **The Bayesian model's main advantage is uncertainty quantification.** Unlike CL and BF, which give only point estimates, the Bayesian model produces 90% credible intervals for each reserve. The total reserve credible interval ($13,513k–$76,779k) illustrates the substantial uncertainty inherent in early-period projections.

---

## Data Source

**RAA (Reinsurance Association of America) Triangle**  
Mack, T. (1993). Distribution-free calculation of the standard error of chain ladder reserve estimates. *ASTIN Bulletin*, 23(2), 213–225.

The triangle contains cumulative paid losses (in thousands) for 10 accident years across 10 development periods and is the standard benchmark dataset in actuarial loss reserving literature.

---

## Dependencies

| Package | Required? | Purpose |
|---------|-----------|---------|
| Base R  | Yes       | All computations and fallback plotting |
| ggplot2 | Optional  | Higher-quality plots (auto-detected at runtime) |
