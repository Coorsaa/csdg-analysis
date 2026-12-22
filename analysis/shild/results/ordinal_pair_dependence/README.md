# SHILD: pairwise dependence of ordered items

Written by `analysis/shild/ordinal_pair_dependence.R` (run from the repository root; about 5 seconds). The script
reads the SHILD data in `data/SHILD/archive/`, prepares the analysis sample of 16,971 respondents as the other SHILD
scripts do, and writes aggregates only.

For the 15 pairs of the six neuroticism items (`D2`, `D4`, `D6`, `D8`, `D10`, `D16`) and for self-rated health (`A2`)
with depressiveness (`D2`), `ordinal_pair_dependence.csv` gives:

| Column | Content |
|---|---|
| `n` | Respondents with both items observed |
| `pair_r2_rule` | Pairwise R^2 of the tie rule: the items enter as indicator columns, the larger R^2 of the two least-squares regressions counts, pairwise deletion (as in `mlr3autoiml`) |
| `r_codes`, `r2_codes` | Correlation of the response codes 1 to 5 and its square |
| `rho_polychoric`, `rho2_polychoric` | Polychoric correlation (from `../round6_construct/polychoric_neuroticism.csv`) and its square |
| `rule_correlated`, `codes_correlated`, `polychoric_correlated` | Whether each measure reaches the cutoff .16 |

Results (Supplement A.1 of the article): no neuroticism pair reaches .16 under the rule (largest .157); 10 pairs reach
.21 to .32 by the squared polychoric correlation, and the same 10 correlate .400 to .508 in absolute value on their
codes; self-rated health and depressiveness have r^2 .11 on their codes.
