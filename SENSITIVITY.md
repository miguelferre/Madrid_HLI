# Madrid HLI: how much do the results depend on the design choices?

The Healthy Living Index (HLI) ranks the 131 neighbourhoods of Madrid. It is the equal-weight mean of four indicators built from OpenStreetMap data: healthy food outlets, sport facilities, park cover and fast food (inverted). This note tests how much the published results move when those choices change. The published index is not modified.

**Short answer.** The negative correlation with income keeps its sign in almost all the combinations tested. Individual ranks are unstable. Fast food has a nominal weight of 25% but accounts for only 4% of the variance of the index.

## What was tested

| Choice | Published | Alternatives |
|---|---|---|
| Weights | 0.25 each | each between 50% and 150% of 0.25, then rescaled to sum to 1 |
| Normalisation | clipped at percentiles 5 and 95 | percentiles 1-99 or 10-90, min-max, z-score, ranks |
| Aggregation | arithmetic mean | geometric mean (floor 0.01 or 0.1), weighted ranks (Borda) |
| Park indicator | share of area covered, parks from 0.1 ha | parks from 1 ha, or share of street nodes within 400 m walking of a park of 1 ha or more |
| Sport facilities | all 958 points | without the 304 outdoor fitness points |
| Density denominator | km² of the neighbourhood | km of street |

Each choice was first changed on its own, and each component was dropped in turn. Then all six choices were drawn together (16,384 combinations), in line with step 7 of the OECD/JRC handbook. Sobol indices (65,536 evaluations) split the variance of the ranks among the six choices. Finally, the published design was held fixed and the data were perturbed (2,000 simulations each).

The geometric mean cannot handle zeros, and 28 neighbourhoods have no healthy food outlet. Each component is therefore rescaled to [floor, 1] first.

## 1. Individual ranks are unstable

| What varies | Median width of the 5-95% rank range (positions out of 131) |
|---|---:|
| Unevenly incomplete OSM data (each district keeps 70-100% of its points) | 17 |
| Sampling noise in the counts (Poisson) | 35 |
| Weights, normalisation and aggregation only | 38 |
| All six design choices | 55 |
| All six choices, with any split of the weights | 76 |

With all choices drawn together, only 2 neighbourhoods stay in the top 10 in at least 80% of runs, and 5 stay in the bottom 10. The ends are steadier than the middle. Comillas (published 1st) ranges from 1st to 15th, Abrantes (2nd) from 1st to 40th and Sol (131st) from 112th to 131st.

![Rank range of each neighbourhood under alternative design choices](outputs/figures/15_sensibilidad_ranking.png)

## 2. Which choices matter

| Choice | First-order Sobol index | Total Sobol index |
|---|---:|---:|
| Aggregation | 0.18 | 0.32 |
| Weights | 0.23 | 0.30 |
| Park indicator | 0.20 | 0.26 |
| Normalisation | 0.07 | 0.18 |
| Density denominator | 0.07 | 0.11 |
| Sport facilities | 0.06 | 0.08 |

The first-order index is the share of rank variance explained by a choice on its own. The total index adds its interactions with the others. No single choice dominates. Normalisation acts mostly through interactions. Under weighted ranks, for instance, min-max, z-score and rank normalisation give the same result.

These are the largest effects when one thing changes at a time.

| Single change | Neighbourhoods moving more than 20 places | Spearman with published ranks |
|---|---:|---:|
| Sport dropped | 39 | 0.81 |
| Park cover replaced by 400 m walking access | 37 | 0.84 |
| Geometric mean, floor 0.01 | 35 | 0.87 |
| Parks dropped | 35 | 0.84 |
| Healthy food dropped | 20 | 0.85 |
| Weighted ranks | 18 | 0.93 |
| Fast food dropped | 16 | 0.87 |
| Min-max normalisation | 15 | 0.92 |

## 3. The income correlation keeps its sign

The published value is r = -0.26 (Pearson, HLI against net income per person; Spearman -0.25). Income accounts for about 7% of the variance of the index, so the association is weak.

| Check | Pearson r |
|---|---|
| All six design choices, 5-95% of runs | -0.34 to -0.14 |
| Weights, normalisation and aggregation only, 5-95% | -0.36 to -0.16 |
| Any split of the weights, 5-95% | -0.35 to -0.03 (97% of runs negative) |
| Resampling neighbourhoods, 95% interval | -0.40 to -0.11 |
| Resampling whole districts, 95% interval | -0.45 to -0.02 |
| Noise in the counts, 5-95% | -0.30 to -0.22 |

All 16,384 random runs over the six choices give a negative value, the highest being -0.01. The sign is not guaranteed, though. A search of the corners of the design space (4,320 combinations, each weight at 50% or 150%) finds 99.8% of them negative and a maximum of +0.03. That maximum needs sport at half of the total weight, min-max normalisation, the arithmetic mean, parks from 1 ha and no outdoor fitness points.

The size of the correlation depends on which components are in the index. With one component dropped, r is -0.37 without sport, -0.23 without healthy food, -0.17 without parks and -0.16 without fast food. Among the design choices, weights, normalisation and aggregation matter most for r (total Sobol index 0.39, 0.33 and 0.32). The park indicator and the denominator barely matter (0.07 and 0.04).

Neighbouring areas are not independent. The district interval makes a rough allowance for that, and it almost reaches zero.

![Income correlation by design choice](outputs/figures/16_sensibilidad_renta.png)

## 4. What the index measures

| Component | Nominal weight | Share of index variance |
|---|---:|---:|
| Healthy food | 25% | 21% |
| Sport | 25% | 40% |
| Parks | 25% | 36% |
| Fast food (inverted) | 25% | 4% |

The share of index variance is cov(weight × component, index) / var(index). The four shares add up to 1.

Healthy food outlets and fast food tend to be in the same neighbourhoods. After fast food is inverted, the two components have a Spearman correlation of -0.76, so the average partly cancels them. Sport and parks drive most of the index.

One alternative is a single food indicator, healthy / (healthy + fast food), with the same form as the CDC's mRFEI. In a three-component index, this ranking has a Spearman correlation of 0.93 with the published one, and the income correlation is -0.31. The ratio is fragile here, because 37 neighbourhoods have fewer than 5 food outlets and 10 have none (these get the city-wide ratio).

Two more points affect the meaning of the index. Densities are computed over the whole area, so large neighbourhoods tend to score low on them (Spearman between area and density, -0.35 to -0.54). The index also counts mapped facilities, including private businesses (457 of the 555 healthy food points are greengrocers). It does not measure behaviour, health or public provision.

## 5. What this changes in the published reading

| Published statement | After these tests |
|---|---|
| The HLI correlates negatively with income | The sign holds in almost all combinations. In 90% of the random runs r lies between -0.34 and -0.14, a weak association. |
| The best-served neighbourhoods concentrate in the working-class south (Carabanchel, Usera, Puente de Vallecas). Published until 25 December 2026 | Not supported as written, even by the published index. The README and the report were corrected on 25 December 2026. Carabanchel has the best mean rank (25), but Retiro comes second (27). Puente de Vallecas has no neighbourhood in the top 20. |
| Salamanca, Chamartín and Moncloa fall to the bottom | Holds on district averages (mean rank 86 to 89 out of 131). |
| Named examples of high HLI with low income, and of low HLI with high income | The neighbourhoods named in the README keep their HLI-income quadrant in 87% to 100% of runs. Their exact ranks do not hold (Recoletos ranges from 58th to 117th). |

## Limits

- No external outcome was used, so nothing here shows that the index tracks health.
- Population denominators were not tested. This is the main alternative still missing.
- The definition of each category was not tested (supermarkets are excluded, for example). Other spatial units were not tested either.
- Sobol indices depend on which alternatives were included and how often each one is drawn.
- Both data perturbations rest on assumptions. Poisson noise gives no uncertainty to a count of zero, and the 70-100% completeness range is not estimated from data.
- Neither data perturbation changes the park indicator.
- Walking access to parks comes from the published run of `R/11` and was not recomputed.
- The OpenStreetMap data date from April 2026.

## Reproduce

Run from the repository root. It takes a few minutes at most.

```
Rscript R/19_sensibilidad.R
```

The script first checks that it reproduces the published index. It then writes `outputs/tables/sens_*.csv` and the two figures. The numbers in this note come from those tables. If the data are downloaded again, the script warns that the note is out of date. The seed is fixed. With a second seed (`HLI_SENS_SEED=7`), Sobol indices change by at most 0.03, and the 5% and 95% ranks of the design analysis by at most 2 places.

## References

- OECD and European Commission Joint Research Centre (2008). [Handbook on Constructing Composite Indicators](https://www.oecd.org/content/dam/oecd/en/publications/reports/2008/08/handbook-on-constructing-composite-indicators-methodology-and-user-guide_g1gh9301/9789264043466-en.pdf).
- Saltelli, A. et al. (2010). [Variance based sensitivity analysis of model output. Design and estimator for the total sensitivity index](https://doi.org/10.1016/j.cpc.2009.09.018). Computer Physics Communications 181, 259-270.
- The mRFEI formula, as described by [Gustafson et al. (2012)](https://pmc.ncbi.nlm.nih.gov/articles/PMC3491041/).
