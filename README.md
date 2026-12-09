# cvijamovi — Content and Face Validity for jamovi

A [jamovi](https://www.jamovi.org) module that adds a **Validity** menu with three analyses used when developing questionnaires and scales:

| Analysis | What it gives |
|---|---|
| **Content Validity Index (CVI)** | I-CVI, S-CVI/Ave, S-CVI/UA, modified kappa (κ*), item decisions |
| **Face Validity Index (FVI)** | I-FVI, S-FVI/Ave, S-FVI/UA, item decisions |
| **Content Validity Ratio (CVR)** | Lawshe's CVR per item, exact critical value, mean CVR, Lawshe's CVI |

**Optional extras** (tick boxes under *Additional Statistics*, or the optional *Subscale / Domain* and *Round 2 Raters* boxes):

| Option | What it adds |
|---|---|
| Confidence intervals | Wilson score CI for every item index; bootstrap CI for the scale average; whiskers on the item chart |
| Aiken's V | V for every item with score CI (Penfield & Giacobbi, 2004) and exact p-value |
| Panel agreement | Percent agreement, Gwet's AC1 (dichotomised) and AC2 (quadratic weights) |
| Subscale / domain | Scale-level results for each subscale |
| Round 2 raters | Item-by-item comparison of two Delphi-style rating rounds |
| Panel-size planning | Number of raters needed for a chosen CI precision |

Each analysis also shows a plain-language interpretation, four charts (item bars with the cut-off, a circle chart of retain / revise / eliminate, a rater profile and the rating distribution) and ready-to-use **Methods and Results** text for your paper.

## Install

**From the jamovi library (recommended, once published):** in jamovi click **Modules (+) → jamovi library → Available**, search for *Content and Face Validity* (cvijamovi) and click **Install**.

**Before publication in the library:** download the `.jmo` file for your system from the [Releases](https://github.com/ahmed-azeez/jamovi-cvi/releases) page (if available), then in jamovi go to **Modules (+) → jamovi library → Sideload** and choose the file. A `.jmo` works only on the jamovi setup it was built for.

## Use

1. Arrange your data with **one row per item and one column per rater** (download a template below).
2. **Analyses → Validity →** CVI, FVI or CVR.
3. Move the rater columns into **Experts** (or **Raters**) and, optionally, the item-name column into **Item Labels**.

| Index | Scale | Counted as agreement |
|---|---|---|
| CVI | 1 = not relevant … 4 = highly relevant | 3 or 4 |
| FVI | 1 = not clear … 4 = highly clear and understandable | 3 or 4 |
| CVR | 1 = not necessary, 2 = useful but not essential, 3 = essential | 3 |

Example data: **☰ → Open → Data Library → cvijamovi**.

Excel templates: [CVI](templates/CVI_template.xlsx) · [FVI](templates/FVI_template.xlsx) · [CVR](templates/CVR_template.xlsx)

## Testing

The `tests/` folder reproduces the worked example of Yusoff (2019), the critical values of Ayre & Scally (2014), Wilson intervals (against `prop.test`), Aiken's exact p-values (by full enumeration) and Gwet's AC1/AC2 (against the irrCAC package).

## Methods

- **I-CVI cut-off by panel size:** 2 experts 0.80; 3–5 experts 1.00; 6–8 experts 0.83; 9 or more 0.78 (Lynn, 1986; Polit et al., 2007; Yusoff, 2019). S-CVI/Ave ≥ 0.90 and S-CVI/UA ≥ 0.80 (Polit & Beck, 2006).
- **Modified kappa:** κ* = (I-CVI − P<sub>c</sub>)/(1 − P<sub>c</sub>), P<sub>c</sub> = C(N, A)·0.5<sup>N</sup>; > 0.74 excellent, 0.60–0.74 good, 0.40–0.59 fair (Polit et al., 2007).
- **I-FVI cut-off:** 0.83 (or 0.80); at least 10 raters (Yusoff, 2019).
- **CVR:** (n<sub>e</sub> − N/2)/(N/2); critical values from the exact one-tailed binomial test, α = 0.05 (Ayre & Scally, 2014).
- Items below the cut-off: *Revise* if 0.70 or more, *Eliminate* if below 0.70 (Zamanzadeh et al., 2015).
- **Confidence intervals:** Wilson (1927) score interval for item proportions (CVR: transformed from the proportion rating *essential*); percentile bootstrap over items (2,000 resamples, fixed seed) for scale averages and agreement coefficients.
- **Aiken's V:** V = Σ(rating − 1)/[N(c − 1)] (Aiken, 1985); score interval of Penfield & Giacobbi (2004); exact right-tailed p-value under random ratings.
- **Gwet's AC1/AC2:** multi-rater formulas of Gwet (2008, 2014), verified against the irrCAC package; Landis & Koch (1977) benchmarks.
- **Panel-size planning:** smallest panel whose Wilson interval half-width at the expected proportion meets the target.

The module reproduces the worked example of Yusoff (2019): S-CVI/Ave = 0.91, S-CVI/UA = 0.83. Its core calculations use the same code as the R package [`cvi`](https://github.com/ahmed-azeez/validityindex) and the [online calculator](https://ahmed-azeez.github.io/apps/CVI-FVI-CVR-calculator.html).

## References

- Aiken LR (1985). Three coefficients for analyzing the reliability and validity of ratings. *Educ Psychol Meas*, 45(1), 131–142. doi:10.1177/0013164485451012
- Ayre C, Scally AJ (2014). Critical values for Lawshe's content validity ratio. *Meas Eval Couns Dev*, 47(1), 79–86. doi:10.1177/0748175613513808
- Gwet KL (2008). Computing inter-rater reliability and its variance in the presence of high agreement. *Br J Math Stat Psychol*, 61(1), 29–48. doi:10.1348/000711006X126600
- Landis JR, Koch GG (1977). The measurement of observer agreement for categorical data. *Biometrics*, 33(1), 159–174. doi:10.2307/2529310
- Lawshe CH (1975). A quantitative approach to content validity. *Pers Psychol*, 28(4), 563–575. doi:10.1111/j.1744-6570.1975.tb01393.x
- Lynn MR (1986). Determination and quantification of content validity. *Nurs Res*, 35(6), 382–385. doi:10.1097/00006199-198611000-00017
- Penfield RD, Giacobbi PR (2004). Applying a score confidence interval to Aiken's item content-relevance index. *Meas Phys Educ Exerc Sci*, 8(4), 213–225. doi:10.1207/s15327841mpee0804_3
- Polit DF, Beck CT (2006). The content validity index: are you sure you know what's being reported? *Res Nurs Health*, 29(5), 489–497. doi:10.1002/nur.20147
- Polit DF, Beck CT, Owen SV (2007). Is the CVI an acceptable indicator of content validity? *Res Nurs Health*, 30(4), 459–467. doi:10.1002/nur.20199
- Yusoff MSB (2019). ABC of content validation and content validity index calculation. *Educ Med J*, 11(2), 49–54. doi:10.21315/eimj2019.11.2.6
- Yusoff MSB (2019). ABC of response process validation and face validity index calculation. *Educ Med J*, 11(3), 55–61. doi:10.21315/eimj2019.11.3.6
- Wilson EB (1927). Probable inference, the law of succession, and statistical inference. *J Am Stat Assoc*, 22(158), 209–212. doi:10.1080/01621459.1927.10502953
- Zamanzadeh V, et al. (2015). Design and implementation content validity study. *J Caring Sci*, 4(2), 165–178. doi:10.15171/jcs.2015.017

## Licence

MIT © 2026 Ahmed Azeez
