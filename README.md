# cvi — Content and Face Validity for jamovi

A [jamovi](https://www.jamovi.org) module that adds a **Validity** menu with three analyses used when developing questionnaires and scales:

| Analysis | What it gives |
|---|---|
| **Content Validity Index (CVI)** | I-CVI, S-CVI/Ave, S-CVI/UA, modified kappa (κ*), item decisions |
| **Face Validity Index (FVI)** | I-FVI, S-FVI/Ave, S-FVI/UA, item decisions |
| **Content Validity Ratio (CVR)** | Lawshe's CVR per item, exact critical value, mean CVR, Lawshe's CVI |

Each analysis also shows a plain-language interpretation, four charts (item bars with the cut-off, a circle chart of retain / revise / eliminate, a rater profile and the rating distribution) and ready-to-use **Methods and Results** text for your paper.

## Install

**From the jamovi library (recommended, once published):** in jamovi click **Modules (+) → jamovi library → Available**, search for *cvi* and click **Install**.

**Sideload (before publication):** download the `.jmo` file for your setup, then in jamovi go to **Modules (+) → jamovi library → Sideload** and choose the file.

| Setup | File |
|---|---|
| Windows 64-bit, jamovi with R 4.5.0 | [cvijamovi_0.1.0_windows-x64_jamovi-R4.5.0.jmo](https://github.com/ahmed-azeez/jamovi-cvi/raw/main/sideload/cvijamovi_0.1.0_windows-x64_jamovi-R4.5.0.jmo) |

A `.jmo` works only on the jamovi setup it was built for. If jamovi says the module "needs to be updated", your jamovi uses a different R version: install from the jamovi library instead (or open an issue).

## Use

1. Arrange your data with **one row per item and one column per rater** (download a template below).
2. **Analyses → Validity →** CVI, FVI or CVR.
3. Move the rater columns into **Experts** (or **Raters**) and, optionally, the item-name column into **Item labels**.

| Index | Scale | Counted as agreement |
|---|---|---|
| CVI | 1 = not relevant … 4 = highly relevant | 3 or 4 |
| FVI | 1 = not clear … 4 = highly clear and understandable | 3 or 4 |
| CVR | 1 = not necessary, 2 = useful but not essential, 3 = essential | 3 |

Example data: **☰ → Open → Data Library → cvijamovi**.

Excel templates: [CVI](templates/CVI_template.xlsx) · [FVI](templates/FVI_template.xlsx) · [CVR](templates/CVR_template.xlsx)

## Methods

- **I-CVI cut-off by panel size:** 2 experts 0.80; 3–5 experts 1.00; 6–8 experts 0.83; 9 or more 0.78 (Lynn, 1986; Polit et al., 2007; Yusoff, 2019). S-CVI/Ave ≥ 0.90 and S-CVI/UA ≥ 0.80 (Polit & Beck, 2006).
- **Modified kappa:** κ* = (I-CVI − P<sub>c</sub>)/(1 − P<sub>c</sub>), P<sub>c</sub> = C(N, A)·0.5<sup>N</sup>; > 0.74 excellent, 0.60–0.74 good, 0.40–0.59 fair (Polit et al., 2007).
- **I-FVI cut-off:** 0.83 (or 0.80); at least 10 raters (Yusoff, 2019).
- **CVR:** (n<sub>e</sub> − N/2)/(N/2); critical values from the exact one-tailed binomial test, α = 0.05 (Ayre & Scally, 2014).
- Items below the cut-off: *Revise* if 0.70 or more, *Eliminate* if below 0.70 (Zamanzadeh et al., 2015).

The module reproduces the worked example of Yusoff (2019): S-CVI/Ave = 0.91, S-CVI/UA = 0.83. It uses the same code as the R package [`cvi`](https://github.com/ahmed-azeez/validityindex) and the [online calculator](https://ahmed-azeez.github.io/apps/CVI-FVI-CVR-calculator.html).

## References

- Ayre C, Scally AJ (2014). Critical values for Lawshe's content validity ratio. *Meas Eval Couns Dev*, 47(1), 79–86. doi:10.1177/0748175613513808
- Lawshe CH (1975). A quantitative approach to content validity. *Pers Psychol*, 28(4), 563–575. doi:10.1111/j.1744-6570.1975.tb01393.x
- Lynn MR (1986). Determination and quantification of content validity. *Nurs Res*, 35(6), 382–385. doi:10.1097/00006199-198611000-00017
- Polit DF, Beck CT (2006). The content validity index: are you sure you know what's being reported? *Res Nurs Health*, 29(5), 489–497. doi:10.1002/nur.20147
- Polit DF, Beck CT, Owen SV (2007). Is the CVI an acceptable indicator of content validity? *Res Nurs Health*, 30(4), 459–467. doi:10.1002/nur.20199
- Yusoff MSB (2019). ABC of content validation and content validity index calculation. *Educ Med J*, 11(2), 49–54. doi:10.21315/eimj2019.11.2.6
- Yusoff MSB (2019). ABC of response process validation and face validity index calculation. *Educ Med J*, 11(3), 55–61. doi:10.21315/eimj2019.11.3.6
- Zamanzadeh V, et al. (2015). Design and implementation content validity study. *J Caring Sci*, 4(2), 165–178. doi:10.15171/jcs.2015.017

## Licence

MIT © 2026 Ahmed Azeez
