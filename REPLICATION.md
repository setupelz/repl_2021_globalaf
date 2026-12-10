# Replication notes

Pelz, S., Pachauri, S. and Rao, N. (2021). Application of an alternative framework for measuring progress towards SDG 7.1. *Environmental Research Letters* 16, 084048. https://doi.org/10.1088/1748-9326/ac16a1

The repository has been audited and updated since publication. The following minor changes were identified.

The archive was rerun against the published article and its journal supplement, which is the authors' appendix plus the data-source table; its figures are identical to the archived ones. Table 1 and the data-source table are written by hand and were not regenerated.

## Changes to results

**1. Tables 5 and 6: five of six regression models give different estimates when each outcome is fitted on its own.**

Each table fits its three outcomes in one call, `feols(c(y1, y2, y3) ~ ...)`, with survey weights. The three outcomes have different missing values. fixest versions before 0.10.2 handled this case differently from later versions and from separate fits (fixest issue #263). The published tables reproduce under fixest 0.8.4, with three cells differing by 0.001. Fitting each outcome on its own gives the estimates below under every fixest version tested, old and current. Observation counts are unchanged. Table 5, model 1 (decent services) has no missing outcome values and is unchanged.

The archive produces both versions: `Rscript Code/03_make_tables_5_6.R as_published` (fixest 0.8.4, one call per table) writes `Manuscript/Tables/table5_lpm_electricity_as_published.tex` and `table6_lpm_cooking_as_published.tex`; `Rscript Code/03_make_tables_5_6.R updated` (current fixest, one call per outcome) writes `table5_lpm_electricity_updated.tex` and `table6_lpm_cooking_updated.tex`.

Table 5 (electricity), expenditure quintile coefficients, standard errors in parentheses:

| Model | Quintile 2 | Quintile 3 | Quintile 4 | Quintile 5 | R² |
| --- | --- | --- | --- | --- | --- |
| (2) Decent availability, published | 0.022 (0.024) | 0.070 (0.022) | 0.084 (0.024) | 0.109 (0.023) | 0.564 |
| (2) Decent availability, fitted separately | 0.022 (0.020) | 0.067 (0.020) | 0.072 (0.021) | 0.103 (0.021) | 0.608 |
| (3) Decent affordability, published | 0.080 (0.020) | 0.131 (0.021) | 0.194 (0.021) | 0.278 (0.021) | 0.284 |
| (3) Decent affordability, fitted separately | 0.078 (0.018) | 0.097 (0.021) | 0.150 (0.023) | 0.220 (0.021) | 0.321 |

Table 6 (clean cooking):

| Model | Quintile 2 | Quintile 3 | Quintile 4 | Quintile 5 | R² |
| --- | --- | --- | --- | --- | --- |
| (1) Decent time-use, published | −0.072 (0.040)\* | −0.102 (0.038)\*\*\* | −0.084 (0.033)\*\* | −0.062 (0.032)\* | 0.406 |
| (1) Decent time-use, fitted separately | −0.132 (0.032)\*\*\* | −0.144 (0.028)\*\*\* | −0.119 (0.027)\*\*\* | −0.098 (0.026)\*\*\* | 0.448 |
| (2) Decent availability, published | 0.003 (0.022) | 0.015 (0.022) | 0.016 (0.018) | 0.014 (0.018) | 0.151 |
| (2) Decent availability, fitted separately | −0.007 (0.021) | −0.005 (0.020) | 0.004 (0.018) | −0.003 (0.018) | 0.210 |
| (3) Decent affordability, published | 0.186 (0.041) | 0.228 (0.036) | 0.519 (0.032) | 0.723 (0.032) | 0.419 |
| (3) Decent affordability, fitted separately | 0.151 (0.036) | 0.237 (0.036) | 0.441 (0.035) | 0.622 (0.035) | 0.446 |

Significance: \*\*\* p < 0.01, \*\* p < 0.05, \* p < 0.1. In the separate fits, all electricity coefficients from quintile 3 up, and all affordability coefficients, are significant at p < 0.01.

In both versions, among households counted as electrified, decent services and decent availability become more likely with income. Affordability is more strongly associated with income for clean cooking (quintile 5: 0.622) than for electricity (0.220).

**2. Section 4: the clean-cooking time-use result.**

The text says there is "no systematic association between income (expenditure quintile) and the likelihood to have decent decent clean cookstove time-use and clean fuel availability". This holds for fuel availability. For time-use, the published Table 6 already shows otherwise, where all four coefficients are negative and significant at the 10%, 5% or 1% level. In the separate fits (item 1), all four are negative at p < 0.01, between −0.098 and −0.144. Among households that state a BLEN primary stove, those in higher expenditure quintiles are 10 to 14 percentage points less likely to use it for at least 80% of their cooking time than households in the lowest quintile.

The abstract and Discussion state that poorer households are over-represented among households with substandard access. Of the six dimensions in Tables 5 and 6, four show this in the separate fits (electricity services, availability and affordability; clean-cooking affordability), clean-fuel availability shows no association, and clean-cooking time-use runs the other way.

## Text and labels

**3. Section 3:** for clean-cooking affordability the text gives "at best 82% (Cambodia) and at worst just 25% (Zambia)". The highest share is Myanmar, 88%, as Fig. 1 and Table 4 also show. The 25% minimum holds only among countries with labelled bars in Fig. 1; Niger is 2% (Table 4).

**4. Tables 3 and 4:** the paper's own shares (columns without the "Report" subscript) are rounded to the nearest 2 percentage points, while the report columns are rounded to 1 point. Several cells therefore differ by one point from Fig. 1 and the text:

| Table, country, column | Table | Fig. 1 and text | Unrounded |
| --- | --- | --- | --- |
| Table 3, Ethiopia, Affordability | 94% | 93% | 93.3% |
| Table 3, Niger, Affordability | 28% | 29% | 28.7% |
| Table 3, Honduras, Affordability | 44% | 43% | 43.5% |
| Table 3, Myanmar, Affordability | 88% | 87% | 87.0% |
| Table 3, Cambodia, Availability | 82% | 81% | 81.5% |
| Table 4, Kenya, Affordability | 60% | 61% | 61.0% |

**5. Tables 3 and 4:** affordability for Rwanda and STP is printed as 0%. These surveys did not collect household expenditure, so the value is undefined, which a dash ("–") describes more closely than 0%.

**6. Table 3 caption:** it defines OG as households "stating Grid or Off-grid electricity usage". The OG column counts mini-grid, solar and battery users without a grid connection. It leaves out diesel generators, which the SDG 7.1.1 indicator in Fig. 1 and Table 2 counts as access.

**7. Supplementary Figure A3 caption:** "both the SDG 7.1 and SDG 7.2 indicators" refers to the SDG 7.1.1 and SDG 7.1.2 indicators.

## Notes on method

- The best and worst values quoted in Section 3 for clean cooking cover only countries where more than 10% of households use a BLEN primary stove. These are the countries with labelled bars in Fig. 1. Shares for Rwanda, Ethiopia, Niger and STP are computed but not discussed.
- Affordability compares a household's energy spending with the median annual expenditure of its expenditure quintile within the country, not with its own expenditure. Households cooking with electricity are tested against a combined 10% threshold for electricity and cooking fuel, and the result counts for both dimensions.
- The country labels in Fig. 2 and Supplementary Figure A3 are placed by a random layout without a fixed seed, so their positions change from run to run. The curves do not.

## Data

Some survey files in the Harvard Dataverse deposit (doi:10.7910/DVN/DP2V5I, version 2.0) hold names, GPS coordinates or interviewer comments. The analysis uses none of these fields. `Data/raw/` holds de-identified replacements, built by `Code/checks/rebuild_deidentified_files.R`:

| File | Removed |
| --- | --- |
| Niger, all six household files | household-head name (`Q9`), household-member names (`A2`, roster), phone-number field, GPS latitude, longitude and altitude, coded survey-team head and agent (`chefeq`, `Agentenq`) |
| Kenya, `MTF_HH_Core_Survey_Final_Data_trimmed-2.dta` | replaced by the World Bank's January 2021 release of the same file (from `kenya/raw-data_new.zip` in the deposit), which leaves out the four GPS fields |
| Myanmar, `Myanmar_01_main.dta` | supervisor and enumerator ID-and-name fields (`ID3_01`, `ID3_02`) |
| Cambodia, `Main Dataset.dta` | interviewer comments (`INTCOMMENTS`, `INTCOMMENTS_ENG`) |
| STP, `stp_main.dta` | interviewer comments (`observations`) |

`run_all.R` rebuilds the analysis data from these files. Both processed datasets, every table (both versions of Tables 5 and 6 included) and every figure are identical to those built from the deposited files; the only difference is the random label placement in Fig. 2.

The survey files come from the World Bank ESMAP Multi-Tier Framework surveys (energydata.info), which are licensed CC-BY-4.0 except Niger (CC0); reuse needs attribution to ESMAP.

## Changes made to run the archive

These fix the software environment or a missing line. No analysis logic was changed.

- `Code/01_build_household_data.R` (lines 29 to 2775 of the 2021 script) reads `Data/processed/allcountries.csv` into `allcountries` (line 2649 of the 2021 script), but the cleaning steps from line 2656 start from `allcountries_cleaned`, which the 2021 script never creates. `Code/01_build_household_data.R` adds `allcountries_cleaned <- allcountries` between them. With this line the cleaned dataset equals the deposited `allcountries_cleaned.csv` in every cell.
- The package `splitstackshape` is used once but never loaded. It is installed in the project library.
- All packages named in the script's `p_load()` calls are installed in advance, so the script does not install packages from CRAN while it runs. Eleven of them are never used.
- Package versions are recorded in `renv.lock` with current fixest (0.12.0), which gives the separate-fit regression estimates. `margins` 0.3.26 is installed from source because its binary is no longer available for R 4.2.
- Current fixest adds tables to the end of an existing `.tex` file rather than replacing it, so `Code/02_make_figures_tables.R` and `Code/03_make_tables_5_6.R` delete the regression tables before writing them again. The published versions are kept as `Manuscript/Tables/*_as_published.tex`.
- The script writes to `Manuscript/` while the 2021 folder was named `manuscript/`, which works on macOS and Windows but not on Linux. The folder is now `Manuscript/`.

- fixest 0.8.4, needed only for the as-published Tables 5 and 6, is built from source into `renv/extra/fixest-0.8.4/` with `-DDOUBLE_EPS=DBL_EPSILON` (`renv/build/Makevars.fixest084`), because R 4.2 no longer defines that macro.

How to rerun: `Rscript run_all.R` downloads the raw survey files (md5-checked), rebuilds `Data/processed/` from the raw survey files, writes the tables and figures to `Manuscript/Tables/` and `Manuscript/Figures/`, and writes both versions of Tables 5 and 6 (see `README.md`).
