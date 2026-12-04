OpenSAFELY output checking descriptions
Updated: 4 December 2026
Project: Practice characteristics, patient case-mix and winter hospital use
Workspace: winter-pressures-descriptive-v4

HOW TO USE

Copy the Shared context and the relevant output's Context into Airlock's Context field. Copy the matching Controls paragraph into its Controls field. Definitions cover columns present in the supplied outputs; omit entries absent from the selected files. This is plain text saved as .md for easy copying.

CHECK BEFORE SUBMISSION — NOT FOR PASTING

1. Use the population counts in the production files, not the uploaded examples. Regression/LR n_obs counts practice-weeks; distinct-practice counts and model/test degrees of freedom still need accompanying information. ICC/VIF degrees of freedom are also absent from the supplied exports.
2. The current model description uses age/sex plus IMD1 adjustment. Older combined examples used a broader covariate set and were consultation-sensitivity analyses. Use the description matching the submitted run. Confirm that combined outputs retain the nine new R-squared/prediction fields.
3. Confirm the denominator used for cumulative subgroup rates, the CMS age restriction/missing-score handling, and the low-consultation cutoff, units and exposure period. Add these details where the output does not already state them.
4. The uploaded trajectory example still contains pre-COVID A&E rows; the current plan excludes them. Describe the rows actually submitted.
5. Describe the controls actually applied. The supplied table code filters unrounded summaries to more than 50 contributing practices; that filter is absent from the rounded branch. CMS means remain continuous. The user-confirmed 0.5th-percentile rule is recorded under Table 1 Controls below.

*******************SHARED CONTEXT — COPY WITH EACH FILEGROUP*************************************************

These outputs support the study of practice characteristics, patient case-mix and winter hospital use.

Cohorts:

- precovid: Winter 2018/19, beginning 1 October 2018.
- postcovid1: Winter 2022/23, beginning 1 October 2022.
- postcovid2: Winter 2023/24, beginning 1 October 2023.
- postcovid3: Winter 2024/25, beginning 1 October 2024.

Patient populations:

- main / subgroup_main: The whole registered patient population contributing to the measures.
- sub_asth / sub_asthma: Patients living with asthma.
- sub_copd: Patients living with chronic obstructive pulmonary disease (COPD).
- sub_htn / sub_hypertension: Patients living with hypertension.
- sub_diab / sub_diabetes: Patients living with diabetes.
- sub_sevmh / sub_sev_mental_ill: Patients living with severe mental illness.

Dataset and population labels:

- main / subgroup_main in an analysis label: Identifies the whole patient population, rather than the dataset variant.
- sensitivity_consultation: The dataset variant applying the study's low-consultation-rate practice exclusion rule.

Outcome codes:

- apc: Hospital admissions.
- apc_unpl: Unplanned hospital admissions.
- apc_plan: Planned hospital admissions.
- ec: A&E attendances.
- acsc: Ambulatory care sensitive conditions.
- any: The composite ACSC outcome defined by the codelist used for the run.

Individual ACSC condition codes:

- asth: Asthma.
- copd: Chronic obstructive pulmonary disease.
- htn: Hypertension.
- diab: Diabetes.
- ang: Angina; an outcome-condition code, not an additional patient group.

Outcome interpretation:

- Patient-group outcomes: Include hospital use from all causes unless the outcome explicitly restricts diagnoses.
- Pre-COVID outcomes: A&E is excluded from the current analysis plan.


Model filegroup opening sentences

Patient population:

- subgroup_main: These files report associations between overall-practice characteristics and winter hospital use in the whole registered patient population for the cohort identified in the filename.
- subgroup_sub_asth: These files report associations between overall-practice characteristics and winter hospital use among patients living with asthma for the cohort identified in the filename.
- subgroup_sub_copd: These files report associations between overall-practice characteristics and winter hospital use among patients living with COPD for the cohort identified in the filename.
- subgroup_sub_htn: These files report associations between overall-practice characteristics and winter hospital use among patients living with hypertension for the cohort identified in the filename.
- subgroup_sub_diab: These files report associations between overall-practice characteristics and winter hospital use among patients living with diabetes for the cohort identified in the filename.
- subgroup_sub_sevmh: These files report associations between overall-practice characteristics and winter hospital use among patients living with severe mental illness for the cohort identified in the filename.
- subgroup_all: These files combine separate mutually adjusted analyses for the whole patient population and the five overlapping patient groups for the cohort identified in the filename; they do not pool these populations.

Exposure group:

- exposure_practice: The exposures are practice region, practice rurality, registered list size and consultation rate.
- exposure_case_mix1: The exposures are overall-practice age, sex and ethnicity case-mix.
- exposure_case_mix2: The exposures are the remaining overall-practice patient case-mix characteristics selected in the active analyses registry.
- exposure_all: The predictors specified for each analysis are included together in a mutually adjusted model.

Consultation-sensitivity opening sentence:

- sensitivity_consultation: These files repeat the same analyses after excluding practices with low recorded consultation rates.



********************************FILEGROUPS*********************************************

1. TABLE 1: PRACTICE CHARACTERISTICS AND PATIENT CASE-MIX

Context:

These files describe practice characteristics and patient case-mix at the start of each winter, plus consultation rates during the preceding 12 months. Each row summarises the distribution of one characteristic across practices, overall or within a named practice stratum or patient group. Each practice contributes one value; these are not patient-weighted national averages.

The population is the eligible practices for the cohort and group shown. n_practices_midpoint6 reports the rounded number with a nonmissing value for that row, so counts can differ between characteristics.

Variables:

- characteristic: Variable family, such as age, sex, ethnicity, IMD, rurality, carehome, smoking, obesity, cons, list or cms.
- subcharacteristic: Category or statistic within the variable family, such as female, age 80+, or mean.
- mean_midpoint6: Arithmetic mean of the practice-level values.
- sd_midpoint6: Standard deviation of the practice-level values.
- median_midpoint6: Median (50th percentile) of the practice-level values.
- q1_midpoint6: 25th percentile of the practice-level values.
- q3_midpoint6: 75th percentile of the practice-level values.
- iqr_midpoint6: Interquartile range: the 75th percentile minus the 25th percentile.
- p10_midpoint6: 10th percentile of the practice-level values.
- p20_midpoint6: 20th percentile of the practice-level values.
- p30_midpoint6: 30th percentile of the practice-level values.
- p40_midpoint6: 40th percentile of the practice-level values.
- p50_midpoint6: 50th percentile of the practice-level values.
- p60_midpoint6: 60th percentile of the practice-level values.
- p70_midpoint6: 70th percentile of the practice-level values.
- p80_midpoint6: 80th percentile of the practice-level values.
- p90_midpoint6: 90th percentile of the practice-level values.
- p0_5_midpoint6: 0.5th percentile of the practice-level values.
- p1_midpoint6: 1st percentile of the practice-level values.
- p5_midpoint6: 5th percentile of the practice-level values.
- p95_midpoint6: 95th percentile of the practice-level values.
- p99_midpoint6: 99th percentile of the practice-level values.
- p99_5_midpoint6: 99.5th percentile of the practice-level values.
- mad_midpoint6: Median absolute deviation, a measure of spread across practices.
- strata: Overall, practice region/rurality, a practice case-mix stratum (strata_), or a patient group (sub_).
- n_practices_midpoint6: Midpoint-six-rounded number of practices with a nonmissing value contributing to the row.

In unrounded files, distribution-statistic names omit _midpoint6; the practice-count column retains its suffix. The suffix does not mean each statistic is integer-rounded.

Patient characteristics are proportions within practices. IMD 1_most and 5_least mean the most and least deprived quintiles. cons/mean is the average monthly consultation rate per patient; list/size is registered population size; cms/mean is the mean Cambridge Multimorbidity Score per eligible patient. Practice strata use the upper quartile of female, most-deprived, obesity, smoking, under-five, age-80-plus or urban-conurbation proportions; the non-white stratum uses the lowest quartile of white-ethnicity proportion.

These practices also contribute to Table 2, trajectories and models. Patient groups and practice strata overlap. Combining strata, sensitivity versions or exact/rounded companions may reveal information not apparent in a single file.

Controls:

The files contain distributions across practices, without patient or practice identifiers or individual practice records. The 0.5th percentile is reported as NA when fewer than 500 practices contribute to the summary.

Rounded-input files: numerator and denominator counts are midpoint-six rounded before rates are calculated. Positive counts 1–6 map to 3, 7–12 to 9, and so on; zero remains zero. Practice counts are also rounded. Monthly consultation rates are calculated from rounded counts and then averaged. CMS means remain continuous. Distribution statistics are not themselves integer-rounded. This branch does not apply the more-than-50-practices filter.

Unrounded-rate files: summaries are retained only where more than 50 practices contribute nonmissing values. Practice counts are midpoint-six rounded; rate and proportion statistics use unrounded inputs. List-size summaries use the rounded list-size input.


2. TABLE 2: DISTRIBUTIONS OF PRACTICE-LEVEL HOSPITAL USE

Context:

These files summarise winter hospital-use rates across eligible practices, overall and by practice stratum and patient group. One row describes the distribution of a specified outcome across practices. Each practice first contributes its mean weekly rate or cumulative winter rate; the file then summarises those practice values. Rates count events, including repeat events in the same patient.

n_practices_midpoint6 gives the rounded number of practices contributing to each row. Weekly rates use the corresponding population's measure denominator; cumulative rates use the baseline denominator selected in the cleaning code.

Variables:

- outcome_name: Full identifier for the outcome, patient population, time summary and rounding branch.
- group: Whole patient population (main) or one of the five patient groups.
- source: Hospital admissions (apc) or A&E attendances (ec).
- apc_plan_status: All, planned or unplanned admissions; missing for A&E outcomes.
- acsc: Whether the outcome is restricted to ambulatory care sensitive conditions.
- acsc_condition: Individual ACSC condition or any for the composite; missing if there is no ACSC restriction.
- stat: mean for the practice mean weekly rate, or cumu for the practice cumulative winter rate.
- midpoint6: Whether the outcome uses the rounded-input rate branch.
- mean_midpoint6: Arithmetic mean of the practice-level outcome rates.
- sd_midpoint6: Standard deviation of the practice-level outcome rates.
- median_midpoint6: Median (50th percentile) of the practice-level outcome rates.
- q1_midpoint6: 25th percentile of the practice-level outcome rates.
- q3_midpoint6: 75th percentile of the practice-level outcome rates.
- iqr_midpoint6: Interquartile range: the 75th percentile minus the 25th percentile.
- p10_midpoint6: 10th percentile of the practice-level outcome rates.
- p20_midpoint6: 20th percentile of the practice-level outcome rates.
- p30_midpoint6: 30th percentile of the practice-level outcome rates.
- p40_midpoint6: 40th percentile of the practice-level outcome rates.
- p50_midpoint6: 50th percentile of the practice-level outcome rates.
- p60_midpoint6: 60th percentile of the practice-level outcome rates.
- p70_midpoint6: 70th percentile of the practice-level outcome rates.
- p80_midpoint6: 80th percentile of the practice-level outcome rates.
- p90_midpoint6: 90th percentile of the practice-level outcome rates.
- prop_zero_midpoint6: Proportion of contributing practices whose value is zero.
- strata: Overall, practice region/rurality, or a practice case-mix stratum.
- n_practices_midpoint6: Midpoint-six-rounded number of practices contributing to the row.

In unrounded files, distribution-statistic names omit _midpoint6; the practice-count column retains its suffix. Rates are stored without a per-1,000 or per-10,000 multiplier.

The same populations contribute to Table 1, weekly trajectories and models. Patient groups and practice strata overlap, and main/sensitivity samples share practices. Comparison or subtraction across these outputs and exact/rounded companions may reveal additional information.

Controls:

The files contain aggregated distributions without patient or practice identifiers. Contributing-practice counts are midpoint-six rounded.

Rounded-input files: weekly rates use rounded numerators and denominators. Cumulative rates sum the raw weekly events, round that total once, and divide by the selected rounded baseline denominator. The distribution statistics are not themselves integer-rounded. This branch does not apply the more-than-50-practices filter.

Unrounded-rate files: summaries are retained only where more than 50 practices contribute nonmissing values. The rate statistics remain unrounded; contributing-practice counts are rounded.


3. REGRESSION ESTIMATES

Context:

These files report associations between practice characteristics or overall-practice patient case-mix and weekly winter hospital-use counts. Mixed-effects Poisson and negative-binomial models include a practice random intercept and a population-denominator offset. Subgroup analyses use outcomes among patients with the named condition and retain overall-practice exposures.

One row is a model term or a failed-fit marker. n_obs (or n_obs_midpoint6) counts practice-week observations, not distinct practices or patients. The estimation population is the eligible practices and weeks with data for that model. Distinct-practice counts and model degrees of freedom are not included in the supplied export.

Variables:

- name: Unique analysis identifier, including any consultation-sensitivity suffix.
- cohort: Winter cohort identifier.
- analysis: Whole-population (main) or patient-group identifier.
- exposure: Practice exposure variable or exposure-set identifier.
- outcome: Hospital-use outcome and patient-population identifier.
- model_type: Poisson or negative-binomial model family.
- model: Adjustment specification: mdl_crude, mdl_age_sex, mdl_max_adj, or mdl_mut_adj.
- term: Predictor/category, model parameter, reference/omitted term, or MODEL_FAILED marker.
- irr: Incidence rate ratio for predictor rows; numeric exposures are compared per one MAD increase.
- lci: Lower 95% confidence limit on the exported estimate scale.
- uci: Upper 95% confidence limit on the exported estimate scale.
- se_coef: Standard error on the exported scale; for IRR rows this is the IRR-scale standard error.
- p_value: P-value for the model term, where available.
- ri_variance: Between-practice random-intercept variance on the log-rate scale.
- ri_se: Standard error of the random-intercept variance estimate.
- ri_lci: Lower confidence limit for the random-intercept variance.
- ri_uci: Upper confidence limit for the random-intercept variance.
- ri_lb: Lower end of the approximate central 95% multiplicative range of practice random effects; not a confidence limit.
- ri_ub: Upper end of the approximate central 95% multiplicative range of practice random effects; not a confidence limit.
- n_obs: Exact number of practice-week observations used in estimation, in raw-count files.
- n_obs_midpoint6: Midpoint-six-rounded estimation practice-week count, replacing n_obs in rounded-count files.
- aic: Akaike information criterion for relative model fit.
- bic: Bayesian information criterion for relative model fit.
- source: Software source of the estimates: Stata.
- error: Stata error code for an unsuccessful fit; otherwise missing.
- r2_marginal: Variance-based R-squared for the fixed predictors, using the Nakagawa lognormal approximation.
- r2_conditional: Corresponding variance-based R-squared including the practice random intercept.
- rate_reference: Marginal predicted event rate at the reference exposure setting, per patient per week.
- rate_comparison: Marginal predicted event rate at the comparison exposure setting, per patient per week.
- rate_reference_se: Standard error of the reference predicted rate.
- rate_comparison_se: Standard error of the comparison predicted rate.
- rate_pair_cov: Covariance between the jointly estimated reference and comparison rates.
- rate_reference_level: Reference setting label: Median for numeric exposures, or the fitted reference category.
- rate_comparison_level: Comparison setting label: Median + 1 MAD for numeric exposures, or the comparison category.

Raw per-model files obtain analysis identifiers and model family from the filename rather than separate metadata columns. The current age/sex model adjusts for proportions aged under five, aged 80 or older, and female. mdl_max_adj adds IMD1. Age exposures omit age adjustment, sex exposures omit sex adjustment, and IMD exposures omit additional IMD adjustment. mdl_mut_adj includes the specified predictors together.

Numeric-exposure predictions compare the median with median + one MAD. Categorical predictions compare the fitted reference with the named category (East for region; Urban conurbation for rurality). Predictions average over estimation practice-weeks with other predictors observed, integrating over practice random effects. No per-1,000 or per-10,000 multiplier is applied. Prediction standard errors and covariance support later rate-difference uncertainty calculations.

For lnalpha rows, the estimate and uncertainty describe log dispersion rather than an IRR; a retained _cons describes the baseline rate. Missing predictions or R-squared values do not mean zero.

These estimates, predictions, R-squared values and LR tests come from the same fits; repeated model-level values are not additional observations. They share practices with descriptive outputs and main/sensitivity analyses. Their overlap with previous releases and exact/rounded companions may allow additional information to be inferred.

Controls:

The files contain model estimates and aggregate diagnostics, without patient or practice identifiers. Models are fitted before output-count rounding. In rounded-count companions, n_obs is replaced by n_obs_midpoint6; IRRs, confidence limits, variance estimates, test results, information criteria, R-squared values and predicted rates retain their fitted numerical values. Prediction standard errors and covariance are also retained. Predicted rates are averages over estimation records, not predictions for identifiable individual practices. Failed fits and unavailable calculations are recorded as errors or missing values.


4. LIKELIHOOD-RATIO TESTS

Context:

These files compare the mixed-effects Poisson and negative-binomial fits for the same exposure, outcome, population and adjustment set. One row is an available model comparison. The tests support the choice of count model; they do not compare crude with adjusted analyses.

Variables:

- name: Unique analysis identifier, including any consultation-sensitivity suffix.
- cohort: Winter cohort identifier.
- analysis: Whole-population (main) or patient-group identifier.
- exposure: Practice exposure variable or exposure-set identifier.
- outcome: Hospital-use outcome and patient-population identifier.
- model: Adjustment specification of the models being compared.
- term: Comparison label: poisson_vs_negbin.
- chi2_lr: Likelihood-ratio test statistic reported by Stata.
- p_lr: P-value reported for the likelihood-ratio comparison.
- n_obs: Exact reported practice-week estimation count, in raw-count files.
- n_obs_midpoint6: Midpoint-six-rounded practice-week count, replacing n_obs in rounded-count files.

Distinct-practice counts and model/test degrees of freedom are not included in the supplied export.

The population is the corresponding regression estimation sample. The matching regression files describe the same fits and overlapping patient groups and sensitivity samples. Comparisons may be absent when fitting fails; absence is not a non-significant result. The Poisson special case places negative-binomial dispersion on a boundary, so these are software-reported comparisons.

Controls:

These are model-level test statistics and p-values, without patient or practice identifiers. In rounded-count companions, n_obs is replaced by n_obs_midpoint6. Test statistics and p-values are unchanged. These results relate to the same models and samples as the regression estimates.


5. INTRACLASS CORRELATION COEFFICIENTS

Context:

These files estimate the proportion of variation in weekly hospital-use rates attributable to differences between practices. Gaussian random-intercept models are fitted without adjustment and with a linear week trend. One row is an outcome/model combination, using available practice-week observations. Pre-COVID analyses use admissions only.

Variables:

- outcome: Hospital-use rate and patient-population identifier.
- model: mdl_crude for the intercept-only model, or mdl_week_adj for the model with a linear week trend.
- icc: Between-practice variance divided by the sum of between-practice and within-practice variances.
- variance_between: Estimated between-practice random-intercept variance.
- variance_within: Estimated residual within-practice variance.
- b_week: Estimated change in the outcome rate per additional week, in the week-adjusted model.
- se_week: Standard error of the weekly-trend coefficient.
- n_obs_midpoint6: Midpoint-six-rounded number of estimation practice-week observations.
- n_practice_midpoint6: Midpoint-six-rounded number of distinct contributing practices.
- error: Stata error code for an unsuccessful fit; otherwise missing.

Missing estimates do not mean zero. Model degrees of freedom are not included in the supplied export.

These models use the same weekly practice rates as the trajectory figures and contribute population information related to Table 2 and the count models. Patient groups and cohorts share practices. The ICC models are separate descriptive fits, not the Poisson/negative-binomial association models.

Controls:

Only fitted statistics and model sample sizes are exported, without patient or practice identifiers. Observation and practice counts are midpoint-six rounded using ceiling(N / 6) × 6 − 3 for positive counts. ICCs, variances and week coefficients retain their fitted numerical values. The supplied exporter applies no additional low-count suppression or minimum-sample filter.


6. WEEKLY TRAJECTORY DATA FOR HOSPITAL-USE FIGURES

Context:

These files support figures of weekly hospital-use trends. Each row summarises practice rates for one cohort, week and outcome, including the patient group encoded in the outcome name. Each practice contributes events divided by the corresponding population denominator. The summaries describe variation across practices, not a pooled national rate; repeat events are counted.

Variables:

- cohort: Winter cohort identifier.
- week_number: Weekly interval from 1 to 20, starting on 1 October; not an ISO calendar week.
- outcome: Hospital-use rate identifier, including admission type, any ACSC restriction and patient population.
- mean: Arithmetic mean of the practice rates for the specified week and outcome.
- sd: Standard deviation of the practice rates for the specified week and outcome.
- median: Median (50th percentile) of the practice rates for the specified week and outcome.
- q1: 25th percentile of the practice rates for the specified week and outcome.
- q3: 75th percentile of the practice rates for the specified week and outcome.
- iqr: Interquartile range: the 75th percentile minus the 25th percentile.
- p10: 10th percentile of the practice rates for the specified week and outcome.
- p20: 20th percentile of the practice rates for the specified week and outcome.
- p30: 30th percentile of the practice rates for the specified week and outcome.
- p40: 40th percentile of the practice rates for the specified week and outcome.
- p50: 50th percentile of the practice rates for the specified week and outcome.
- p60: 60th percentile of the practice rates for the specified week and outcome.
- p70: 70th percentile of the practice rates for the specified week and outcome.
- p80: 80th percentile of the practice rates for the specified week and outcome.
- p90: 90th percentile of the practice rates for the specified week and outcome.
- prop_zero: Proportion of contributing practices whose value is zero.
- n_practices_midpoint6: Midpoint-six-rounded number of practices with a nonmissing rate for the point.

Rates are events per patient per week, without a per-1,000 or per-10,000 multiplier.

These are the same populations summarised over winter in Table 2 and analysed in the models. Weeks, patient groups, cohorts and main/sensitivity samples overlap. Repeated summaries or differences between related outputs may reveal additional information.

Controls:

The files contain distributions across practices, without identifiers or individual practice records. Contributing-practice counts are midpoint-six rounded. The trajectory exporter summarises its weekly rate inputs without an additional rounding step for the rate statistics; a rounded practice-count column does not mean the rates were calculated from rounded event counts.


7. PAIRWISE EXPOSURE CORRELATIONS

Context:

These files report Spearman correlations between candidate practice-level exposures within each cohort. Each practice contributes one record. One row is one unique pair of predictors; reversed pairs and self-correlations are excluded. Categorical region/rurality variables are represented by indicators, and all-missing/constant variables are omitted.

Variables:

- exposure_1: Identifier for the first predictor in the pair.
- exposure_1_label: Readable name for the first predictor.
- exposure_2: Identifier for the second predictor in the pair.
- exposure_2_label: Readable name for the second predictor.
- correlation: Pairwise-complete Spearman correlation, from -1 to 1 where estimable.
- absolute_correlation: Absolute value of the Spearman correlation.
- n_practices: Exact number of practices with nonmissing values for both predictors.

The exposures come from the same overall-practice data as Table 1 and model preparation. Pairs share practices and are related to the VIF diagnostics, although VIF uses a common complete-case sample. Overlapping sample counts across these files, other exposure summaries and earlier releases can allow additional information to be inferred.

Controls:

The files contain correlation coefficients and supporting sample counts, without identifiers or individual practice values. Correlations and n_practices are not rounded in the supplied long-format exporter. It omits all-missing or constant predictors but applies no separate minimum-support filter or low-count suppression.


8. VARIANCE INFLATION FACTORS

Context:

These files assess collinearity among predictors selected for the mutually adjusted analysis. They use one common sample of practices with complete data on all selected predictors. Each row concerns one predictor, regressed on the remaining predictors in an auxiliary linear model.

Variables:

- cohort: Winter cohort identifier.
- exposure: Predictor column used in the diagnostic regression.
- exposure_label: Readable predictor name.
- r_squared: R-squared from regressing this predictor on the remaining predictors; not hospital-use model R-squared.
- vif: Variance inflation factor: 1 / (1 - r_squared).
- n_practices_midpoint6: Rounded number of practices in the common complete-case diagnostic sample.

Predictor rank and regression degrees of freedom are not included in the supplied export.

The predictors and practices overlap with Table 1, correlations and model inputs. The sample can differ from the pairwise correlation and outcome-model samples. Related results and counts may allow information to be inferred from overlapping samples.

Controls:

Only aggregate diagnostics are exported, without patient or practice identifiers. The contributing-practice count is rounded using roundmid_num(). VIF and R-squared values retain their calculated values. The calculation requires more complete practices than predictor columns and stops for constant predictors; these are mathematical feasibility checks. No separate low-support suppression is applied in the supplied code.


9. SAMPLE FLOW: PRACTICES INCLUDED AND EXCLUDED

Context:

These files show practice selection for each winter cohort. Each row is an ordered eligibility/exclusion step, including practices excluded for fewer than 1,000 registered patients and, in the consultation-sensitivity analysis, low consultation rates. Counts refer to practices, not patients. The first row gives the starting sample and the final row the retained sample.

Variables:

- Description: Eligibility/exclusion step and whether it was applied or skipped.
- N: Exact number of distinct practices remaining after the step, in raw-count files.
- removed: Previous exact retained count minus the current retained count; zero in the starting row.
- N_midpoint6: Midpoint-six-rounded number of practices remaining, in rounded-count files.
- removed_derived: Previous rounded retained count minus the current rounded retained count; not an independently rounded exclusion count.

Raw-count files contain Description, N and removed; rounded companions contain Description, N_midpoint6 and removed_derived. The starting exclusion count is zero.

These totals describe the source populations for Tables 1/2, ICCs, trajectories, correlations and models; individual analyses may use fewer practices because of missing data or eligibility. Main and consultation-sensitivity samples overlap, as do cohorts. Subtraction across raw/rounded companions and related totals can reveal small exclusion counts.

Controls:

The files contain practice counts at selection steps, without identifiers, individual practice records or consultation histories. In rounded companions, retained counts are midpoint-six rounded and exclusions are derived by subtracting successive rounded totals. This preserves arithmetic consistency on the rounded scale; a displayed exclusion can differ from the exact number removed. In raw companions, N and removed remain exact. The supplied exporter applies no additional suppression of small exclusion counts.
