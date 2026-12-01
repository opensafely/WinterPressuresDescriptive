OpenSAFELY output checking descriptions
Updated: 1 December 2026
Project: Practice characteristics, patient case-mix and winter hospital use
Workspace: winter-pressures-descriptive-v4

HOW TO USE THIS FILE

This is a plain-text document saved with an .md extension. Copy the Context and Controls paragraphs for the relevant output type into the corresponding Airlock fields. Column definitions are part of Context. Keep files with different controls in separate groups, or identify the controls for each version explicitly.

This file covers eight output types: Table 1, Table 2, regression estimates, likelihood-ratio tests, ICCs, weekly trajectories, pairwise correlations and VIFs. The Table 1, Table 2, regression, LR-test and trajectory dictionaries match the uploaded examples. The ICC, pairwise-correlation and VIF descriptions use the supplied scripts. Where a current example or required model metadata was not supplied, that limitation is identified rather than filled with an assumed value. Replace filename placeholders with the files actually selected for the request.

AUTHOR CHECKS BEFORE COPYING — DO NOT PASTE THIS SECTION

Confirm the workspace and run/commit. The older output-check form refers to v3; this draft uses the current v4 workspace. Do not state that only the data changed if the codelists, adjustment set, exposures, or pre-COVID outcome coverage also changed.

The examples are used to establish schemas, not to supply production population totals. Use the contributing-practice counts in the actual server files. For model outputs, add the distinct contributing-practice count and degrees of freedom for each fit or model specification. Neither is present in the uploaded regression or likelihood-ratio-test CSVs. n_obs counts practice-week observations and cannot substitute for the number of distinct practices or patients.

The uploaded model examples retain the older broad mdl_max_adj covariate set; the newer registry instead specifies age/sex plus IMD1. Select the matching adjustment paragraph before copying. Every uploaded regression and likelihood-ratio-test example has a name ending in sensitivity_consultation. The value main in analysis and subgroup_main in a filename refer to the whole patient population, not to the main dataset variant. Use the sensitivity description for those examples.

The supplied output-check form describes a project approach allowing unrounded rate distributions when every percentile group has at least five contributing observations, with more than 25 observations for quintiles, more than 50 for deciles and more than 500 for percentiles. This is recorded below as the approach in that form, not as a universal rule verified in the public documentation. Confirm its current applicability with the output checkers. Table 1 also contains 0.5th and 99.5th percentiles, so a decile threshold alone cannot establish adequate support for those tails. Use actual nonmissing practice counts before rounding to assess support.

The public disclosure-control page checked on 1 December 2026 states suppression of patient counts of seven or fewer followed by rounding counts to the nearest five. It also describes midpoint-six rounding for particular rate outputs. Explain the midpoint-six method actually used here and confirm the applicable release approach; do not claim that a filename or suffix alone establishes compliance. A practice count is a count of organisations, not a patient numerator.

The uploaded rounded Table 1 and Table 2 examples include small practice strata. The supplied table functions apply the more-than-50-practices filter in the unrounded branch, not in the rounded branch. Do not describe that filter as applying to both versions. The CMS mean was previously carried unchanged into an mp6-named alias, so do not describe CMS scores as integer-rounded.

Confirm the actual population exclusions from the flow output. The latest cleaning example supplied in this conversation sets exclude_small_practices = FALSE; do not add a blanket minimum list size of 1,000 to these descriptions without checking the production run. Confirm the CMS age restriction and missing-score handling from the current aggregation code.

Confirm cumulative subgroup denominators from the current cleaning code. An earlier version divided cumulative outcomes by baseline whole-practice list_size for all outcomes. Do not describe a cumulative subgroup value as admissions per subgroup patient unless its denominator is the subgroup population. Weekly subgroup measure denominators and cumulative baseline denominators are different quantities.

The current regression exporter adds R-squared and predicted-rate fields, which are defined in section 3 below. The newly uploaded per-model negative-binomial CSV confirms all nine new fields. They are absent from the older 24-column combined CSV examples. Confirm that regenerated combined model_output files retain them after aggregation and output redaction. These additions do not add unique-practice counts or degrees of freedom.

For the ICC, pairwise-correlation and VIF files, check current production headers against the supplied source. Complete the marked model-size fields before using those sections. The uploaded trajectory example still contains pre-COVID EC rows; the intended APC-only pre-COVID pipeline and this particular export should not be described as identical. If those rows are excluded from the release, use the corresponding scope sentence below. These notes do not assert that any output has already been approved for release.


SHARED COHORT AND VARIABLE KEY

precovid: cohort start 1 October 2018, winter 2018/19.
postcovid1: cohort start 1 October 2022, winter 2022/23.
postcovid2: cohort start 1 October 2023, winter 2023/24.
postcovid3: cohort start 1 October 2024, winter 2024/25.

The supplied outcome pipeline checks 20 weekly intervals beginning at cohort start. Consultation exposures cover the preceding 12 monthly intervals. Baseline patient characteristics are assessed at cohort start. The current analysis plan excludes pre-COVID A&E outcomes and retains hospital-admission outcomes. Older exported files can still contain EC rows; identify the scope of the file actually selected for release.

main: the whole registered patient population contributing to the outcome measures.
sub_asth / sub_asthma: patients living with asthma.
sub_copd: patients living with chronic obstructive pulmonary disease.
sub_diab / sub_diabetes: patients living with diabetes.
sub_htn / sub_hypertension: patients living with hypertension.
sub_sevmh / sub_sev_mental_ill: patients living with severe mental illness.

These patient groups overlap: one patient can contribute to more than one group. They are not mutually exclusive categories whose counts or rates should be added together. Angina is an outcome-condition code in these files, not an additional patient-group identifier.

apc: hospital admissions. apc_unpl: unplanned admissions. apc_plan: planned admissions. ec: A&E attendances. acsc: ambulatory care sensitive condition. any: the composite ACSC definition used for the specified run. Individual condition identifiers include asthma (asth), COPD (copd), hypertension (htn), diabetes (diab) and angina (ang). Use the study codelist version for that run to identify the composite's constituent conditions.

Practice-level rates count events and can include repeated events in the same patient. They are not necessarily probabilities or proportions of patients experiencing an event. In the supplied tables, case-mix fractions and consultation/hospital-use rates are stored without display multipliers. Multiply case-mix fractions by 100 for percentages and rates by the chosen population unit only when preparing figures or manuscript tables. Do not apply those multipliers to practice counts, list sizes or CMS scores.

In model filenames, exposure_practice groups region, practice rurality, list size and consultation rate. exposure_case_mix1 groups age, sex and ethnicity exposures. exposure_case_mix2 groups the remaining case-mix exposures. exposure_all identifies the mutually adjusted predictor set. subgroup_all in a combined model filename collects patient-population analyses and is not an additional clinical patient group. Cohort and analysis fields inside the file identify the contributing analyses.

The practice strata beginning strata_ are defined from the overall practice population. They identify practices in the upper quartile of female proportion, most-deprived-quintile proportion, obesity proportion, current-smoking proportion, under-five proportion, age-80-plus proportion, or urban-conurbation residential proportion. strata_eth_non_white_above_p75 identifies practices with white ethnicity proportion at or below the cohort's 25th percentile. These strata overlap, and ties may mean they contain more than exactly one quarter of practices.

In all descriptions below, related outputs should be assessed together. The same practices and patients contribute across characteristics, strata, outcomes, adjustment models, sensitivity datasets and cohorts. Region, rurality, practice strata and patient groups are different classifications. The outputs are not independent datasets, and overlapping summaries should not be interpreted as disjoint population totals.


1. TABLE 1: PRACTICE CHARACTERISTICS AND PATIENT CASE-MIX

Suggested filegroup: Table 1 — practice characteristics and case-mix

Files:
output/table1/table1-cohort_{cohort}.csv
output/table1/table1-cohort_{cohort}-midpoint6.csv
Sensitivity versions add _sensitivity_consultation after the cohort identifier.

Example checked: table1-cohort_postcovid3-midpoint6.csv.

Context:

These files summarise the distribution of practice-level characteristics and patient case-mix for the cohort in each filename. Patient records are first aggregated within practices. The reported means and percentiles then describe variation between practices, with each contributing practice supplying one value for a characteristic. They do not describe the distribution of individual patient values and are not weighted national patient averages.

Baseline characteristics are assessed at cohort start. Monthly consultation rates describe the preceding 12 months; their mean is the arithmetic average of the monthly rates available for that practice and population. The files support Table 1 and interpretation of the practice exposures used in the hospital-use models.

One row is one combination of characteristic, subcharacteristic and strata. Overall summarises all contributing practices. Region and rurality labels identify groups of practices. strata_ labels identify overlapping practice strata defined from overall case-mix. sub_ strata identify descriptive case-mix summaries within the named patient group across practices. These subgroup rows are not an additional set of practice-level regression exposures.

The statistical sample for a row is the practices with a nonmissing value for that characteristic in that stratum. Its rounded size is reported in n_practices_midpoint6. Counts can vary across characteristics, including the mean CMS, because availability and eligibility differ. The same practice can contribute to several rows.

Column definitions:

characteristic: broad variable family: age, sex, ethnicity, imd, rurality, carehome, smoking, obesity, cons, list or cms.
subcharacteristic: category or statistic within the variable family. For binary characteristics, True identifies the positive category. For age, 80 denotes age 80 years or older. missing denotes missing recorded information.
strata: Overall, a practice region/rurality group, an overlapping practice stratum beginning strata_, or a patient-group summary beginning sub_.
n_practices_midpoint6: number of practices contributing a nonmissing value to this row, midpoint-six rounded. This is not the number of patients and should not be used to reconstruct exact subgroup sizes.
mean_midpoint6: arithmetic mean of the contributing practice-level values in the rounded-input version.
sd_midpoint6: standard deviation of those practice-level values.
median_midpoint6: median, or 50th percentile.
q1_midpoint6: 25th percentile.
q3_midpoint6: 75th percentile.
iqr_midpoint6: q3 minus q1.
p10_midpoint6, p20_midpoint6, p30_midpoint6, p40_midpoint6, p50_midpoint6, p60_midpoint6, p70_midpoint6, p80_midpoint6 and p90_midpoint6: the corresponding 10th through 90th percentiles. p50 and median describe the same percentile.
p0_5_midpoint6, p1_midpoint6 and p5_midpoint6: 0.5th, 1st and 5th percentiles.
p95_midpoint6, p99_midpoint6 and p99_5_midpoint6: 95th, 99th and 99.5th percentiles. In the example, these tail columns are populated for Overall and patient-group summaries and are missing in other practice strata.
mad_midpoint6: median absolute deviation, a measure of dispersion. The modelling pipeline standardises numeric exposures as (value minus cohort median) divided by R's mad(value). With R's default mad settings, this includes its consistency multiplier. One standardised exposure unit therefore means one MAD as calculated by that function, not one ordinary standard deviation.

In unrounded files, the corresponding statistical names omit _midpoint6. The n_practices_midpoint6 field retains its rounding suffix. The suffix on a summary describes its input/processing branch; it does not mean the displayed mean, SD or percentile was itself rounded to an integer multiple of six. There is no prop_zero column in the uploaded Table 1 example. Minimum and maximum columns are not included.

Interpretation of characteristic values:

age, sex, ethnicity, imd, patient residential rurality, carehome, smoking, obesity and individual cms-condition rows describe proportions within a practice and the relevant patient population, using the corresponding measure denominator. IMD 1_most denotes the most deprived quintile and 5_least the least deprived quintile. A rurality characteristic describes patients' residential rurality; the Rural/Urban labels in strata classify practices.
cons with a month label: consultations per patient in that month of the pre-winter exposure period. cons with mean: the practice's mean monthly consultation rate. These are contact rates and can exceed one.
list with size: baseline registered population size for the population being summarised, using the rounded list-size input selected by the Table 1 script.
cms with mean: the mean patient-level Cambridge Multimorbidity Score among the eligible patients within each practice. Its units are score per eligible patient, not a percentage or a prevalence of multimorbidity. Other cms rows refer to individual condition indicators. The exact score definition, eligible age range and handling of missing scores follow the aggregation code for the run.

Controls — rounded-input files:

The files contain distributions across practices, without patient or practice identifiers or individual practice records. In the supplied cleaning code, count inputs used for mp6 rates are midpoint-six rounded before those rates are summarised. For positive x, the implemented method is ceiling(x / 6) multiplied by 6 minus 3; zero remains zero in roundmid_num(). For example, counts 1–6 map to 3 and counts 7–12 map to 9. Rates are calculated from the relevant rounded numerator and denominator. Practice counts in n_practices_midpoint6 use the same rounding basis.

CMS means are carried through as continuous scores rather than rounded patient counts. Monthly consultation rates are calculated from their rounded monthly counts and denominators and are then averaged. List-size summaries use the rounded list-size input. The _midpoint6 suffix must therefore be interpreted separately for each type of value.

The rounded branch in the supplied Table 1 function does not apply the more-than-50-practices filter used in the unrounded branch. Release assessment must use the actual contributing practices, the underlying patient counts and the tail-percentile support for the selected rows. Overlapping practice strata, patient groups and repeated requests must be considered together when checking secondary disclosure.

Controls — alternative paragraph for unrounded-rate files:

The files contain distributions across practices rather than individual practice values. In the supplied unrounded-table code, rows are retained only where the actual number of nonmissing contributing practices is greater than 50. Practice counts are then reported as n_practices_midpoint6. Rate and proportion summary statistics use unrounded values; baseline list-size summaries still use the rounded list-size input selected by the Table 1 script. The approach in the supplied output-check form is to require at least five contributing observations within every reported percentile group. Its stated thresholds are more than 25 for quintiles, more than 50 for deciles and more than 500 for percentiles. The finer tail percentiles in this file require a separate support check; the more-than-50 filter alone does not demonstrate that requirement. This paragraph should be used only after that approach and the actual tail support have been confirmed for the request.

Generating code:
analysis/table1/table1.R
analysis/table1/fn-*.R, including create_table1(), the subgroup table function and add_strata_vars()
analysis/dataset_clean/fn-redact.R and the patient-aggregation function for CMS
analysis/utility.R, including summarise_dist() and roundmid_num()


2. TABLE 2: DISTRIBUTIONS OF PRACTICE-LEVEL HOSPITAL USE

Suggested filegroup: Table 2 — hospital-use summaries

Files:
output/table2/table2-cohort_{cohort}.csv
output/table2/table2-cohort_{cohort}-midpoint6.csv
Sensitivity versions add _sensitivity_consultation after the cohort identifier.

Example checked: table2-cohort_postcovid1-midpoint6.csv.

Context:

These files describe variation between practices in hospital-admission and A&E-attendance rates during the winter cohort identified in each filename. Outcomes include all, unplanned and planned admissions, A&E attendances, and the specified ACSC outcomes. The current pre-COVID pipeline includes admission outcomes only. The files support Table 2 and comparisons of practice-level hospital use across patient groups and practice strata.

The statistical unit is a practice. One row is one outcome_name within a strata group. Each practice contributes its own mean weekly rate or cumulative follow-up rate before the distribution across practices is calculated. These are summaries of practice rates, not a national rate obtained by pooling all events and denominators.

Patient-group outcomes count all relevant hospital use among patients in that group. For example, all-cause admissions among patients with asthma are different from admissions matching an asthma-specific diagnosis codelist. The acsc and acsc_condition fields identify diagnosis-restricted outcomes separately.

For weekly mean outcomes, the practice-week rate uses the corresponding whole-population or patient-group measure denominator. For cumulative outcomes, the denominator is the baseline population selected by the cleaning calculation for that outcome. The denominator must be specified correctly for the submitted run; it cannot be recovered from this summary CSV alone. Events can recur in the same patient, so rates are not the proportion of patients hospitalised.

The sample for each summary is the practices with a nonmissing value for that outcome in the given stratum. n_practices_midpoint6 gives its rounded size. Patient groups and practice strata overlap and share the study population with Table 1, the weekly trajectory summaries and the models.

Column definitions:

outcome_name: complete identifier combining outcome, patient group, practice-level time summary and rounding branch.
group: main for the whole patient population, or sub_asth, sub_copd, sub_diab, sub_htn or sub_sevmh for the relevant patient group.
source: apc for admissions or ec for A&E attendances. This field has a different meaning from the software-source column in the regression outputs.
apc_plan_status: all, planned or unplanned for admission outcomes; missing for A&E outcomes.
acsc: whether the outcome is restricted using an ACSC diagnosis definition.
acsc_condition: any for the composite, or a condition identifier such as asth, copd, diab, htn or ang; missing for outcomes without an ACSC restriction.
stat: mean for the practice's mean weekly rate across follow-up, or cumu for its cumulative follow-up rate.
midpoint6: whether the outcome identifier refers to the rounded-input rate branch.
strata: Overall, a practice region, a practice rurality group, or an overlapping practice stratum beginning strata_. Patient group is recorded separately in group.
n_practices_midpoint6: midpoint-six-rounded number of contributing practices for the row.
mean_midpoint6 and sd_midpoint6: mean and standard deviation across the contributing practice-level outcome values.
median_midpoint6: median across practices.
q1_midpoint6, q3_midpoint6 and iqr_midpoint6: 25th percentile, 75th percentile and their difference.
p10_midpoint6, p20_midpoint6, p30_midpoint6, p40_midpoint6, p50_midpoint6, p60_midpoint6, p70_midpoint6, p80_midpoint6 and p90_midpoint6: corresponding deciles across practices.
prop_zero_midpoint6: proportion of contributing practices whose summarised outcome value is zero. This counts practices, not patients, and reflects the outcome-processing branch.

For a row with stat = mean, mean_midpoint6 is the mean across practices of their mean weekly rates; median_midpoint6 is the median across practices of those mean weekly rates. For stat = cumu, the outer statistics instead summarise cumulative practice rates. These two meanings of mean should not be confused.

Rates in the supplied pipeline are unscaled events per denominator patient, per week for stat = mean and across follow-up for stat = cumu. Later multiplication by 1,000 or 10,000 is a display conversion. The uploaded Table 2 has no MAD, minimum, maximum or additional tail-percentile columns. Unrounded versions omit _midpoint6 from the distribution-statistic names but retain n_practices_midpoint6.

Controls — rounded-input files:

Only aggregated distributions are exported. No patient or practice identifiers are included. Weekly mp6 rates are calculated from rounded count inputs before the practice-level weekly means and across-practice summaries are calculated. The cumulative mp6 calculation in the supplied cleaning code first totals the raw weekly event counts for a practice and outcome, rounds that total once, and divides by the selected rounded baseline denominator. This differs from summing individually rounded weekly counts. n_practices_midpoint6 is a rounded contributing-practice count.

The summary statistics themselves are not integer-rounded counts merely because their names end in _midpoint6. The rounded table branch does not apply the unrounded branch's more-than-50-practices filter. Review the support for each released stratum and outcome, and assess related tables and patient groups together for secondary disclosure.

Controls — alternative paragraph for unrounded-rate files:

The supplied unrounded-table function retains rows only where more than 50 practices contribute nonmissing values. Practice counts are midpoint-six rounded; the rate-distribution statistics remain on the unrounded-rate scale. The supplied output-check form describes a minimum of five practice-level observations within each reported percentile group, including more than 50 observations for deciles. Apply this description only where the relevant approach has been confirmed and its support condition is met for the actual submitted rows. It does not establish a universal patient-level suppression exception.

Generating code:
analysis/table2/table2.R and analysis/table2/fn-*.R
analysis/dataset_clean/fn-*.R: preprocess_measure() and redact()
analysis/utility.R, including summarise_dist() and roundmid_num()


3. REGRESSION ESTIMATES

Suggested filegroups: regression estimates, separated by dataset variant and optionally by patient population and exposure group.

Files:
output/make_output/model_output-{cohort}-subgroup_{analysis}-exposure_{exposure_group}.csv
output/make_output/model_output-{cohort}-subgroup_{analysis}-exposure_{exposure_group}-midpoint6.csv
Consultation-sensitivity files are generated under output/make_output/sensitivity_consultation/ in the supplied action generator.

Examples checked: model_output-postcovid1-subgroup_main-exposure_practice(1).csv and its midpoint6 companion use the older combined format. The current R-squared and predicted-rate additions were checked against the saved updated regression_model_r2.do and the new model_output_negbin-cohort_postcovid3-sub_sevmh-practice_region-apc_plan_acsc_any.csv. The latter is a per-model export with 26 columns, including all nine new fields. The upload suffix (1) on the older files is not part of the pipeline's intended filename.

The per-model source files are output/model/model_output_poisson-{name}.csv and output/model/model_output_negbin-{name}.csv. They carry the fitted model fields directly, without the extra name, cohort, analysis, exposure, outcome, model_type and source columns added by the older combining pipeline. For per-model files, those identifiers are obtained from the filename and model family. Use the same statistical-field definitions, but list only columns actually present in the selected raw or combined filegroup.

Context:

These files contain mixed-effects Poisson and negative-binomial regression estimates for associations between practice characteristics or overall practice patient case-mix and winter hospital-use event counts. Models use repeated weekly observations within practices, with a practice random intercept and the log of the corresponding population denominator as an offset. The offset permits interpretation of exposure coefficients as incidence rate ratios. The practice, rather than the individual patient, is the unit at which the exposures are defined.

The analysis field identifies the patient population contributing to the outcome and denominator. Subgroup models retain overall-practice exposures in the supplied analysis registry. Patient-group case-mix summaries in Table 1 are descriptive. Pre-COVID analyses include admission outcomes only. Main-dataset and consultation-sensitivity results are distinguished by the run identifier and dataset location, not by analysis = main.

Numeric exposures are centred on the cohort median and divided by the cohort MAD in the preparation code. An IRR therefore corresponds to a one-MAD increase in a numeric practice exposure. Region and practice rurality are categorical; their reference categories in the supplied preparation code are East and Urban conurbation, respectively.

mdl_crude contains the exposure without the additional adjustment variables. mdl_age_sex uses the registry's age/sex core covariates: proportions aged under five and age 80 or older and female proportion, except that age-exposure models omit the age covariates and sex-exposure models omit the sex covariate. mdl_max_adj adds the other covariates specified in the registry for that run. In the uploaded examples these include region, practice rurality, white ethnicity proportion, most-deprived-quintile proportion, current-smoking proportion, care-home proportion, obesity proportion and consultation rate, with the exposure or its overlapping adjustment variable excluded. Omitted terms are identified separately in term. If mdl_mut_adj is present, it fits the exposure set specified together in the registry; the uploaded examples do not contain that model.

Alternative adjustment sentence for files regenerated using the newer age/sex-plus-IMD registry: mdl_max_adj adds only the proportion in the most deprived IMD quintile to the core adjustment set, and no additional IMD covariate is included where deprivation is itself the exposure. Use this sentence in place of the older broad-adjustment description only for files fitted with that newer specification.

One row is a term within a named analysis, model family and adjustment model, or a placeholder identifying a failed fit. Repeated model-level diagnostics across terms do not represent additional observations or independent model fits.

The current exporter also calculates two variance-based R-squared measures and marginal predicted rates from the existing fitted models. These are post-estimation additions; they do not change the exposure specification, adjustment variables, offset or random-intercept model. R-squared values are model-level quantities repeated across the term rows for a fit. Predicted-rate pairs are associated with the relevant exposure term and contrast.

Model sample information:
n_obs or n_obs_midpoint6 reports the number of practice-week observations in the estimation sample, not a patient count. Unique contributing practices and model degrees of freedom must accompany this group: [insert or attach the model-specific practice counts and degrees of freedom from the production fits; these fields are not exported in the supplied examples]. Missing observations and outcome-specific eligibility can change the estimation sample between fits.

Column definitions:

name: unique analysis identifier including cohort, patient population, exposure, outcome and any dataset-variant suffix.
cohort: cohort identifier.
analysis: main or the patient-group identifier.
exposure: exposure variable or registry exposure-set identifier.
outcome: hospital-use count-outcome identifier and patient population.
model_type: poisson or negbin.
model: adjustment-model identifier, such as mdl_crude, mdl_age_sex or mdl_max_adj.
term: exported predictor, factor category, ancillary parameter, reference/omitted marker, intercept where retained, or MODEL_FAILED.
irr: exponentiated fixed-effect estimate for a numeric exposure, covariate or nonreference factor category. An IRR above one denotes a higher fitted event rate and below one a lower rate for the defined contrast.
lci and uci: lower and upper 95% confidence limits for that term on the exported scale.
se_coef: standard error supplied by Stata's coefficient table on the exported scale. For exponentiated predictor rows, this is an IRR-scale standard error, not the standard error of the log IRR.
p_value: reported coefficient-test p-value, where available.
ri_variance: estimated between-practice random-intercept variance on the log-rate scale.
ri_se: exported standard error for that variance estimate.
ri_lci and ri_uci: exported lower and upper confidence limits for the random-intercept variance, where available.
ri_lb and ri_ub: exp(-1.96 times the square root of ri_variance) and exp(+1.96 times the square root of ri_variance). These describe an approximate central 95% multiplicative range of practice random effects relative to a zero-random-effect practice. They are not confidence limits for the variance or for an exposure IRR.
n_obs: exact practice-week estimation-observation count in the unsuffixed example.
n_obs_midpoint6: midpoint-six-rounded version of that observation count in the rounded-count companion.
aic and bic: Akaike and Bayesian information criteria for the fitted model. Lower values favour a model relative to other comparable fits, subject to a common outcome and estimation sample.
source: software source of the extracted estimates, Stata in these examples; not the APC/EC outcome source.
error: Stata error code for a failed fit, otherwise missing. A MODEL_FAILED row is a diagnostic placeholder, not an estimated association.
r2_marginal: variance-based R-squared attributed to the fixed predictors, using the Nakagawa lognormal approximation implemented in the exporter. This is not McFadden's pseudo-R-squared or an ordinary linear-model R-squared on the outcome scale.
r2_conditional: the corresponding variance-based R-squared attributed to the fixed predictors together with the practice random intercept.
rate_reference: marginal model-predicted event rate at the reference exposure setting, in events per denominator patient per week.
rate_comparison: marginal model-predicted event rate at the comparison exposure setting, in the same units.
rate_reference_se: standard error of rate_reference obtained from the margins variance-covariance matrix.
rate_comparison_se: standard error of rate_comparison from that same matrix.
rate_pair_cov: covariance between the jointly estimated reference and comparison rates. This allows uncertainty for their difference to account for the correlation between the two predictions.
rate_reference_level: text label identifying the reference exposure setting, such as Median for a numeric exposure or the fitted reference category for a categorical exposure.
rate_comparison_level: text label identifying the comparison exposure setting, such as Median + 1 MAD or the relevant nonreference category.

How the new statistics are calculated:

For numeric exposures, the exporter sets the standardised exposure to 0 and 1, corresponding to the cohort median and median plus one MAD. For categorical exposures such as region and rurality, it predicts at the fitted reference category and the relevant estimable comparison category. The helper identifies the reference from the fitted model and obtains the category predictions jointly.

The predicted rates are calculated using margins with predict(mu marginal nooffset). The practice random effect is integrated out, so these are marginal predictions rather than predictions for an identified practice or estimates conditional on a zero random effect. Other predictors remain at their observed values, and predictions are averaged over the model's estimation practice-week records. This is an average over those records, not a patient-weighted national rate. Removing the population offset gives the expected event rate for a unit denominator. No per-1,000 or per-10,000 scaling is applied in the exported rate fields.

The exporter retains the two rates and their uncertainty rather than a final absolute difference. A later pipeline can calculate the absolute excess event rate as rate_comparison minus rate_reference. Its variance is rate_comparison_se squared plus rate_reference_se squared minus twice rate_pair_cov. For example, an approximate 95% confidence interval can be calculated from that difference and its standard error before applying the chosen population multiplier. The two rates should not be treated as statistically independent. These are event-rate differences, not differences in individual-patient risk.

For R-squared, let V_fixed be the variance of the fixed linear predictor excluding the offset, V_practice the fitted practice-intercept variance, and V_observation the distribution-specific variance approximation. The exporter calculates r2_marginal = V_fixed / (V_fixed + V_practice + V_observation), and r2_conditional = (V_fixed + V_practice) / (V_fixed + V_practice + V_observation). It uses V_observation = log(1 + 1 / mu + alpha), with alpha = 0 for Poisson and the fitted NB2 dispersion for negative binomial. mu is the mean expected weekly event count at the observed denominators, integrating over the practice random intercept. Thus the offset is excluded from the predictor variance but contributes to the expected-count calculation. These quantities are approximations on the model's link/variance-decomposition scale.

Missing values in the new columns have specific meanings. R-squared remains missing when its calculation is unavailable, including a failed convergence/variance check or unsupported negative-binomial dispersion. Predicted-rate fields are populated for eligible estimable exposure contrasts, rather than every exported term. They are generally missing for adjustment-covariate-only rows, ancillary parameters, categorical reference rows, omitted terms, failed fits, or unsuccessful margins calculations. Missing does not mean a zero rate or no association. No separate rate-confidence-limit or absolute-difference columns are directly exported by this version.

Important term-specific interpretation: if term = _cons is retained in a mutually adjusted export, its exponentiated estimate is the fitted baseline event rate at reference/zero-valued predictors and a zero practice random effect, rather than an exposure IRR. The uploaded examples do not contain those intercept rows. The supplied negative-binomial exports also contain lnalpha rows. For those rows, irr, lci, uci and se_coef hold the log-dispersion parameter and its uncertainty as exported, rather than an incidence rate ratio. Interpret them by term, not by the generic column heading. Reference categories can have IRR = 1 without estimated confidence limits. Omitted terms and failed fits can have missing estimates. A blank, NA, period or Stata extended missing marker such as .b is not a zero estimate or zero p-value.

Controls:

The files contain model coefficients and model-level diagnostics from aggregated practice-week analyses, without patient or practice identifiers. The models are estimated from the analytic counts and denominators before output rounding. Midpoint-six rounding of n_obs is a disclosure-control step on an exported count; it does not mean the model was refitted using rounded counts.

Comparison of the uploaded paired versions shows that their shared numerical results are unchanged. The rounded companion replaces n_obs with n_obs_midpoint6; IRRs, confidence limits, variance parameters, test results and information criteria retain the fitted numerical values. Do not describe all numerical model outputs as rounded. For a release using the rounded-count version, use its count description and review it together with the matching model-size supplement.

The new R-squared values and predicted rates are aggregate post-estimation statistics from those same fits. They are not observed patient/practice records or raw event counts and are not scaled to a per-10,000 unit in the exporter. Their standard errors and joint covariance describe estimation uncertainty. Do not apply patient-count integer rounding to these fields merely because they are added to a midpoint6-named output. Confirm that the combining/output script preserves their definitions and records missing calculations appropriately. Review the predictions using the same estimation-sample and model-complexity information as the IRRs.

Assess estimation sample size, distinct contributing practices and parameters/degrees of freedom for each model, including the more restricted sensitivity and patient-group fits. The model estimates, random-effect summaries and diagnostics relate to the same fits and populations as the LR-test files and descriptive tables. Where exact-count companions or earlier releases exist, assess them jointly for differencing risk. Do not imply that failed fits, ancillary parameters or reference rows are ordinary exposure estimates.

Additional sentence for consultation-sensitivity files:
These analyses use the consultation-sensitivity dataset produced by the project's sensitivity-cleaning script. They are a separate dataset variant from the main analyses. The exact exclusion rule and the resulting retained-practice counts are documented in the accompanying sensitivity flow output: [insert the current consultation exclusion rule or cite the relevant production code section].

Generating code:
analysis/active_analyses/active_analyses.R
analysis/model/make_model_input.R and the preparation functions
analysis/model/regression_model.do, including wp_count_r2() and wp_categorical_rates() in the updated exporter
R-squared method reference: Nakagawa et al. (2017), https://doi.org/10.1098/rsif.2017.0213
analysis/make_output/make_model_output.R and its extraction/redaction functions


4. LIKELIHOOD-RATIO TESTS

Suggested filegroup: likelihood-ratio comparisons. If included with regression estimates, add this dictionary to the same group's Context and retain both sets of Controls.

Files:
output/make_output/model_output_lrtest-{cohort}-subgroup_{analysis}-exposure_{exposure_group}.csv
output/make_output/model_output_lrtest-{cohort}-subgroup_{analysis}-exposure_{exposure_group}-midpoint6.csv
Consultation-sensitivity files use the sensitivity_consultation output subdirectory.

Examples checked: model_output_lrtest-postcovid1-subgroup_main-exposure_practice(1).csv and its midpoint6 companion. Both contain sensitivity_consultation run identifiers.

Context:

These files contain the reported likelihood-ratio comparisons of the mixed-effects Poisson and negative-binomial models for the same named exposure/outcome analysis and adjustment model. They support the choice of event-count model. They do not compare the crude model against the adjusted model and do not contain individual-patient or practice-level observations.

One row is an available Poisson-versus-negative-binomial comparison. The cohort, patient population, exposure, outcome and dataset variant correspond to the associated regression file. A missing comparison can result from a failed or unavailable fit; it is not evidence of a non-significant result. These outputs concern the same practices, repeated weekly observations and overlapping patient groups as the regression estimates.

Column definitions:

name: analysis identifier, including any sensitivity suffix.
cohort: cohort identifier.
analysis: whole-population or patient-group selector.
exposure: exposure identifier.
outcome: hospital-use outcome identifier.
model: adjustment specification of the two models being compared.
term: comparison label, poisson_vs_negbin in these examples.
chi2_lr: likelihood-ratio test statistic reported by Stata.
p_lr: p-value reported for that comparison.
n_obs: unrounded reported model-observation count in the unsuffixed file.
n_obs_midpoint6: midpoint-six-rounded observation count in the rounded companion.

Model-size information to accompany this group: [provide the distinct contributing-practice counts and the model/test degrees of freedom from the corresponding production fits; these are absent from the example CSVs]. The n_obs field is a practice-week count and does not by itself verify that both models used identical observations. The negative-binomial dispersion parameter lies on a boundary under the Poisson special case, so describe the result as the software-reported comparison rather than assuming a conventional unrestricted chi-square test. A very small negative statistic due to numerical estimation should be checked, not interpreted as a negative amount of model improvement.

Controls:

The test statistics and p-values are model-level analytical results and are not rounded patient counts. In the paired examples, the only numerical change is replacement of n_obs by its midpoint-six-rounded companion. The regression and LR outputs should be reviewed together, using the same population description, model-size information and dataset-variant distinction. No patient or practice identifiers are exported.

Generating code:
analysis/model/regression_model.do, including the lrtest and LR-results frame
analysis/make_output/make_model_output.R and its extraction/redaction functions


5. INTRACLASS CORRELATION COEFFICIENTS

Suggested filegroup: practice-level hospital-use ICCs

Files:
output/icc_outcome/icc_outcome-{cohort}.csv

Context:

These outputs estimate how much variation in practice-level weekly hospital-use rates is attributable to between-practice differences. The supplied Stata script fits Gaussian random-intercept mixed models to the outcome rates: an intercept-only model and a model additionally including a linear week trend. These are descriptive ICC models, distinct from the Poisson and negative-binomial count models used for the main association analyses.

One row represents an outcome and ICC model. The revised discovery code uses the APC and EC outcome variables actually available in the input. Pre-COVID input contains APC outcomes only. Later cohorts can include both APC and EC outcomes. The sample is repeated weekly observations within practices with nonmissing data for the fitted outcome and model.

Column definitions from the supplied ICC script:

outcome: hospital-use rate variable and patient population.
model: mdl_crude for the intercept-only fit or mdl_week_adj for the fit with a linear week term.
icc: variance_between divided by variance_between plus variance_within.
variance_between: estimated practice random-intercept variance on the outcome-rate scale.
variance_within: estimated residual within-practice variance on that scale.
b_week: estimated change in outcome rate per one-unit increase in week_number, available for the week-adjusted model only.
se_week: standard error of b_week, available for the week-adjusted model only.
n_obs_midpoint6: rounded number of estimation observations, each a practice-week.
n_practice_midpoint6: rounded number of distinct contributing practices. The column is singular practice in this export.
error: Stata error code for an unsuccessful model, otherwise missing. Failed-model rows contain missing estimates.

Model-size details to add: [supply the degrees of freedom/parameter counts required for these fitted models from the production fits; they are not in the supplied ICC export].

Controls:

Only fitted parameters, variance ratios and model sample sizes are exported, without practice or patient identifiers. The ICC and variance estimates are analytical results and retain their numerical values. The supplied Stata code rounds positive observation and practice counts as ceiling(N / 6) multiplied by 6 minus 3. It does not apply an additional minimum sample-size or low-count suppression rule in the shown code. Review the actual contributing samples, model complexity and any error rows, together with the related cohort-flow and rate-summary outputs. Counts of repeated weeks are not a substitute for counts of contributing practices.

Generating code:
analysis/icc/icc_outcome.do
analysis/dataset_clean/fn-*.R: restrict_column() for the selected rate input variables


6. WEEKLY TRAJECTORY DATA FOR HOSPITAL-USE FIGURES

Suggested filegroup: weekly hospital-use distributions

Files:
output/graphs/input_trajectory_outcomes.csv
output/graphs/input_trajectory_outcomes_sensitivity_consultation.csv

Example checked: input_trajectory_outcomes.csv. This is a combined-cohort file, rather than one file per cohort.

Context:

These files contain weekly distributions of practice-level hospital-use rates across the study cohorts. They support time-series figures displaying the median practice rate and interquartile range. Each practice contributes its event count divided by the corresponding whole-population or patient-group denominator for that week, and the distribution across practices is then summarised. A median practice rate differs from a national pooled event rate. Rates count events, including repeat events in a patient, rather than unique patients.

One row is one cohort, week_number and outcome combination. The uploaded example has no additional practice-stratum field. Outcomes distinguish admissions, planned and unplanned admissions, A&E attendances and the corresponding composite ACSC outcomes. The patient population is encoded by the outcome suffix: main or one of the five sub_ identifiers. Patients in the condition groups can overlap. Cohort labels identify winters beginning in October 2018, 2022, 2023 and 2024. week_number runs from 1 to 20 within each cohort.

The statistical sample for each point is the practices with a nonmissing rate for that outcome and week. n_practices_midpoint6 supplies the rounded contributing-practice count for each point. The file describes the same underlying practice populations as the outcome tables and models, but at weekly resolution rather than after taking each practice's mean or cumulative rate over winter.

Column definitions:

cohort: winter cohort identifier.
week_number: successive weekly interval within the cohort, starting at 1. The supplied pipeline begins the first interval on 1 October; this index is not an ISO calendar-week number.
outcome: hospital-use rate identifier and patient population. apc, apc_unpl and apc_plan denote all, unplanned and planned admissions; ec denotes A&E attendances. acsc_any identifies the composite ACSC outcome for the run. main and sub_ suffixes identify the patient population.
mean: arithmetic mean of practice rates for the specified week and outcome.
sd: standard deviation across those practice rates.
median: median practice rate.
q1 and q3: 25th and 75th percentiles of practice rates.
iqr: q3 minus q1.
p10, p20, p30, p40, p50, p60, p70, p80 and p90: corresponding deciles of the practice-rate distribution; p50 duplicates the median percentile.
prop_zero: proportion of contributing practices with zero events for that outcome/week.
n_practices_midpoint6: midpoint-six-rounded number of practices with a nonmissing rate contributing to the row.

The rates are stored as events per denominator patient per week, without a per-1,000 or per-10,000 multiplier. The figure pipeline can apply the desired display multiplier. These summaries describe practice-level rates, not the probability of an individual being admitted or attending A&E.

Outcome-scope sentence to match the selected release:
The supplied example includes APC and EC outcomes in all four cohorts, including pre-COVID. Those pre-COVID EC rows are present in that file but are outside the current analysis plan.
If the release is regenerated or filtered to implement the current analysis plan, replace the preceding sentence with: Pre-COVID results include admission outcomes only; the later cohorts include admissions and A&E attendances.

Controls:

The file contains aggregated distributions without patient or practice identifiers or individual practice records. Its rate-statistic columns are unsuffixed; only the contributing-practice count is explicitly labelled midpoint6. The earlier supplied exporter summarises the weekly ICC-input rates using summarise_dist(value, is_outcome = TRUE) and rounds the contributing-practice counts. Therefore, do not describe its rate statistics as derived from rounded numerators merely because n_practices_midpoint6 is present.

Under the rate-distribution approach described in the supplied project form, assess support for every reported percentile group at each week and for each outcome/patient population using actual nonmissing practice counts. Rounded practice counts provide context but do not themselves verify a cutoff. The earlier exporter information identifies a threshold variable used in count rounding; it does not establish that the current trajectory output implements the Table 1/Table 2 more-than-50-practices filter. Confirm the implemented support rule for the production version. Check prop_zero alongside the support counts and related patient-group outputs for secondary disclosure.

Generating code:
analysis/graphs/trajectory_outcomes.R and summarise_dist() in analysis/utility.R
The supplied exporter reads the cleaned cohort ICC .dta inputs and writes a combined-cohort summary.


7. PAIRWISE EXPOSURE CORRELATIONS

Suggested filegroup: pairwise correlations between practice exposures

Files:
output/correlations/{cohort}/correlation_pairs_all_exposures_{cohort}.csv

Context:

These files contain Spearman rank correlations between pairs of candidate practice-level exposures within each cohort. The code retains one row per practice before analysis. Correlations use pairwise-complete observations, so the contributing-practice count can differ between pairs. Region and practice rurality are represented by indicator variables, with reference levels omitted in the supplied model-matrix preparation. Globally all-missing or constant variables are omitted.

One row is one unique pair of different predictor columns. Only one ordering of each pair is included; reversed duplicates and self-correlations are excluded. The results support interpretation of related practice characteristics and selection of joint model specifications. They describe associations between practice-level exposures, not patient-level associations or causal effects. The candidate set can be broader than the variables eventually retained in a model and includes the overall-practice CMS mean in the supplied source.

The statistical sample for each correlation is practices with nonmissing values for both predictors. n_practices gives that count. The predictors come from the same overall-practice exposure data used for Table 1 and regression preparation. Results for other exposure pairs, cohorts and tables share practices and should be reviewed together.

Column definitions from the supplied correlation exporter:

exposure_1 and exposure_2: identifiers for the two predictors in the pair.
exposure_1_label and exposure_2_label: readable predictor labels.
correlation: pairwise-complete Spearman correlation, from -1 to 1 where estimable.
absolute_correlation: absolute value of correlation, used for ordering or filtering pairs.
n_practices: exact number of pairwise-complete practices contributing to this correlation in the supplied long-format export. It is not midpoint-six rounded in that code.

Controls:

The file contains statistics across practices, not patient or practice identifiers or individual practice values. In the supplied correlation source, coefficients are not rounded and no explicit minimum supporting-practice filter or low-cell suppression is applied. All-missing/constant-variable exclusion is an analytic check, not evidence of a disclosure threshold. Each pair's supporting count is present in n_practices and should be used to assess its actual sample size.

The long pair table exports exact practice counts. Do not describe these as rounded because a separate pairwise-count matrix elsewhere has a midpoint6 companion. If a rounded-count version of this long file is produced for release, amend the actual header and this count description together. Review count controls and repeated/overlapping pairs with the related exposure summaries. No fixed patient-level disclosure exception is asserted for these analytical coefficients.

Generating code:
analysis/graphs/correlations_exposures.R, including calculate_correlations(), pairwise_n_matrix and all_correlation_pairs


8. VARIANCE INFLATION FACTORS

Suggested filegroup: exposure multicollinearity diagnostics

Files:
output/correlations/{cohort}/vif_mutually_adjusted_exposures_{cohort}.csv

Context:

These outputs assess collinearity among the predictor columns considered for the mutually adjusted model. The code selects a common complete-case set of practices across those predictors. For each predictor in turn, it fits an auxiliary linear regression using the remaining predictors, including an intercept, and calculates VIF = 1 / (1 - R-squared).

One row represents a predictor column, including separate indicator columns for categorical variables where applicable. These are diagnostic regressions between exposures. They are not the hospital-use Poisson or negative-binomial outcome models. Their r_squared must not be described as the hospital-use model's explanatory power. Samples can differ from the pairwise-complete correlation samples and from the final outcome-model estimation samples.

Column definitions:
cohort: cohort identifier.
exposure: predictor-column identifier.
exposure_label: readable predictor label.
r_squared: coefficient of determination from that predictor's auxiliary linear regression on the other predictors.
vif: variance inflation factor, 1 / (1 - r_squared). Inf can indicate perfect or numerical near-perfect collinearity under the source tolerance.
n_practices_midpoint6: rounded number of practices in the common complete-case diagnostic sample.

Model-size details to add: [report the number/rank of predictor columns used in the auxiliary regressions, and the resulting degrees of freedom, from the production diagnostic run].

Controls:

The diagnostic values are aggregate analytical statistics. No practice or patient identifiers are exported. The supporting practice count is transformed using roundmid_num(); verify its default interval in the submitted utility code. The source requires more complete practices than predictor columns and stops if a complete-case predictor is constant. These are mathematical feasibility checks, not a stated minimum disclosure-control sample size. The supplied code does not implement a separate low-support suppression rule for VIF estimates. Review the actual sample and model complexity with the supporting correlation data.

Generating code:
analysis/graphs/correlations_exposures.R, including calculate_vifs() and vif_data


PATIENT-GROUP OPENING SENTENCES FOR MODEL FILEGROUPS

Asthma: These analyses examine winter hospital use among patients living with asthma, with practice-level exposures defined for the overall registered practice population.
COPD: These analyses examine winter hospital use among patients living with chronic obstructive pulmonary disease, with practice-level exposures defined for the overall registered practice population.
Diabetes: These analyses examine winter hospital use among patients living with diabetes, with practice-level exposures defined for the overall registered practice population.
Hypertension: These analyses examine winter hospital use among patients living with hypertension, with practice-level exposures defined for the overall registered practice population.
Severe mental illness: These analyses examine winter hospital use among patients living with severe mental illness, with practice-level exposures defined for the overall registered practice population.

Use the relevant sentence before the shared regression/LR Context. The statistical unit remains the practice. These patient groups overlap. Use the separate sensitivity sentence where the dataset variant is sensitivity_consultation.