# -----------------------------------------------------------------------------
# MODsemLab
# A jamovi module for latent moderation in covariance-based structural
# equation modeling, with evidence-based methodological guidance.
#
# Copyright (C) 2027 Arquímedes De León Chacón Chacón
#
# This file is part of MODsemLab, licensed under the GNU General Public
# License, version 3 or later. See https://www.gnu.org/licenses/.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Text repository.
# ES: Repositorio de textos.
#
# Every report string assembled at runtime, keyed by (section, key), in English
# inside jamovi's `.()` so the compiler extracts it into jamovi/i18n/es.po.
# Report text follows jamovi's language. %s / %d are filled after translation.
#
# ES: Todo texto del informe que se arma en tiempo de ejecución, por (sección,
# clave), en inglés dentro de `.()` para que el compilador lo extraiga a
# jamovi/i18n/es.po. Sigue el idioma de jamovi.
# -----------------------------------------------------------------------------

.mo_text_table <- function(.) {
    list(

        intro = list(
            what = .("Latent moderation asks whether the effect of one construct on another changes with the level of a third one (the moderator), correcting for measurement error. A quadratic effect asks whether an effect changes along the predictor itself."),
            step1 = .("Constructs: give each construct a name and drag its indicators into it. Three or more indicators are advisable; a construct with one indicator is used as an observed variable, without correction for measurement error."),
            step2 = .("Structural Model and Interactions: each construct has a row. Drag its predictors into the row. For an interaction, select two predictors and move them together."),
            step3 = .("For a quadratic effect, open Quadratic Effects and choose the path that may be curved."),
            need_constructs = .("Next: define the constructs of the model, with their indicators."),
            need_paths = .("Next: drag predictors into the row of the outcome."),
            need_term = .("Next: add an interaction or a quadratic effect. This module estimates models with at least one of them.")
        ),

        errors = list(
            no_name = .("Every construct needs a name: one of the constructs has indicators but an empty name."),
            duplicated = .("The name '%s' is used for more than one construct. Give each construct a different name."),
            twice = .("'%s' is an indicator of more than one construct. Keep it in one of them."),
            unknown = .("'%s' appears in the structural model but is not defined as a construct with indicators."),
            order = .("The interaction %s has more than two constructs. MODsemLab estimates two-way interactions; build it from two constructs."),
            self = .("'%s' cannot predict itself."),
            interaction_self = .("The interaction %s predicts %s, one of its own components. An interaction must predict a different construct."),
            interaction_main = .("The interaction %s predicts %s, but %s is not also a predictor of %s. Add the main effect of each component: without it, the interaction cannot be read as moderation."),
            loop = .("The structural model has a loop (%s). Remove one path of the loop."),
            not_numeric = .("'%s' is not numeric. Indicators must be numeric variables."),
            constant = .("'%s' has the same value for every case, so it carries no information. Remove it from its construct."),
            sentinel = .("'%s' has %d value(s) of %s, far outside the range of its other values (%s to %s). If this is a missing-data code, declare it as missing in jamovi's data view (Setup > Missing values) and run the analysis again."),
            few_cases = .("Only %d cases can be used, too few to estimate the model. Check the missing values."),
            sam_indicators = .("SAM needs at least three indicators per construct, and these have two: %s. Add an indicator or choose another method."),
            sam_latent = .("SAM needs at least one construct with three or more indicators. Choose another method for a model of observed variables."),
            estimation = .("The model could not be estimated: %s"),
            no_convergence = .("The model did not converge, so there are no trustworthy results to report. Try another method, check that the indicators of each construct correlate, or simplify the model.")
        ),

        notices = list(
            unused = .("Not connected to the structural model, so left out of the analysis: %s."),
            listwise = .("%d of %d cases were excluded because of missing values. Full information (FIML) in Estimation uses them."),
            listwise_sam = .("%d of %d cases were excluded because of missing values: SAM uses complete cases only."),
            sam_tiny = .("SAM is very unstable with fewer than 100 cases, and there are %d. Treat the result as exploratory."),
            sam_small = .("With %d cases, SAM can miss a real interaction. In our simulations, about 200 were needed to detect a medium effect reliably."),
            sam_missing = .("SAM needs complete cases, and this comparison uses all cases (FIML)."),
            sam_two = .("SAM needs at least three indicators per construct."),
            single = .("Used as an observed variable, without correction for measurement error, because it has one indicator: %s."),
            two = .("Only two indicators: %s. The construct may be poorly identified; three or more are advisable."),
            products = .("The model has %d product indicators for %d cases. Results can be unstable; fewer indicators per construct or more cases would help."),
            binary = .("The moderator '%s' has only two values. The slope at each value is meaningful; the values between them, and the Johnson-Neyman regions, are not."),
            improper = .("The solution is not admissible (for example, a negative variance). Do not interpret it before finding the cause: a weak indicator, a small sample or too complex a model."),
            level = .("The confidence level must be between 0.50 and 0.999. 0.95 was used."),
            probe = .("The distance of the low and high values must be between 0.1 and 3 SD. 1 SD was used."),
            diagram = .("A size of the path diagram or its number of decimals is outside the limits, so the nearest possible value was used. Sizes go from 50 to 200% (30 to 300% for the whole diagram) and decimals from 0 to 4."),
            reps = .("The number of resamples must be between 100 and 10000. 1000 was used."),
            boot_failed = .("%d of %d bootstrap resamples did not converge and were left out of the intervals."),
            boot_none = .("Too few bootstrap resamples converged to give intervals."),
            compare_failed = .("Not computable with these data: the model did not converge."),
            compare_improper = .("The solution of this method is not admissible (for example, a negative variance), so it does not count in the conclusion."),
            package = .("lavaan: %s")
        ),

        labels = list(
            dblcent = .("Double centering"),
            rca = .("Residual centering"),
            uca = .("Unconstrained"),
            ca = .("Constrained"),
            sam = .("Structural after measurement (SAM)"),
            latent = .("Latent"),
            observed = .("Observed"),
            low = .("Low (-%s SD)"),
            mean = .("Mean"),
            high = .("High (+%s SD)"),
            difference = .("High minus low"),
            effect = .("%s on %s, moderated by %s"),
            effect_quadratic = .("%s on %s, along %s itself"),
            always = .("At every value"),
            never = .("At no value"),
            above = .("Above the limit"),
            below = .("Below the limit"),
            outside = .("Outside the limits"),
            within = .("Between the limits"),
            axis_value = .("%s (distance from the mean)"),
            axis_sd = .("%s (SD from the mean)"),
            axis_slope = .("Effect of %s on %s"),
            axis_estimate = .("Estimate and confidence interval"),
            diagram_std = .("Standardized coefficients."),
            diagram_est = .("Unstandardized coefficients."),
            diagram_note = .("* p < %s. An arrow that ends on a path is a moderation. Covariances, residuals and product indicators are not drawn."),
            significant = .("Significant"),
            not_significant = .("Not significant")
        ),

        notes = list(
            fit = .("N = %d. Estimator: %s. Method: %s."),
            fit_robust = .("Robust (scaled) statistics."),
            fit_sam = .("SAM estimates the measurement and structural models separately. This is the fit of the measurement model, with robust statistics."),
            std = .("Standardized interactions use the SDs of their two components (Wen et al., 2010), not the SD of the product."),
            test = .("Each term is tested against the same model with its coefficient fixed at zero."),
            no_gain = .("The term adds no explained variance: R² did not rise when it was added, so ΔR² and f² are shown as 0."),
            test_sam = .("SAM has no chi-square difference test: this is the Wald test of the coefficient. R² without the term comes from the model without it."),
            slopes = .("The SD is the one of the moderator in the model; the other predictors are at their mean."),
            jn = .("Cases are placed with their estimated scores on the moderator."),
            jn_out = .("Beyond the values of the moderator in the data, so it has no practical meaning."),
            jn_ns = .("The interaction is not significant: these limits show where the effect is estimated with enough precision, not a change in the effect."),
            loadings = .("The loadings of the product indicators are not listed; the equivalent R code shows them."),
            boot = .("Percentile intervals from %d resamples, seed %d."),
            boot_few = .("For a final report, use at least 1000 resamples.")
        ),

        findings = list(
            interaction_yes = .("%s moderates the effect of %s on %s (b = %s, p %s). Adding the interaction explains a further %s%% of the variance of %s."),
            interaction_no = .("There is no evidence that %s moderates the effect of %s on %s (b = %s, p %s). This does not prove that the effect is constant: interactions need large samples to be detected."),
            quadratic_yes = .("The effect of %s on %s is curved (b = %s, p %s). The quadratic term explains a further %s%% of the variance of %s."),
            quadratic_no = .("There is no evidence of a curved effect of %s on %s (b = %s, p %s)."),
            slopes = .("The effect of %s on %s is %s at low values of %s and %s at high values."),
            jn = .("The effect is significant for %s%% of the cases."),
            agree = .("The methods compared lead to the same conclusion about %s."),
            disagree = .("The methods do not agree about %s: it is significant with %s and not with %s. Report this; the conclusion depends on the method."),
            fit_good = .("The model fits acceptably by common guidelines (CFI ≥ .90, RMSEA ≤ .08, SRMR ≤ .08)."),
            fit_poor = .("The fit is below common guidelines (%s). Review the measurement model before interpreting the interaction.")
        ),

        guides = list(
            model = .("The fit indices say whether the whole model, product indicators included, reproduces the data. CFI and TLI near .95 and RMSEA and SRMR under .06 to .08 are usual guidelines, not strict limits. Loadings show how well each indicator represents its construct. The fit does not test the interaction."),
            paths = .("With an interaction in the model, the path of each component is its effect when the other component is at its mean. It is not an overall effect, so read it together with the simple slopes."),
            test = .("The chi-square difference compares the model with and without the term. ΔR² is the extra variance of the outcome that the term explains, and f² expresses it relative to the unexplained variance. Interaction effects are usually small: look at the change in the slopes before calling one unimportant."),
            slopes = .("Each row is the effect of the predictor when the moderator is low, at its mean or high. The last row of each effect compares high with low: it tests whether the slopes differ. One slope being significant and the other not is not evidence of moderation."),
            jn = .("Instead of choosing values of the moderator, this technique finds where the effect starts or stops being significant. A region with few or no cases has no practical meaning, so check the percentage of cases."),
            compare = .("Four methods build product indicators, each in its own way; SAM does without them: it estimates the measurement model first and the structural model afterwards. Similar estimates support the conclusion, but double centering and the unconstrained method usually give almost the same result, so they count as one. A method that departs from the others is a reason to check the distribution of the indicators: the constrained method assumes normal constructs, and double centering is the most robust to departures from it.")
        ),

        methods = list(
            main = .("Latent moderation was estimated with a covariance-based structural equation model and product indicators built by %s, using all pairs of indicators, in lavaan %s (Rosseel, 2012) through MODsemLab %s. The sample had %d cases. The estimator was %s, and missing values were handled by %s."),
            main_sam = .("Latent moderation was estimated with a covariance-based structural equation model and the local structural-after-measurement approach (SAM; Rosseel et al., 2025), which does not need product indicators, in lavaan %s (Rosseel, 2012) through MODsemLab %s. The sample had %d complete cases. Standard errors take into account the uncertainty of the measurement model."),
            probing_sam = .("Each interaction was tested with a Wald test and probed with simple slopes at ±%s SD of the moderator and Johnson-Neyman regions, at a %s%% confidence level."),
            probing = .("Each interaction was tested with a chi-square difference test and probed with simple slopes at ±%s SD of the moderator and Johnson-Neyman regions, at a %s%% confidence level."),
            boot = .("Percentile bootstrap intervals used %d resamples (seed %d), estimating the whole model again in each one."),
            compare = .("The analysis was repeated with other methods to assess its robustness: %s."),
            listwise = .("listwise deletion"),
            fiml = .("full information maximum likelihood")
        ),

        code = list(
            note = .("The data frame must be called `data`.")
        )
    )
}

# One text in jamovi's language. The translated table is built once per run.
# ES: Un texto en el idioma de jamovi. La tabla se traduce una vez por ejecución.
.mo_text <- function(lang, section, key) {
    if (is.null(lang$texts)) lang$texts <- .mo_text_table(lang$tr)
    text <- lang$texts[[section]][[key]]
    if (is.null(text)) stop("Missing text: ", section, "/", key)
    text
}
