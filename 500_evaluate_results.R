rm(list = setdiff(ls(), lsf.str())[!(setdiff(ls(), lsf.str()) %in% "params")])
user <- "Emma"
if (Sys.info()["sysname"] == "Windows") {
    code_filepath <- "C:/Users/emmanich.HP/code/ADAMS-HCAP-ALGO/"
} else {
    code_filepath <- "/Users/emmanich/code/ADAMS-HCAP-ALGO/"
}
source(here::here(paste0(code_filepath, "001_libraries.R")))
source(here::here(paste0(code_filepath, "002_directories.R")))

tidied <- readr::read_rds(here::here(rds_filepath, "010_tidy-data.rds"))
algo_data <- read_rds(paste0(rds_filepath, "hcapalgo.rds"))
results_1066 <- read_rds(paste0(rds_filepath, "results_1066.rds"))

## date for version control of figures
date <- format(Sys.Date(), "%Y_%m_%d")

## relevel diagnoses so first level is normal
diag_vars <- c(
    "diagnosis_adams", "diagnosis_adjusted", "diagnosis_adjusted2",
    "diagnosis_adams_2cat", "diagnosis_adjusted_2cat", "diagnosis_adjusted2_2cat",
    "predicted_3cat", "predicted_2cat", "predicted_2cat_s1", "predicted_3cat_s1",
    "predicted_2cat_s2", "predicted_3cat_s2", "predicted_2cat_s3", "predicted_3cat_s3"
)
algo_data[, (diag_vars) := lapply(.SD, function(x) factor(x, levels = rev(levels(x)))), .SDcols = diag_vars]

# MAKE GENERAL TABLES ------------------------------------------------------------------

fulldata <- as.data.table(Reduce(
    function(x, y) left_join(x, y, by = "ADAMSSID"),
    list(
        tidied, algo_data[, .(ADAMSSID, diagnosis_true = diagnosis_adjusted_2cat, predicted_hcap = predicted_2cat)],
        results_1066[, .(ADAMSSID, predicted_1066 = pred1066_dementia)]
    )
))

## relevel binary diagnosis so Dementia is the positive outcome
dem_cols <- c("diagnosis_true", "predicted_hcap", "predicted_1066")
fulldata[, (dem_cols) := lapply(.SD, function(x) relevel(x, ref = "Dementia")), .SDcols = dem_cols]

# Create binary indicators
fulldata[, dementia_true_num := as.numeric(diagnosis_true == "Dementia")]
fulldata[, dementia_hcap_num := as.numeric(predicted_hcap == "Dementia")]
fulldata[, dementia_1066_num := as.numeric(predicted_1066 == "Dementia")]

# survey design
fulldata[, weight := scale(weight, center = FALSE, scale = sum(weight) / .N)] ## scale weights to sum to n
fulldata_design <- svydesign(ids = ~cluster, weights = ~weight, strata = ~strata, data = fulldata, nest = TRUE)

# Both types incorporate survey sampling weights. "Weighted" additionally gives
# partial credit to adjacent diagnoses using Fleiss-Cohen (quadratic) weights.
get_survey_kappas <- function(design, truth, algo) {
    truth_levels <- levels(design$variables[[truth]])
    algo_levels <- levels(design$variables[[algo]])

    # Align category order and retain absent levels within survey subgroups.
    design$variables$kappa_truth <- factor(design$variables[[truth]], levels = truth_levels)
    design$variables$kappa_algo <- factor(design$variables[[algo]], levels = truth_levels)
    design <- subset(design, !is.na(kappa_truth) & !is.na(kappa_algo))
    types <- if (length(truth_levels) == 3L) c("Unweighted", "Weighted") else "Unweighted"
    result <- data.table(type = types, mean = NA_real_, lower = NA_real_, upper = NA_real_)

    unweighted <- survey::svykappa(~kappa_truth + kappa_algo, design = design)
    limits <- confint(unweighted, level = 0.95, df = survey::degf(design))
    result[type == "Unweighted", `:=`(
        mean = as.numeric(coef(unweighted))[1], lower = limits[1], upper = limits[2]
    )]

    if (length(truth_levels) == 3L) {
        # W[i,j] = 1 - ((i-j)/(K-1))^2: diagonal 1, adjacent 0.75, opposite 0.
        # Existing factor order defines severity order (reversing it is equivalent).
        scores <- seq_along(truth_levels)
        category_weights <- 1 - (outer(scores, scores, "-") / (length(scores) - 1))^2 ## Fleiss-Cohen quadratic weights
        design <- update(design,
            truth_score = as.numeric(kappa_truth), algo_score = as.numeric(kappa_algo)
        )
        design <- update(design,
            agreement = category_weights[cbind(truth_score, algo_score)],
            truth_squared = truth_score^2, algo_squared = algo_score^2
        )
        moments <- survey::svymean(
            ~agreement + truth_score + algo_score + truth_squared + algo_squared,
            design = design
        )
        # Under independent marginal diagnoses, expected agreement is
        # 1 - (E[X^2] + E[Y^2] - 2*E[X]*E[Y])/4. The contrast propagates
        # all covariances through (observed - expected)/(1 - expected).
        weighted <- survey::svycontrast(moments, quote(
            (agreement - (1 - (truth_squared + algo_squared - 2 * truth_score * algo_score) / 4)) /
                ((truth_squared + algo_squared - 2 * truth_score * algo_score) / 4)
        ))
        limits <- confint(weighted, level = 0.95, df = survey::degf(design))
        result[type == "Weighted", `:=`(
            mean = as.numeric(coef(weighted))[1], lower = limits[1], upper = limits[2]
        )]
    }
    result
}

# Use survey logit intervals for proportions; empty denominators display as blank.
survey_proportion_ci <- function(formula, design) {
    if (nrow(design$variables) == 0L) return("")
    design_df <- survey::degf(design)
    estimate <- survey::svyciprop(
        formula, design = design, method = "logit", level = 0.95,
        df = design_df, na.rm = TRUE
    )
    # svyciprop stores the interval at the level specified above.
    limits <- confint(estimate)
    sprintf("%.2f (%.2f to %.2f)", as.numeric(coef(estimate))[1], limits[1], limits[2])
}

make_diagnosis_summary <- function(prediction, category, compare = TRUE) {
    design <- fulldata_design
    design$variables$predicted <- design$variables[[prediction]]
    design$variables$observed <- design$variables$dementia_true_num
    available_design <- subset(design, !is.na(predicted))

    # Prevalence and sample sizes use all available diagnoses for this row.
    result <- data.table(
        category = category,
        n_dementia = sum(available_design$variables$predicted),
        total_n = nrow(available_design$variables),
        weighted_prevalence = survey_proportion_ci(~predicted, available_design),
        true_positives_weighted = NA_real_, true_negatives_weighted = NA_real_,
        false_positives_weighted = NA_real_, false_negatives_weighted = NA_real_,
        weighted_sensitivity = "", weighted_specificity = "",
        weighted_ppv = "", weighted_npv = "", weighted_accuracy = "", weighted_kappa = ""
    )
    if (!compare) return(result)

    # Paired diagnoses define all performance measures. Subsetting the full
    # design retains the survey structure for domain variance estimation.
    paired_design <- subset(design, !is.na(observed) & !is.na(predicted))
    paired_design <- update(
        paired_design,
        tp = as.numeric(predicted == 1 & observed == 1),
        tn = as.numeric(predicted == 0 & observed == 0),
        fp = as.numeric(predicted == 1 & observed == 0),
        fn = as.numeric(predicted == 0 & observed == 1)
    )
    paired_data <- as.data.table(paired_design$variables)
    result[, `:=`(
        true_positives_weighted = paired_data[, sum(weight * tp)],
        true_negatives_weighted = paired_data[, sum(weight * tn)],
        false_positives_weighted = paired_data[, sum(weight * fp)],
        false_negatives_weighted = paired_data[, sum(weight * fn)],
        weighted_sensitivity = survey_proportion_ci(~predicted, subset(paired_design, observed == 1)),
        weighted_specificity = survey_proportion_ci(~I(as.numeric(predicted == 0)), subset(paired_design, observed == 0)),
        # PPV = TP/(TP+FP); NPV = TN/(TN+FN).
        weighted_ppv = survey_proportion_ci(~observed, subset(paired_design, predicted == 1)),
        weighted_npv = survey_proportion_ci(~I(as.numeric(observed == 0)), subset(paired_design, predicted == 0)),
        weighted_accuracy = survey_proportion_ci(~I(as.numeric(predicted == observed)), paired_design)
    )]

    kappa_design <- update(paired_design,
        observed_factor = factor(observed, levels = c(0, 1)),
        predicted_factor = factor(predicted, levels = c(0, 1))
    )
    kappa <- get_survey_kappas(kappa_design, "observed_factor", "predicted_factor")
    if (is.finite(kappa$mean[1])) {
        result[, weighted_kappa := sprintf("%.2f (%.2f to %.2f)", kappa$mean[1], kappa$lower[1], kappa$upper[1])]
    }
    result
}

summary_table <- rbindlist(list(
    make_diagnosis_summary("dementia_true_num", "diagnosis_true", compare = FALSE),
    make_diagnosis_summary("dementia_hcap_num", "predicted_hcap"),
    make_diagnosis_summary("dementia_1066_num", "predicted_1066")
))

## Counts retain their existing formatting and do not receive confidence intervals.
round_cols <- c("true_positives_weighted", "true_negatives_weighted", "false_positives_weighted", "false_negatives_weighted")
summary_table[, (round_cols) := lapply(.SD, function(x) ifelse(is.na(x), "", sprintf("%0.2f", x))), .SDcols = round_cols]

## clean names; asterisks retain the existing indication of survey weighting
setnames(
    summary_table, c(
        "category", "n_dementia", "total_n", "weighted_prevalence", "true_positives_weighted", "true_negatives_weighted",
        "false_positives_weighted", "false_negatives_weighted", "weighted_sensitivity", "weighted_specificity",
        "weighted_ppv", "weighted_npv", "weighted_accuracy", "weighted_kappa"
    ),
    c(
        "Category", "N with Dementia", "Total N", "Prevalence* (95% CI)", "TP*", "TN*", "FP*", "FN*",
        "Sensitivity* (95% CI)", "Specificity* (95% CI)", "PPV* (95% CI)", "NPV* (95% CI)",
        "Accuracy* (95% CI)", "Kappa* (95% CI)"
    )
)

summary_table[, Category := case_when(
    Category == "diagnosis_true" ~ "Clinical Diagnosis",
    Category == "predicted_hcap" ~ "HCAP Algorithm",
    Category == "predicted_1066" ~ "10/66 Algorithm"
)]

## Display measures as rows and diagnosis sources as columns, preserving their order.
summary_table <- data.table::transpose(summary_table, keep.names = "Measure", make.names = "Category")

openxlsx::write.xlsx(summary_table, paste0(images_filepath, "diagnosis_summary_table_", date, ".xlsx"))

# MAKE CONTINGENCY TABLES --------------------------------------------------

## all combos for three-category classification
analysis_combos_3cat <- as.data.table(expand.grid(
    truths = c("diagnosis_adjusted", "diagnosis_adams", "diagnosis_adjusted2"),
    algorithms = c("predicted_3cat", "predicted_3cat_s1", "predicted_3cat_s2", "predicted_3cat_s3")
))
analysis_combos_3cat[, names(analysis_combos_3cat) := lapply(.SD, as.character), .SDcols = names(analysis_combos_3cat)]

## repeat this for two-category versions
analysis_combos_2cat <- copy(analysis_combos_3cat)
analysis_combos_2cat[, `:=`(truths = paste0(truths, "_2cat"), algorithms = gsub("3cat", "2cat", algorithms))]

## combine to full map
version_map <- rbind(analysis_combos_3cat, analysis_combos_2cat)

make_contingency_plot <- function(algorithm_data = algo_data, row) {
    truth <- version_map[, truths][row]
    algo <- version_map[, algorithms][row]
    print(paste0(truth, " - ", algo))

    ## get freq data
    data <- copy(algorithm_data)
    data[, weight := scale(weight, center = FALSE, scale = sum(weight) / .N)] ## scale weights to sum to n
    table_dt <- data.table(xtabs(weight ~ get(algo) + get(truth), data = data))
    setnames(table_dt, c("algo", "truth", "freq"))

    ## get kappas
    design <- survey::svydesign(ids = ~cluster, weights = ~weight, strata = ~strata, nest = TRUE, data = data)
    kappas <- get_survey_kappas(design, truth, algo)
    unweighted <- kappas[type == "Unweighted"]

    ## get text
    text_toinclude <- paste0(
        "Unweighted Kappa = ", sprintf("%.2f", unweighted$mean),
        " (95% CI: ", sprintf("%.2f", unweighted$lower), " to ", sprintf("%.2f", unweighted$upper), ")"
    )
    if (data[, length(levels(get(truth)))] > 2) {
        weighted <- kappas[type == "Weighted"]
        text_toinclude <- paste0(
            text_toinclude, "\nWeighted Kappa = ", sprintf("%.2f", weighted$mean),
            " (95% CI: ", sprintf("%.2f", weighted$lower), " to ", sprintf("%.2f", weighted$upper), ")"
        )
    }

    ## make plot
    truth_levels <- data[, levels(get(truth))]
    table_dt[, truth := factor(truth, levels = truth_levels)]
    plot <- ggplot(table_dt, aes(x = truth, y = algo, fill = freq)) +
        geom_tile(color = "black") +
        geom_text(aes(label = sprintf("%.1f", freq))) +
        scale_fill_gradient(low = "white", high = "#73498c") +
        scale_x_discrete(position = "top") +
        guides(fill = "none") +
        labs(y = "Algorithm diagnosis", x = "Clinical diagnosis", caption = text_toinclude) +
        theme_void() +
        theme(
            axis.text = element_text(size = 8), axis.title = element_text(size = 8, face = "bold", margin = margin(b = 5)),
            axis.title.y = element_text(angle = 90, margin = margin(r = 5)), plot.caption = element_text(hjust = 0.5, size = 8)
        )

    return(plot)
}

all_plots <- lapply(1:nrow(version_map), function(x) make_contingency_plot(row = x))

## create plots

## main analysis is adjusted ADAMS for clinical diagnosis normative sample also based on adjusted ADAMS
concordance_main <- all_plots[[1]] + all_plots[[13]] +
    plot_layout(ncol = 1) +
    plot_annotation(tag_levels = "A", tag_suffix = ".")

ggsave(paste0(images_filepath, "contingency_table_main_", date, ".pdf"), concordance_main, width = 5, height = 5)

## sensitivity analysis comparing different gold standard options
concordance_clinical_sensitivity <- patchwork::wrap_elements(grid::textGrob("Main analysis")) +
    patchwork::wrap_elements(grid::textGrob("Standard ADAMS diagnosis")) +
    patchwork::wrap_elements(grid::textGrob("Adjustment for CIND with \nmedical conditions")) +
    all_plots[[1]] + all_plots[[2]] + all_plots[[3]] +
    plot_layout(nrow = 2, heights = c(0.15, 1))

ggsave(paste0(images_filepath, "contingency_table_clinical_sensitivity_", date, ".pdf"), concordance_clinical_sensitivity, width = 10, height = 4)

## sensitivity analysis using different versions of the noarmative sample
concordance_normative_sensitivity <- patchwork::wrap_elements(grid::textGrob("Main analysis")) +
    patchwork::wrap_elements(grid::textGrob("Exclude IADL impairment \nfrom normative sample")) +
    all_plots[[1]] + all_plots[[10]] +
    plot_layout(nrow = 2, heights = c(0.15, 1))

ggsave(paste0(images_filepath, "contingency_table_normative_sensitivity_", date, ".pdf"), concordance_normative_sensitivity, width = 7, height = 4)

# LOOK AT OFF DIAGONALS -----------------------------------------------------------

## get proportion in each diagnosis category by disagreement type
disagreement_dt <- copy(algo_data[diagnosis_adjusted != predicted_3cat, .(ADAMSSID, diagnosis_adjusted, predicted_3cat, diagnosis, weight)])
disagreement_dt[, disagreement_direction := ifelse((diagnosis_adjusted == "Normal" & predicted_3cat %in% c("MCI", "Dementia") |
    (diagnosis_adjusted == "MCI" & predicted_3cat == "Dementia")), "Algorithm more severe", "Clinical diagnosis more severe")]
disagreement_dt[, combo := factor(paste0(diagnosis_adjusted, " - ", predicted_3cat),
    levels = c(
        "Normal - Normal", "Normal - MCI", "Normal - Dementia",
        "MCI - Normal", "MCI - MCI", "MCI - Dementia",
        "Dementia - Normal", "Dementia - MCI", "Dementia - Dementia"
    )
)]
disagreement_dt[, weight := scale(weight, center = FALSE, scale = sum(weight) / .N)] ## scale weights to sum to n
disagreement_dt[, total_N_combo := sum(weight), by = combo] ## get denominators for each combo
disagreement_dt[, N_cat := paste0("N = ", .N), by = combo] ## get N for each combo
disagreement_diagnosis_dt <- disagreement_dt[, .(
    prop_diagnosis = sum(weight) / unique(total_N_combo),
    true_diagnosis = unique(diagnosis_adjusted),
    N_label = unique(N_cat)
), by = .(diagnosis, combo)]

## get proportion in each diagnois by true diagnosis category (for fairness of comparison)
agreement_dt <- copy(algo_data[diagnosis_adjusted == predicted_3cat, .(ADAMSSID, diagnosis_adjusted, predicted_3cat, diagnosis, weight)])
agreement_dt[, weight := scale(weight, center = FALSE, scale = sum(weight) / .N)] ## scale weights to sum to n
agreement_dt[, combo := factor(paste0(diagnosis_adjusted, " - ", predicted_3cat),
    levels = c(
        "Normal - Normal", "Normal - MCI", "Normal - Dementia",
        "MCI - Normal", "MCI - MCI", "MCI - Dementia",
        "Dementia - Normal", "Dementia - MCI", "Dementia - Dementia"
    )
)]
agreement_dt[, total_N_agreement := sum(weight), by = combo] ## get denominators for each diagnosis type
agreement_dt[, N_cat := paste0("N = ", .N), by = combo] ## get N for each combo
agreement_diagnosis_dt <- agreement_dt[, .(
    prop_diagnosis = sum(weight) / unique(total_N_agreement),
    true_diagnosis = unique(diagnosis_adjusted),
    combo = unique(combo), N_label = unique(N_cat)
), by = diagnosis]

## put together
full_diagnosis_dt <- rbind(disagreement_diagnosis_dt, agreement_diagnosis_dt)
full_diagnosis_dt[, diagnosis := factor(diagnosis, levels = rev(c(
    "Normal", "Psychiatric and alcohol",
    "MCI", "MCI secondary to other conditions",
    "Alzheimer's disease", "Vascular dementia", "Other dementia"
)))]

## plot
disagreement_plot <- ggplot(full_diagnosis_dt, aes(x = combo, y = prop_diagnosis, fill = diagnosis)) +
    geom_bar(stat = "identity", position = "stack") +
    geom_text(aes(label = N_label, y = 1.02)) +
    facet_wrap(~true_diagnosis, nrow = 1, scales = "free_x") +
    scale_fill_manual(
        values = c("#2E598C", "#9BD1F2", "#f75e3b", "#F7AF99", "#2b5627", "#59a852", "#B4CF66"),
        breaks = rev(full_diagnosis_dt[, levels(diagnosis)])
    ) +
    scale_x_discrete(labels = scales::label_wrap(12)) +
    labs(x = "Classification \n(Clinical - Algorithm)", y = "Proportion with diagnosis", fill = "Clinical diagnosis") +
    theme_bw()

ggsave(paste0(images_filepath, "disagreement_diagnoses_", date, ".pdf"), disagreement_plot, width = 12, height = 6)

# KAPPA BY OTHER CHARACTERISTICS --------------------------------------------------

## make factors with appropriate levels (+ race, already coded fine)
algo_data[, age_group := factor(cut(age, breaks = c(69, 79, 89, Inf), labels = c("70-79", "80-89", "90+")))]
algo_data[, gender := factor(ifelse(female == 0, "Men", "Women"))]
algo_data[, educ := factor(
    fcase(
        degree == "Less than high school or GED", "Less than high school or GED",
        degree == "High school graduate", "High school graduate",
        degree %in% c("College graduate", "Post-graduate"), "College and up"
    ),
    levels = c("Less than high school or GED", "High school graduate", "College and up")
)]

get_kappa_bycat <- function(algorithm_data, truth, algo, cat) {
    ## get data
    data <- copy(algorithm_data)
    data[, weight := scale(weight, center = FALSE, scale = sum(weight) / .N)] ## scale weights to sum to n
    design <- survey::svydesign(ids = ~cluster, weights = ~weight, strata = ~strata, nest = TRUE, data = data)

    # Define each subgroup as a domain of the full design for survey variances.
    categories <- data[, levels(get(cat))]
    results <- vector("list", length(categories))
    for (i in seq_along(categories)) {
        in_category <- !is.na(design$variables[[cat]]) & design$variables[[cat]] == categories[i]
        subgroup_design <- design[in_category, ]
        category_result <- get_survey_kappas(subgroup_design, truth, algo)
        category_result[, `:=`(var = cat, category = categories[i])]
        results[[i]] <- category_result
    }
    rbindlist(results)
}

## get kappas for 3 category version
kappas_3cat <- rbindlist(lapply(
    c("age_group", "gender", "educ", "race"),
    function(x) {
        get_kappa_bycat(
            algorithm_data = algo_data,
            truth = "diagnosis_adjusted",
            algo = "predicted_3cat",
            cat = x
        )
    }
))

## format table
kappas_3cat[, variable := factor(
    fcase(
        var == "age_group", "Age group",
        var == "gender", "Gender",
        var == "educ", "Education",
        var == "race", "Race"
    ),
    levels = c("Age group", "Gender", "Education", "Race")
)]
kappas_3cat[, category := factor(category, levels = c(
    "70-79", "80-89", "90+", "Men", "Women",
    "Less than high school or GED", "High school graduate", "College and up",
    "White", "Black", "Hispanic"
))]
kappas_3cat[, `:=`(value = paste0(sprintf("%.2f", mean), " (", sprintf("%.2f", lower), " to ", sprintf("%.2f", upper), ")"))]
kappas_3cat <- dcast(kappas_3cat, variable + category ~ type, value.var = "value")
kappas_3cat <- kappas_3cat[order(variable, category)]

# openxlsx::write.xlsx(kappas_3cat, paste0(images_filepath, "kappas_bychar_3cat_", date, ".xlsx"))

# RISK RATIOS FOR UNDER/OVER DIAGNOSIS -------------------------------------------

## get indicator variable
algo_data[, misclassified := as.numeric(diagnosis_adjusted != predicted_3cat)]
algo_data[, underdiagnosed := as.numeric((diagnosis_adjusted == "Dementia" & predicted_3cat %in% c("MCI", "Normal")) |
    (diagnosis_adjusted == "MCI" & predicted_3cat == "Normal"))]
algo_data[, overdiagnosed := as.numeric((diagnosis_adjusted == "Normal" & predicted_3cat %in% c("MCI", "Dementia")) |
    (diagnosis_adjusted == "MCI" & predicted_3cat == "Dementia"))]

## set normal to be the reference for diagnosis
algo_data[, diagnosis := relevel(diagnosis, ref = "Normal")]

## set up predictor variables
predictors <- c("age_group", "gender", "educ", "race")

## survey design
rr_design <- survey::svydesign(ids = ~cluster, weights = ~weight, strata = ~strata, nest = TRUE, data = algo_data)
novascular_design <- subset(rr_design, !(diagnosis == "Vascular dementia"))

## Fit each outcome once for the requested characteristics. Coefficients remain
## on the log-risk scale for plotting and are exponentiated only for reporting.
fit_riskratio_models <- function(model_predictors, design_obj = rr_design) {
    outcomes <- c("misclassified", "underdiagnosed", "overdiagnosed")
    models <- lapply(outcomes, function(outcome) {
        survey::svyglm(reformulate(model_predictors, response = outcome), design = design_obj, family = poisson())
    })
    names(models) <- outcomes
    models
}

## Extract one characteristic's estimates from separate or mutually adjusted models.
get_riskratios <- function(predictor, design_obj = rr_design, models = NULL) {
    print(predictor)
    if (is.null(models)) models <- fit_riskratio_models(predictor, design_obj)

    ## misclassification risk ratios
    m_model <- models[["misclassified"]]
    m_params <- parameters::parameters(m_model)
    m_select <- grepl(predictor, m_params$Parameter)
    m_params_dt <- data.table(
        cat = m_params$Parameter[m_select], rr = m_params$Coefficient[m_select],
        rr_low = m_params$CI_low[m_select], rr_high = m_params$CI_high[m_select]
    )
    m_dt <- rbind(
        data.table(cat = paste0(predictor, algo_data[, levels(get(predictor))][1]), rr = 0, rr_low = NA, rr_high = NA),
        m_params_dt
    )
    m_dt[, `:=`(pred = predictor, type = "Total differential\nclassification")]

    ## underdiagnosis risk ratios
    u_model <- models[["underdiagnosed"]]
    u_params <- parameters::parameters(u_model)
    u_select <- grepl(predictor, u_params$Parameter)
    u_params_dt <- data.table(
        cat = u_params$Parameter[u_select], rr = u_params$Coefficient[u_select],
        rr_low = u_params$CI_low[u_select], rr_high = u_params$CI_high[u_select]
    )
    u_dt <- rbind(
        data.table(cat = paste0(predictor, algo_data[, levels(get(predictor))][1]), rr = 0, rr_low = NA, rr_high = NA),
        u_params_dt
    )
    u_dt[, `:=`(pred = predictor, type = "Algorithm < Clinical")]

    ## overdiagnosis risk ratios
    o_model <- models[["overdiagnosed"]]
    o_params <- parameters::parameters(o_model)
    o_select <- grepl(predictor, o_params$Parameter)
    o_params_dt <- data.table(
        cat = o_params$Parameter[o_select], rr = o_params$Coefficient[o_select],
        rr_low = o_params$CI_low[o_select], rr_high = o_params$CI_high[o_select]
    )
    o_dt <- rbind(
        data.table(cat = paste0(predictor, algo_data[, levels(get(predictor))][1]), rr = 0, rr_low = NA, rr_high = NA),
        o_params_dt
    )
    o_dt[, `:=`(pred = predictor, type = "Algorithm > Clinical")]

    ## combine together
    results <- rbindlist(list(m_dt, u_dt, o_dt))

    return(results)
}

rr_results <- rbindlist(lapply(predictors, get_riskratios))

## Mutually adjust each outcome for age group, gender, education, and race.
## Reuse the three fitted models when extracting each characteristic's estimates.
rr_adjusted_models <- fit_riskratio_models(predictors)
rr_results_adjusted <- rbindlist(lapply(predictors, get_riskratios, models = rr_adjusted_models))

## print for results
rr_results[grepl("90", cat) & grepl("<", type), .(cat, exp(rr), exp(rr_low), exp(rr_high))]
rr_results[grepl("College", cat) & grepl("<", type), .(cat, exp(rr), exp(rr_low), exp(rr_high))]
rr_results[grepl("Black", cat) & grepl("<", type), .(cat, exp(rr), exp(rr_low), exp(rr_high))]

## explore findings for Black race
race_novascular_result <- get_riskratios("race", design_obj = novascular_design)
race_novascular_result[grepl("Black", cat), .(type, exp(rr), exp(rr_low), exp(rr_high))]

## create necessary factors with correct order for plotting
rr_plot_dt <- rbindlist(list("Unadjusted" = rr_results, "Mutually adjusted" = rr_results_adjusted), idcol = "adjustment")
rr_plot_dt[, adjustment := factor(adjustment, levels = c("Unadjusted", "Mutually adjusted"))]
rr_plot_dt[, cat_label := cat][, cat_label := gsub("age_group", "Age Group: ", cat_label)][, cat_label := gsub("gender", "Gender: ", cat_label)]
rr_plot_dt[, cat_label := gsub("educ", "Education: ", cat_label)][, cat_label := gsub("race", "Race/ethnicity: ", cat_label)]
rr_plot_dt[, cat_label := factor(cat_label, levels = rr_plot_dt[, rev(unique(cat_label))])]
rr_plot_dt[, type := factor(type, levels = c("Total differential\nclassification", "Algorithm < Clinical", "Algorithm > Clinical"))]

## create spacers for discrete axis
cats <- unique(str_extract(rr_plot_dt[, levels(cat_label)], ".*?(?=:)"))
discrete_lims <- unlist(lapply(1:length(cats), function(x) c(str_subset(rr_plot_dt[, levels(cat_label)], cats[x]), "skip")))
discrete_lims <- discrete_lims[-length(discrete_lims)] ## remove the last skip

## plot results
## Recalculate dodge positions here when rebuilding the plot: after coord_flip(),
## positive offsets put Unadjusted above Mutually adjusted within each category.
## All layers share these positions, including truncated-interval arrows.
category_breaks <- which(discrete_lims != "skip")
rr_plot_dt[, plot_position := match(as.character(cat_label), discrete_lims) +
    fifelse(adjustment == "Unadjusted", 0.12, -0.12)]

plot_breaks <- c(0.2, 0.4, 0.6, 0.8, 1, 2, 3, 4)
log_breaks <- log(plot_breaks)
y_limits <- c(log(0.2), log(4.2))
rr_plot_dt[, lower_cap := pmax(rr_low, y_limits[1])]
rr_plot_dt[, upper_cap := pmin(rr_high, y_limits[2])]

rr_plot <- ggplot(rr_plot_dt, aes(x = plot_position, y = rr, ymin = rr_low, ymax = rr_high, color = adjustment)) +
    geom_point() +
    geom_errorbar(width = 0) +
    geom_segment(
        data = rr_plot_dt[rr_low < y_limits[1]], aes(xend = plot_position, y = upper_cap, yend = lower_cap),
        arrow = arrow(length = unit(0.3, "cm"), type = "closed"), show.legend = FALSE
    ) +
    geom_segment(
        data = rr_plot_dt[rr_high > y_limits[2]], aes(xend = plot_position, y = lower_cap, yend = upper_cap),
        arrow = arrow(length = unit(0.3, "cm"), type = "closed"), show.legend = FALSE
    ) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
    facet_wrap(~type, nrow = 1) +
    labs(x = "", y = "Relative risk", color = "Model") +
    scale_color_manual(
        values = c("Unadjusted" = "#2d6a2d", "Mutually adjusted" = "#252fa0"),
        breaks = c("Unadjusted", "Mutually adjusted")
    ) +
    scale_x_continuous(breaks = category_breaks, labels = discrete_lims[category_breaks]) +
    scale_y_continuous(breaks = log_breaks, labels = plot_breaks, limits = y_limits, oob = scales::oob_keep, expand = expansion(0)) +
    coord_flip() +
    theme_bw() + 
    theme(legend.position = "bottom")

ggsave(paste0(images_filepath, "rr_disagreement_", date, ".pdf"), rr_plot, width = 12, height = 6)

# RACE RISK RATIOS EXCLUDING VASCULAR DEMENTIA -----------------------------------

## Compare unadjusted race estimates using the existing full-sample and survey
## domain models. White remains the reference category in both samples.
race_rr_plot_dt <- rbindlist(list(
    "Including vascular dementia" = rr_results[pred == "race"],
    "Excluding vascular dementia" = race_novascular_result
), idcol = "sample")
race_rr_plot_dt[, sample := factor(sample, levels = c("Including vascular dementia", "Excluding vascular dementia"))]
race_rr_plot_dt[, type := factor(type, levels = c("Total differential\nclassification", "Algorithm < Clinical", "Algorithm > Clinical"))]
race_levels <- algo_data[, levels(race)]
race_rr_plot_dt[, race_label := sub("^race", "", cat)]

## Put the full sample first within each race and share positions across layers.
race_rr_plot_dt[, plot_position := match(race_label, rev(race_levels)) +
    fifelse(sample == "Including vascular dementia", 0.12, -0.12)]
## Reuse the main plot's log-risk axis and indicate confidence limits beyond it.
race_rr_plot_dt[, lower_cap := pmax(rr_low, y_limits[1])]
race_rr_plot_dt[, upper_cap := pmin(rr_high, y_limits[2])]

race_rr_plot <- ggplot(race_rr_plot_dt, aes(
    x = plot_position, y = rr, ymin = rr_low, ymax = rr_high, color = sample
)) +
    geom_point() +
    geom_errorbar(width = 0) +
    geom_segment(
        data = race_rr_plot_dt[rr_low < y_limits[1]], aes(xend = plot_position, y = upper_cap, yend = lower_cap),
        arrow = arrow(length = unit(0.3, "cm"), type = "closed"), show.legend = FALSE
    ) +
    geom_segment(
        data = race_rr_plot_dt[rr_high > y_limits[2]], aes(xend = plot_position, y = lower_cap, yend = upper_cap),
        arrow = arrow(length = unit(0.3, "cm"), type = "closed"), show.legend = FALSE
    ) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
    facet_wrap(~type, nrow = 1) +
    labs(x = "Race/ethnicity", y = "Unadjusted relative risk", color = "Sample") +
    scale_color_manual(
        values = c("Including vascular dementia" = "#2d6a2d", "Excluding vascular dementia" = "#252fa0"),
        breaks = c("Including vascular dementia", "Excluding vascular dementia")
    ) +
    scale_x_continuous(breaks = seq_along(race_levels), labels = rev(race_levels)) +
    scale_y_continuous(breaks = log_breaks, labels = plot_breaks, limits = y_limits, oob = scales::oob_keep, expand = expansion(0)) +
    coord_flip() +
    theme_bw() +
    theme(legend.position = "bottom")

ggsave(paste0(images_filepath, "rr_race_vascular_comparison_", date, ".pdf"), race_rr_plot, width = 12, height = 4)
