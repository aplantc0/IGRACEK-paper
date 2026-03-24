here::i_am('code/analysis.R')

library('here')
library('reshape2')
library('magrittr')
library('ggplot2')
library('ggpubr')
library('broom')
library('knitr')

treat <- c( 'd', 'dh', 'dr', 'dhr', 'w', 'wh', 'wr', 'whr')
treat1 <- c( 'base', 'h', 'r', 'hr')
dbsm  <- read.csv(here('data/dbsm.csv'))

# year
#dbsm <- subset(dbsm, year == '2021')
dbsm <- subset(dbsm, year == '2022')

# as factor
dbsm$treatment <- as.factor(dbsm$treatment)
dbsm$treatment1 <- as.factor(dbsm$treatment1)
dbsm$type <- as.factor(dbsm$type)

# # order
dbsm$treatment <- factor(dbsm$treatment, levels = treat)
dbsm$treatment1 <- factor(dbsm$treatment1, levels = treat1)

# spruce NA's
dbsm <- dbsm[complete.cases(dbsm), ]

## with function by type and species
#comp_corr <- function(dbsm, type_filter) {
#    dbsm_filtered <- subset(dbsm, type == type_filter)
#    oak <- subset(dbsm_filtered, species == "db")
#    spruce <- subset(dbsm_filtered, species == "sm")
#
#    oak_wide <- dcast(oak, treatment + type ~ variable,
#                      value.var = "value", fun.aggregate = mean)
#    spruce_wide <- dcast(spruce, treatment + type ~ variable,
#                         value.var = "value", fun.aggregate = mean)
#
#    oak_numeric <- oak_wide[, sapply(oak_wide, is.numeric)]
#    oak_corr <- cor(oak_numeric, use = "complete.obs")
#    oak_corr_melted <- melt(oak_corr)
#
#    spruce_numeric <- spruce_wide[, sapply(spruce_wide, is.numeric)]
#    spruce_corr <- cor(spruce_numeric, use = "complete.obs")
#    spruce_corr_melted <- melt(spruce_corr)
#
#    return(list(oak_corr_melted = oak_corr_melted,
#                spruce_corr_melted = spruce_corr_melted))
#}
#
#type <- c("dry", "wet")
#results <- list()
#
#for (x in type) {
#    results[[x]] <- comp_corr(dbsm, x)
#}
#
#oak_corr_dry <- results[["dry"]]$oak_corr_melted
#spruce_corr_dry <- results[["dry"]]$spruce_corr_melted
#oak_corr_wet <- results[["wet"]]$oak_corr_melted
#spruce_corr_wet <- results[["wet"]]$spruce_corr_melted
#
##
#
## melt
#oak_corr_dry <- results[["dry"]]$oak_corr_melted
#oak_corr_dry$species <- "db"
#oak_corr_dry$type <- "dry"
#
#spruce_corr_dry <- results[["dry"]]$spruce_corr_melted
#spruce_corr_dry$species <- "sm"
#spruce_corr_dry$type <- "dry"
#
#oak_corr_wet <- results[["wet"]]$oak_corr_melted
#oak_corr_wet$species <- "db"
#oak_corr_wet$type <- "wet"
#
#spruce_corr_wet <- results[["wet"]]$spruce_corr_melted
#spruce_corr_wet$species <- "sm"
#spruce_corr_wet$type <- "wet"
#
#combined_corr <- rbind(
#    oak_corr_dry, spruce_corr_dry, oak_corr_wet, spruce_corr_wet)

# corr matrix with corr coef & p values by type and species

# corr + p values by species and type
comp_corr <- function(dbsm, type_filter) {
    dbsm_filtered <- subset(dbsm, type == type_filter)
    oak <- subset(dbsm_filtered, species == "db")
    spruce <- subset(dbsm_filtered, species == "sm")
    oak_wide <- dcast(oak, treatment + type ~ variable,
                      value.var = "value", fun.aggregate = mean)
    spruce_wide <- dcast(spruce, treatment + type ~ variable,
                         value.var = "value", fun.aggregate = mean)
    oak_numeric <- oak_wide[, sapply(oak_wide, is.numeric)]
    spruce_numeric <- spruce_wide[, sapply(spruce_wide, is.numeric)]
    oak_corr_list <- data.frame(
        var1 = character(),
        var2 = character(),
        corr = numeric(),
        p.value = numeric(),
        stringsAsFactors = FALSE
    )
    spruce_corr_list <- data.frame(
        var1 = character(),
        var2 = character(),
        corr = numeric(),
        p.value = numeric(),
        stringsAsFactors = FALSE
    )
    cor_pval <- function(x, y) { # corr and p
        res <- cor.test(x, y, method = "pearson")
        return(c(corr = res$estimate, p.value = res$p.value))
    }
    for (i in 1:ncol(oak_numeric)) { # oak
        for (j in i:ncol(oak_numeric)) {  # allow diagonal (i == j)
            res <- cor_pval(oak_numeric[, i], oak_numeric[, j])
            # add (i, j) correlation
            oak_corr_list <- rbind(oak_corr_list, data.frame(
                var1 = colnames(oak_numeric)[i], 
                var2 = colnames(oak_numeric)[j], 
                corr = res[1], 
                p.value = res[2]
            ))
            # add the symmetric (j, i) correlation
            if (i != j) {  # only add if it's not the diagonal
                oak_corr_list <- rbind(oak_corr_list, data.frame(
                    var1 = colnames(oak_numeric)[j], 
                    var2 = colnames(oak_numeric)[i], 
                    corr = res[1], 
                    p.value = res[2]
                ))
            }
        }
    }
    for (i in 1:ncol(spruce_numeric)) { # spruce
        for (j in i:ncol(spruce_numeric)) {  # allow diagonal (i == j)
            res <- cor_pval(spruce_numeric[, i], spruce_numeric[, j])
            # add (i, j) correlation
            spruce_corr_list <- rbind(spruce_corr_list, data.frame(
                var1 = colnames(spruce_numeric)[i], 
                var2 = colnames(spruce_numeric)[j], 
                corr = res[1], 
                p.value = res[2]
            ))
            # add the symmetric (j, i) correlation
            if (i != j) {  # only add if it's not the diagonal
                spruce_corr_list <- rbind(spruce_corr_list, data.frame(
                    var1 = colnames(spruce_numeric)[j], 
                    var2 = colnames(spruce_numeric)[i], 
                    corr = res[1], 
                    p.value = res[2]
                ))
            }
        }
    }

    return(list(
        oak_corr_list = oak_corr_list, spruce_corr_list = spruce_corr_list))
}

# over types
type <- c("dry", "wet")
results <- list()

for (x in type) {
    results[[x]] <- comp_corr(dbsm, x)
}

# extract and combine results
oak_corr_dry <- results[["dry"]]$oak_corr_list
spruce_corr_dry <- results[["dry"]]$spruce_corr_list
oak_corr_wet <- results[["wet"]]$oak_corr_list
spruce_corr_wet <- results[["wet"]]$spruce_corr_list

# add species and type to melted
oak_corr_dry$species <- "db"
oak_corr_dry$type <- "dry"

spruce_corr_dry$species <- "sm"
spruce_corr_dry$type <- "dry"

oak_corr_wet$species <- "db"
oak_corr_wet$type <- "wet"

spruce_corr_wet$species <- "sm"
spruce_corr_wet$type <- "wet"

# combine all into a single df
combined_corr <- rbind(
    oak_corr_dry, spruce_corr_dry, oak_corr_wet, spruce_corr_wet
)
row.names(combined_corr) <- NULL

# print
print(combined_corr)

# adjust p
combined_corr$p.value <- p.adjust(combined_corr$p.value, method = "fdr")

# remove self-corrs
#combined_corr <- subset(combined_corr, var1 != var2)

# print sig.
subset(combined_corr, p.value < 0.05 & corr < 0.99999) # 95%
subset(combined_corr, p.value >= 0.05 & p.value < 0.1) # 90%
subset(combined_corr, p.value < 0.05)

# print
print(combined_corr)

# new col for combined facet labels
combined_corr$facet_label <- paste(
    ifelse(combined_corr$species == "db", "Sessile oak", "Norway spruce"),
    " - ",
    ifelse(combined_corr$type == "dry", "dry", "wet"),
    sep = ""
)

# as factor to order
combined_corr$facet_label <- factor(
    combined_corr$facet_label,
    levels = c("Sessile oak - dry", "Sessile oak - wet",
        "Norway spruce - dry", "Norway spruce - wet")
)

# add sig.
combined_corr$signif <- with(combined_corr, ifelse(
    corr >= 1, "",  # no significance marker if corr = 1.0
    as.character(cut(p.value,
                     breaks = c(-Inf, 0.001, 0.01, 0.05, 0.1, Inf),
                     labels = c("***", "**", "*", ".", "")
    ))
))

# add sig_label
#combined_corr$sig_label <- with(combined_corr, paste0(round(corr, 2), signif))
combined_corr$sig_label <- with(combined_corr, round(corr, 2)) # only corr coefs
combined_corr$sig_label <- with(combined_corr, ifelse(var1 == var2, " ", sig_label))

mylabs <- c(
    "TRW" = "TRW",
    "TVLA" = "TVLA",
    "V_a" = expression(V[A]),
    #"K_h" = expression(K[H]),
    "D_h" = expression(D[H]),
    "F_x" = expression(F[X]),
    "LW_perc" = expression(LW['%']),
    "TD_EW" = expression(TD[EW]),
    "TD_LW" = expression(TD[LW]),
    "CWT_EW" = expression(CWT[EW]),
    "CWT_LW" = expression(CWT[LW])
)

# the lower triangle values
combined_corr$lower_tri <- as.numeric(factor(combined_corr$var1)) >=
    as.numeric(factor(combined_corr$var2))
combined_corr_lower <- combined_corr[combined_corr$lower_tri == TRUE, ]
combined_corr_lower$lower_tri <- NULL

# reverse the x-axis labels
combined_corr_lower$var1 <- factor(
    combined_corr_lower$var1, levels = rev(
        levels(factor(combined_corr_lower$var1))))

# plot
ggmatrix <- ggplot(
    combined_corr_lower, aes(var1, var2, fill = corr)) +
    geom_tile() +
    #facet_wrap(~species + type, scales = "free", 
    #           labeller = labeller(species = species_labs, type = type_labs)) +
    facet_wrap(~ facet_label, scales = "free") + 
    #geom_text(aes(label = round(corr, 2)), color = "black",
    #          size = 4, check_overlap = TRUE) +
    #geom_text(aes(label = signif), 
    #          color = "red", 
    #          size = 10) +
    geom_text(aes(label = sig_label), color = "black",
              size = 3, check_overlap = TRUE) +
    scale_fill_distiller(palette = "RdBu", limits = c(-1, 1), direction = 1) +
    scale_x_discrete(labels = mylabs) +
    scale_y_discrete(labels = mylabs) +
    theme_minimal() +
    labs(fill = "Correlation") +
    theme(axis.title.x = element_blank(),
          axis.title.y = element_blank(),
          strip.text = element_text(size = 10),
          axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          legend.position = 'bottom',
          axis.text = element_text(colour = "black"),
          )
ggmatrix

ggsave(
    here('images/plots/ggmatrix.pdf'),
    ggmatrix,
    device = pdf,
    width = 18,
    height = 20,
    units = 'cm'
)

#

# ANOVA

# only one-way ANOVA is possible with this design: either type or treatment
# upd. adjusted a df so that now it is
# signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

# vars
oak <- subset(dbsm, species == "db")
spruce <- subset(dbsm, species == "sm")

# unique var names
oak_vars <- unique(oak$variable)
spruce_vars <- unique(spruce$variable)
cat("Variables for oak (db):\n", oak_vars, "\n\n")
cat("Variables for spruce (sm):\n", spruce_vars, "\n\n")

# combs for tukey
combs <- c(
    # main
    "dry:h-dry:base",
    "dry:r-dry:base",
    "dry:hr-dry:base",
    "wet:h-wet:base",
    "wet:r-wet:base",
    "wet:hr-wet:base",
    "wet:base-dry:base",
    "wet:h-dry:h",
    "wet:r-dry:r",
    "wet:hr-dry:hr",
    "dry:h-wet:base",
    "dry:r-wet:base",
    "dry:hr-wet:base",
    # additional
    "dry:r-dry:h",
    "dry:hr-dry:h",
    "dry:r-wet:h",
    "dry:hr-wet:h",
    "dry:hr-dry:r",
    "dry:hr-wet:r",
    "wet:h-dry:base",
    "wet:r-dry:base",
    "wet:hr-dry:base",
    "wet:r-dry:h",
    "wet:hr-dry:h",
    "wet:r-wet:h",
    "wet:hr-wet:h",
    "wet:hr-dry:r",
    "wet:hr-wet:r",
    "wet:hr-dry:hr"
)

# # oak
# # sig. all vars *** except F_x
# for (var in oak_vars) {
#     cat("\nANOVA results for oak and variable:", var, "\n")
#     df_oak_var <- subset(oak, variable == var)
#     #anova_result_type <- aov(value ~ type, data = df_oak_var)
#     #anova_result_treatment <- aov(value ~ treatment, data = df_oak_var)
#     anova_result <- aov(value ~ type * treatment1, data = df_oak_var)
#     #print(summary(anova_result_type ))
#     #print(summary(anova_result_treatment))
#     print(summary(anova_result))
#     print(TukeyHSD(anova_result, 'type:treatment1'))
# }
# 
# # spruce
# # CWT_EW type *
# # F_x type *
# # TD_EW type * and treatment .
# # TRW type *** and treatment **
# for (var in spruce_vars) {
#     cat("\nANOVA results for spruce and variable:", var, "\n")
#     df_spruce_var <- subset(spruce, variable == var)
#     #anova_result_type <- aov(value ~ type, data = df_spruce_var)
#     #anova_result_treatment <- aov(value ~ treatment, data = df_spruce_var)
#     anova_result <- aov(value ~ type * treatment1, data = df_spruce_var)
#     #print(summary(anova_result_type ))
#     #print(summary(anova_result_treatment))
#     print(summary(anova_result))
#     print(TukeyHSD(anova_result, 'type:treatment1'))
# }

# anova + tukey hsd
# fit <- function(df, species, variables, combs) {
#     for (var in variables) {
#         cat("\nANOVA results for", species, "and variable:", var, "\n")
#         df_var <- subset(df, variable == var)
#         anova_result <- aov(value ~ type * treatment1, data = df_var)
#         print(summary(anova_result))
#         #tukey_result <- TukeyHSD(anova_result, 'type:treatment1')
#         tukey_result <- TukeyHSD(anova_result, c('treatment1', 'type:treatment1'))
#         #cat("Tukey HSD results for", species, "and variable:", var, "\n")
#         #print(tukey_result)
#         #print(tukey_result$`treatment1`)
#         comb_result <- tukey_result$`type:treatment1`[
#             rownames(tukey_result$`type:treatment1`) %in% combs, ]
#         comb_result <- comb_result[order(match(rownames(comb_result), combs)), ]
#         cat("Filtered Tukey HSD results for", species, "and variable:", var, "\n")
#         print(comb_result)
#         #sig_comb_result <- comb_result[comb_result[, "p adj"] <= 0.05, ]
#         #sig_tukey_result <- tukey_result$`treatment`[
#         #    tukey_result$`treatment`[, "p adj"] < 0.1, ]
#         sig_comb_result <- comb_result[comb_result[, "p adj"] < 0.1, ]
#         #cat("Tukey HSD results (p adj <= 0.05) for", species,
#         cat("Significant Tukey HSD results (p adj < 0.1) for", species,
#             "and variable:", var, "\n")
#         #print(sig_tukey_result)
#         print(sig_comb_result)
#     }
# }

fit <- function(df, species, variables, combs) {
    for (var in variables) {
        df_var <- subset(df, variable == var)
        anova_result <- aov(value ~ type * treatment1, data = df_var)
        anova_tidy <- tidy(anova_result)
        cat("\nANOVA results for",
            species, "and variable:", var, "\n")
        print(kable(anova_tidy, digits = 4, format = "pipe"))
        tukey_result <- TukeyHSD(anova_result)
        tukey_tidy <- tidy(tukey_result)
        comb_result <- tukey_tidy[
            tukey_tidy$contrast %in% combs, ]
        comb_result <- comb_result[
            order(match(comb_result$contrast, combs)), ]
        cat("\nFiltered Tukey HSD results for",
            species, "and variable:", var, "\n")
        print(kable(comb_result, digits = 4, format = "pipe"))
        sig_comb_result <- comb_result[
            comb_result$adj.p.value < 0.1, ]
        cat("\nSignificant Tukey HSD results (p adj < 0.1) for",
            species, "and variable:", var, "\n")
        print(kable(sig_comb_result, digits = 4, format = "pipe"))
    }
}

# run for oak
cat("Variables for oak (db):\n", oak_vars, "\n")
fit(oak, "oak", oak_vars, combs)

# run for spruce
cat("\nVariables for spruce (sm):\n", spruce_vars, "\n")
fit(spruce, "spruce", spruce_vars, combs)

#

# # with contrasts
# contr_matrix <- cbind(
#     "d vs dh" = c(1, -1, 0, 0, 0, 0, 0, 0),    # d vs dh
#     "d vs dr" = c(1, 0, -1, 0, 0, 0, 0, 0),    # d vs dr
#     "d vs dhr" = c(1, 0, 0, -1, 0, 0, 0, 0),   # d vs dhr
#     "w vs wh" = c(0, 0, 0, 0, 1, -1, 0, 0),    # w vs wh
#     "w vs wr" = c(0, 0, 0, 0, 1, 0, -1, 0),    # w vs wr
#     "w vs whr" = c(0, 0, 0, 0, 1, 0, 0, -1),   # w vs whr
#     "d vs w" = c(1, 0, 0, 0, -1, 0, 0, 0),     # d vs w
#     "dh vs wh" = c(0, 1, 0, 0, 0, -1, 0, 0),   # dh vs wh
#     "dr vs wr" = c(0, 0, 1, 0, 0, 0, -1, 0),   # dr vs wr
#     "dhr vs whr" = c(0, 0, 0, 1, 0, 0, 0, -1), # dhr vs whr
#     "dh vs w" = c(0, 1, 0, 0, -1, 0, 0, 0),    # dh vs w
#     "dr vs w" = c(0, 0, 1, 0, -1, 0, 0, 0),    # dr vs w
#     "dhr vs w" = c(0, 0, 0, 1, -1, 0, 0, 0)    # dhr vs w
# )
# 
# # assign contrasts to treatment
# contrasts(oak$treatment) <- contr_matrix
# contrasts(spruce$treatment) <- contr_matrix
# 
# # anova with contrasts for species
# perform_anova_with_contrasts <- function(df, vars) {
#     for (var in vars) {
#         cat("\nANOVA with contrasts for variable:", var, "\n")
#         df_var <- subset(df, variable == var)
#         anova_result <- aov(value ~ type * treatment1, data = df_var)
#         print(summary(anova_result))
#         print("Contrast Results for treatment:")
#         print(contrasts(df_var$treatment))
#     }
# }
# 
# # run for oak
# oak_vars <- unique(oak$variable)
# perform_anova_with_contrasts(oak, oak_vars)
# 
# # run for spruce
# spruce_vars <- unique(spruce$variable)
# perform_anova_with_contrasts(spruce, spruce_vars)

#

# Pairwise t

# vars
oak <- subset(dbsm, species == "db")
spruce <- subset(dbsm, species == "sm")

# unique var names
oak_vars <- unique(oak$variable)
spruce_vars <- unique(spruce$variable)
cat("Variables for oak (db):\n", oak_vars, "\n\n")
cat("Variables for spruce (sm):\n", spruce_vars, "\n\n")

# to perform pairwise t and make a df
#make_pairwise_t <- function(data, vars, species_name) {
#    p_values_table <- data.frame() 
#
#    for (var in vars) {
#        cat("\nCustom Comparisons for", species_name, "variable:", var, "\n")
#        # d vs dh
#        result_d_dh <- pairwise.t.test(data$value[data$variable == var & data$treatment %in% c("d", "dh")], 
#                                       data$treatment[data$variable == var & data$treatment %in% c("d", "dh")], 
#                                       p.adjust.method = "bonferroni")
#        p_d_dh <- result_d_dh$p.value[1,1]
#        # d vs dr
#        result_d_dr <- pairwise.t.test(data$value[data$variable == var & data$treatment %in% c("d", "dr")], 
#                                       data$treatment[data$variable == var & data$treatment %in% c("d", "dr")], 
#                                       p.adjust.method = "bonferroni")
#        p_d_dr <- result_d_dr$p.value[1,1]
#        # d vs dhr
#        result_d_dhr <- pairwise.t.test(data$value[data$variable == var & data$treatment %in% c("d", "dhr")], 
#                                        data$treatment[data$variable == var & data$treatment %in% c("d", "dhr")], 
#                                        p.adjust.method = "bonferroni")
#        p_d_dhr <- result_d_dhr$p.value[1,1]
#        # w vs wh
#        result_w_wh <- pairwise.t.test(data$value[data$variable == var & data$treatment %in% c("w", "wh")], 
#                                       data$treatment[data$variable == var & data$treatment %in% c("w", "wh")], 
#                                       p.adjust.method = "bonferroni")
#        p_w_wh <- result_w_wh$p.value[1,1]
#        # w vs wr
#        result_w_wr <- pairwise.t.test(data$value[data$variable == var & data$treatment %in% c("w", "wr")], 
#                                       data$treatment[data$variable == var & data$treatment %in% c("w", "wr")], 
#                                       p.adjust.method = "bonferroni")
#        p_w_wr <- result_w_wr$p.value[1,1]
#        # w vs whr
#        result_w_whr <- pairwise.t.test(data$value[data$variable == var & data$treatment %in% c("w", "whr")], 
#                                        data$treatment[data$variable == var & data$treatment %in% c("w", "whr")], 
#                                        p.adjust.method = "bonferroni")
#        p_w_whr <- result_w_whr$p.value[1,1]
#        # d vs w
#        result_d_w <- pairwise.t.test(data$value[data$variable == var & data$treatment %in% c("d", "w")], 
#                                      data$treatment[data$variable == var & data$treatment %in% c("d", "w")], 
#                                      p.adjust.method = "bonferroni")
#        p_d_w <- result_d_w$p.value[1,1]
#        # dh vs wh
#        result_dh_wh <- pairwise.t.test(data$value[data$variable == var & data$treatment %in% c("dh", "wh")], 
#                                        data$treatment[data$variable == var & data$treatment %in% c("dh", "wh")], 
#                                        p.adjust.method = "bonferroni")
#        p_dh_wh <- result_dh_wh$p.value[1,1]
#        # dr vs wr
#        result_dr_wr <- pairwise.t.test(data$value[data$variable == var & data$treatment %in% c("dr", "wr")], 
#                                        data$treatment[data$variable == var & data$treatment %in% c("dr", "wr")], 
#                                        p.adjust.method = "bonferroni")
#        p_dr_wr <- result_dr_wr$p.value[1,1]
#        # dhr vs whr
#        result_dhr_whr <- pairwise.t.test(data$value[data$variable == var & data$treatment %in% c("dhr", "whr")], 
#                                          data$treatment[data$variable == var & data$treatment %in% c("dhr", "whr")], 
#                                          p.adjust.method = "bonferroni")
#        p_dhr_whr <- result_dhr_whr$p.value[1,1]
#        # dh vs w
#        result_dh_w <- pairwise.t.test(data$value[data$variable == var & data$treatment %in% c("dh", "w")], 
#                                       data$treatment[data$variable == var & data$treatment %in% c("dh", "w")], 
#                                       p.adjust.method = "bonferroni")
#        p_dh_w <- result_dh_w$p.value[1,1]
#        # dr vs w
#        result_dr_w <- pairwise.t.test(data$value[data$variable == var & data$treatment %in% c("dr", "w")], 
#                                       data$treatment[data$variable == var & data$treatment %in% c("dr", "w")], 
#                                       p.adjust.method = "bonferroni")
#        p_dr_w <- result_dr_w$p.value[1,1]
#        # dhr vs w
#        result_dhr_w <- pairwise.t.test(data$value[data$variable == var & data$treatment %in% c("dhr", "w")], 
#                                        data$treatment[data$variable == var & data$treatment %in% c("dhr", "w")], 
#                                        p.adjust.method = "bonferroni")
#        p_dhr_w <- result_dhr_w$p.value[1,1]
#        row <- data.frame( # p-value df
#            Variable = var,
#            `d vs w` = p_d_w,
#            `d vs dh` = p_d_dh,
#            `d vs dr` = p_d_dr,
#            `d vs dhr` = p_d_dhr,
#            `w vs wh` = p_w_wh,
#            `w vs wr` = p_w_wr,
#            `w vs whr` = p_w_whr,
#            `dh vs wh` = p_dh_wh,
#            `dr vs wr` = p_dr_wr,
#            `dhr vs whr` = p_dhr_whr,
#            `dh vs w` = p_dh_w,
#            `dr vs w` = p_dr_w,
#            `dhr vs w` = p_dhr_w
#        )
#        p_values_table <- rbind(p_values_table, row)
#    }
#    return(p_values_table)
#}

# pairwise t over loop
make_pairwise_t <- function(data, vars, species_name) {
    p_values_table <- data.frame() 
    comparisons <- list(
        `d vs dh` = c("d", "dh"),
        `d vs dr` = c("d", "dr"),
        `d vs dhr` = c("d", "dhr"),
        `w vs wh` = c("w", "wh"),
        `w vs wr` = c("w", "wr"),
        `w vs whr` = c("w", "whr"),
        `d vs w` = c("d", "w"),
        `dh vs wh` = c("dh", "wh"),
        `dr vs wr` = c("dr", "wr"),
        `dhr vs whr` = c("dhr", "whr"),
        `dh vs w` = c("dh", "w"),
        `dr vs w` = c("dr", "w"),
        `dhr vs w` = c("dhr", "w")
    )
    for (var in vars) {
        cat("\nCustom Comparisons for", species_name, "variable:", var, "\n")
        row <- data.frame(Variable = var)
        for (comp_name in names(comparisons)) {
            pair <- comparisons[[comp_name]]
            result <- pairwise.t.test(
                data$value[data$variable == var & data$treatment %in% pair], 
                data$treatment[data$variable == var & data$treatment %in% pair], 
                p.adjust.method = "holm")
            p_val <- result$p.value[1, 1]
            row[[comp_name]] <- p_val
        }
        p_values_table <- rbind(p_values_table, row)
    }
    return(p_values_table)
}

# pairwise t oak
cat("Pairwise t-tests for oak:\n")
oak_p_values <- make_pairwise_t(oak, oak_vars, "oak")
print(oak_p_values)

# pairwise t spruce
cat("Pairwise t-tests for spruce:\n")
spruce_p_values <- make_pairwise_t(spruce, spruce_vars, "spruce")
print(spruce_p_values)

# PCA by species

# oak <- subset(dbsm, species == "db")
# spruce <- subset(dbsm, species == "sm")
# 
# # cast
# oak_wide <- dcast(oak, treatment + type ~ variable, value.var = "value", fun.aggregate = mean)
# spruce_wide <- dcast(spruce, treatment + type ~ variable, value.var = "value", fun.aggregate = mean)
# 
# oak_wide <- subset(oak_wide, subset = type == 'wet')
# spruce_wide <- subset(spruce_wide, subset = type == 'wet')
# 
# # pca df
# oak_pca_data <- oak_wide[, sapply(oak_wide, is.numeric)]
# spruce_pca_data <- spruce_wide[, sapply(spruce_wide, is.numeric)]
# oak_pca_data_scaled <- scale(oak_pca_data)
# spruce_pca_data_scaled <- scale(spruce_pca_data)
# 
# # pca
# oak_pca <- prcomp(oak_pca_data_scaled, center = TRUE, scale. = TRUE)
# spruce_pca <- prcomp(spruce_pca_data_scaled, center = TRUE, scale. = TRUE)
# 
# # order
# oak_wide$treatment <- factor(oak_wide$treatment, levels = treat)
# spruce_wide$treatment <- factor(spruce_wide$treatment, levels = treat)
# 
# # pca var plot oak
# ggpcaoak <-
#     fviz_pca_var(
#         oak_pca,
#         geom.ind = "point",
#         #col.ind = oak_wide$treatment,
#         #col.var = 'darkgrey',
#         col.var = 'contrib',
#         #palette = "RdBu",
#         gradient.cols = 'GnBu',
#         addEllipses = FALSE,
#         repel = TRUE,
#         #title = "PCA Biplot for Sessile Oak"
#     ) +
#     scale_shape_manual(values = rep(16, length(unique(oak_wide$treatment)))) + # fixed shape
#     #xlim(c(-4, 4)) + ylim(c(-4, 4)) +
#     labs(x = "PC1", y = "PC2") +
#     theme_bw() +
#     theme(
#         plot.title = element_blank(),
#         panel.grid.minor = element_blank(),
#         legend.title = element_blank(),
#         legend.position = 'right',
#         plot.margin = unit(c(0.1, 0.1, 0.1, 0.1), "cm")
#     )
# ggpcaoak
# 
# # pca var plot spruce
# ggpcaspruce <-
#     fviz_pca_var(
#         spruce_pca,
#         geom.ind = "point",
#         #col.ind = spruce_wide$treatment,
#         #col.var = 'darkgrey',
#         col.var = 'contrib',
#         #palette = "RdBu",
#         gradient.cols = 'GnBu',
#         addEllipses = FALSE,
#         repel = TRUE,
#         legend.title = NULL,
#         title = NULL,
#         #title = "PCA Biplot for Norway Spruce"
#     ) +
#     scale_shape_manual(values = rep(16, length(unique(spruce$treatment)))) + # fixed shape
#     #xlim(c(-4, 4)) + ylim(c(-4, 4)) +
#     labs(x = "PC1", y = "PC2") +
#     theme_bw() +
#     theme(
#         plot.title = element_blank(),
#         panel.grid.minor = element_blank(),
#         legend.title = element_blank(),
#         legend.position = 'right',
#     )
# ggpcaspruce
# 
# ggsave(
#     here('images/plots/ggpcaoak.pdf'),
#     ggpcaoak,
#     device = pdf,
#     width = 10,
#     height = 8,
#     units = 'cm'
# )
# ggsave(
#     here('images/plots/ggpcaspruce.pdf'),
#     ggpcaspruce,
#     device = pdf,
#     width = 10,
#     height = 8,
#     units = 'cm'
# )

# # PCA by type and species
# 
# oak <- subset(dbsm, species == 'db')
# spruce <- subset(dbsm, species == 'sm')
# 
# oak_dry <- subset(oak, type == 'dry')
# oak_wet <- subset(oak, type == 'wet')
# spruce_dry <- subset(spruce, type == 'dry')
# spruce_wet <- subset(spruce, type == 'wet')
# 
# # cast
# oak_dry_wide <- dcast(oak_dry,
#     treatment1 + type ~ variable,
#     value.var = "value", fun.aggregate = mean)
# oak_wet_wide <- dcast(oak_wet,
#     treatment1 + type ~ variable,
#     value.var = "value", fun.aggregate = mean)
# spruce_dry_wide <- dcast(spruce_dry,
#     treatment1 + type ~ variable,
#     value.var = "value", fun.aggregate = mean)
# spruce_wet_wide <- dcast(spruce_wet,
#     treatment1 + type ~ variable,
#     value.var = "value", fun.aggregate = mean)
# 
# # pca df
# oak_dry_pca_data <-
#     oak_dry_wide[, sapply(oak_dry_wide, is.numeric)]
# oak_wet_pca_data <-
#     oak_wet_wide[, sapply(oak_wet_wide, is.numeric)]
# spruce_dry_pca_data <-
#     spruce_dry_wide[, sapply(spruce_dry_wide, is.numeric)]
# spruce_wet_pca_data <-
#     spruce_wet_wide[, sapply(spruce_wet_wide, is.numeric)]
# 
# oak_dry_pca_data_scaled <- scale(oak_dry_pca_data)
# oak_wet_pca_data_scaled <- scale(oak_wet_pca_data)
# spruce_dry_pca_data_scaled <- scale(spruce_dry_pca_data)
# spruce_wet_pca_data_scaled <- scale(spruce_wet_pca_data)
# 
# # pca
# oak_dry_pca <- prcomp(
#     oak_dry_pca_data_scaled, center = TRUE, scale. = TRUE)
# oak_wet_pca <- prcomp(
#     oak_wet_pca_data_scaled, center = TRUE, scale. = TRUE)
# spruce_dry_pca <- prcomp(
#     spruce_dry_pca_data_scaled, center = TRUE, scale. = TRUE)
# spruce_wet_pca <- prcomp(
#     spruce_wet_pca_data_scaled, center = TRUE, scale. = TRUE)
# 
# mylabs_oak <- c(
#     "TRW" = "TRW",
#     "TVLA" = "TVLA",
#     "V_a" = expression(V[A]),
#     "D_h" = expression(D[H]),
#     "F_x" = expression(F[X])
# )
# 
# mylabs_spruce <- c(
#     "TRW" = "TRW",
#     "F_x" = expression(F[X]),
#     #"LW_perc" = expression('LW (%)'),
#     "LW_perc" = expression('LW~("%")'),
#     "TD_EW" = expression(TD[EW]),
#     "TD_LW" = expression(TD[LW]),
#     "CWT_EW" = expression(CWT[EW]),
#     "CWT_LW" = expression(CWT[LW])
# )
# 
# rownames(oak_dry_pca$rotation) <- mylabs_oak
# rownames(oak_wet_pca$rotation) <- mylabs_oak
# rownames(spruce_dry_pca$rotation) <- mylabs_spruce
# rownames(spruce_wet_pca$rotation) <- mylabs_spruce
# 
# # pca var plot for oak dry
# ggpcaoak_dry <-
#     fviz_pca_var(
#         oak_dry_pca,
#         col.var = 'contrib',
#         gradient.cols = 'GnBu',
#         repel = TRUE,
#         parse = TRUE,
#         #select.var = list(contrib = 5),
#         title = 'Sessile oak: Dry'
#     ) +
#     #labs(x = "PC1", y = "PC2") +
#     theme_bw() +
#     theme(
#         plot.title = element_text(hjust = 0.5, size = 10),
#         panel.grid.minor = element_blank(),
#         legend.title = element_blank(),
#         legend.position = 'none',
#         plot.margin = unit(c(0.1, 0.1, 0.1, 0.1), "cm"),
#     )
# ggpcaoak_dry
# 
# # pca var plot for oak wet
# ggpcaoak_wet <-
#     fviz_pca_var(
#         oak_wet_pca,
#         col.var = 'contrib',
#         gradient.cols = 'GnBu',
#         repel = TRUE,
#         parse = TRUE,
#         #select.var = list(contrib = 5),
#         title = 'Sessile oak: Wet'
#     ) +
#     #labs(x = "PC1", y = "PC2") +
#     theme_bw() +
#     theme(
#         plot.title = element_text(hjust = 0.5, size = 10),
#         panel.grid.minor = element_blank(),
#         legend.title = element_blank(),
#         legend.position = 'none',
#         plot.margin = unit(c(0.1, 0.1, 0.1, 0.1), "cm"),
#     )
# 
# # pca var plot for spruce dry
# ggpcaspruce_dry <-
#     fviz_pca_var(spruce_dry_pca,
#         col.var = 'contrib',
#         gradient.cols = 'GnBu',
#         repel = TRUE,
#         parse = TRUE,
#         #select.var = list(contrib = 5),
#         title = 'Norway spruce: Dry'
#     ) +
#     #labs(x = "PC1", y = "PC2") +
#     theme_bw() +
#     theme(
#         plot.title = element_text(hjust = 0.5, size = 10),
#         panel.grid.minor = element_blank(),
#         legend.title = element_blank(),
#         legend.position = 'none',
#         plot.margin = unit(c(0.1, 0.1, 0.1, 0.1), "cm"),
#     )
# 
# # pca var plot for spruce wet
# ggpcaspruce_wet <-
#     fviz_pca_var(
#         spruce_wet_pca,
#         col.var = 'contrib',
#         gradient.cols = 'GnBu',
#         repel = TRUE,
#         parse = TRUE,
#         #select.var = list(contrib = 5),
#         title = 'Norway spruce: Wet'
#     ) +
#     #labs(x = "PC1", y = "PC2") +
#     theme_bw() +
#     theme(
#         plot.title = element_text(hjust = 0.5, size = 10),
#         panel.grid.minor = element_blank(),
#         legend.title = element_blank(),
#         legend.position = 'none',
#         plot.margin = unit(c(0.1, 0.1, 0.1, 0.1), "cm"),
#     )
# 
# # arrange
# ggpca <- ggarrange(
#     ggpcaoak_dry, ggpcaoak_wet,
#     ggpcaspruce_dry, ggpcaspruce_wet,
#     ncol = 2, nrow = 2,
#     common.legend = TRUE,
#     legend = "right",
#     align = "hv",
#     widths = c(1, 1), heights = c(1, 1)
# )
# ggpca
# 
# ggsave(
#     here('images/plots/ggpca.pdf'),
#     ggpca,
#     device = pdf,
#     width = 15,
#     height = 15,
#     units = 'cm'
# )
# 
# # PCA biplot
# ggpcaoak_dry <-
#     fviz_pca_biplot(
#         oak_dry_pca,
#         geom.ind = 'point',
#         pointshape = 21, 
#         pointsize = 2,
#         fill.ind = oak_dry_wide$treatment1,
#         col.var = 'contrib',
#         gradient.cols = 'GnBu',
#         palette = 'Set1',
#         repel = TRUE,
#         parse = TRUE,
#         title = 'Sessile oak: Dry'
#     ) +
#     #labs(x = "PC1", y = "PC2") +
#     theme_bw() +
#     theme(
#         plot.title = element_text(hjust = 0.5, size = 10),
#         panel.grid.minor = element_blank(),
#         legend.title = element_blank(),
#         legend.position = 'none',
#         plot.margin = unit(c(0.1, 0.1, 0.1, 0.1), "cm"),
#     )
# ggpcaoak_dry
# 
# # pca var plot for oak wet
# ggpcaoak_wet <-
#     fviz_pca_biplot(
#         oak_wet_pca,
#         geom.ind = 'point',
#         pointshape = 21, 
#         pointsize = 2,
#         fill.ind = oak_wet_wide$treatment1,
#         col.var = 'contrib',
#         gradient.cols = 'GnBu',
#         palette = 'Set1',
#         repel = TRUE,
#         parse = TRUE,
#         title = 'Sessile oak: Wet'
#     ) +
#     #labs(x = "PC1", y = "PC2") +
#     theme_bw() +
#     theme(
#         plot.title = element_text(hjust = 0.5, size = 10),
#         panel.grid.minor = element_blank(),
#         legend.title = element_blank(),
#         legend.position = 'none',
#         plot.margin = unit(c(0.1, 0.1, 0.1, 0.1), "cm"),
#     )
# ggpcaoak_wet
# 
# # pca var plot for spruce dry
# ggpcaspruce_dry <-
#     fviz_pca_biplot(spruce_dry_pca,
#         geom.ind = 'point',
#         pointshape = 21, 
#         pointsize = 2,
#         fill.ind = spruce_dry_wide$treatment1,
#         col.var = 'contrib',
#         gradient.cols = 'GnBu',
#         palette = 'Set1',
#         repel = TRUE,
#         parse = TRUE,
#         title = 'Norway spruce: Dry'
#     ) +
#     #labs(x = "PC1", y = "PC2") +
#     theme_bw() +
#     theme(
#         plot.title = element_text(hjust = 0.5, size = 10),
#         panel.grid.minor = element_blank(),
#         legend.title = element_blank(),
#         legend.position = 'none',
#         plot.margin = unit(c(0.1, 0.1, 0.1, 0.1), "cm"),
#     )
# ggpcaspruce_dry
# 
# # pca var plot for spruce wet
# ggpcaspruce_wet <-
#     fviz_pca_biplot(
#         spruce_wet_pca,
#         geom.ind = 'point',
#         pointshape = 21, 
#         pointsize = 2,
#         fill.ind = spruce_wet_wide$treatment1,
#         col.var = 'contrib',
#         gradient.cols = 'GnBu',
#         palette = 'Set1',
#         repel = TRUE,
#         parse = TRUE,
#         title = 'Norway spruce: Wet'
#     ) +
#     #labs(x = "PC1", y = "PC2") +
#     theme_bw() +
#     theme(
#         plot.title = element_text(hjust = 0.5, size = 10),
#         panel.grid.minor = element_blank(),
#         legend.title = element_blank(),
#         legend.position = 'none',
#         plot.margin = unit(c(0.1, 0.1, 0.1, 0.1), "cm"),
#     )
# ggpcaspruce_wet
# 
# # arrange
# ggpca <- ggarrange(
#     ggpcaoak_dry, ggpcaoak_wet,
#     ggpcaspruce_dry, ggpcaspruce_wet,
#     ncol = 2, nrow = 2,
#     common.legend = TRUE,
#     legend = "right",
#     align = "hv",
#     widths = c(1, 1), heights = c(1, 1)
# )
# ggpca
# 
# ggsave(
#     here('images/plots/ggpca.pdf'),
#     ggpca,
#     device = pdf,
#     width = 18,
#     height = 15,
#     units = 'cm'
# )
