here::i_am('code/site.R')

library('here')
library('reshape')
library('magrittr')
library('dplyr')
library('tidyr')
library('emmeans')
library('multcomp')
 
treat <- c( 'd', 'dh', 'dr', 'dhr', 'w', 'wh', 'wr', 'whr')

vwc  <- read.csv(here('data/site/vwc/raw/vwc.csv'))
site <- read.csv(here('data/site/site/raw/site.csv'))
climate <- read.csv(here('data/site/climate/raw/climate.csv'))
t <- read.csv(here('data/site/climate/raw/t_minmax.csv'))

site <- subset(site, experiment == 'exp')

climate$date <- climate$Time ; climate$Time <- NULL
climate$date <- as.Date(climate$date, format = '%m/%d/%Y %H:%M')
climate$doy <- as.numeric(format(climate$date, format = '%j'))
climate <- subset(climate, date >= '2021-10-11' & date <= '2022-10-11')
#climate <- subset(climate, date >= '2022-05-02' & date <= '2022-08-31') # fit vwc

# merge tmin tmax
t$date <- t$Time ; t$Time <- NULL
t$date <- as.Date(t$date, format = '%m/%d/%Y %H:%M')
t$doy <- as.numeric(format(t$date, format = '%j'))
t <- subset(t, date >= '2021-10-11' & date <= '2022-10-11')

# compare
cmp_T <- merge(
    climate[, c("date", "T")],
    t[, c("date", "T")],
    by = "date",
    all = FALSE,
    suffixes = c("_climate", "_t")
)

#plot(
#    cmp_T$T_t,
#    cmp_T$T_climate,
#    xlab = "T (t dataset)",
#    ylab = "T (climate dataset)",
#    pch = 16
#)
#abline(0, 1, col = "red")

cor(cmp_T$T_climate, cmp_T$T_t, use = "complete.obs") # 0.9978519

# drop identical T
t <- t[, c("date", "T_min", "T_max")]

climate2 <- merge(
    climate,
    t,
    by = "date",
    all.x = TRUE
)

# replace
climate <- climate2 ; rm(climate2, cmp_T)

# though we probably need to calculate the maximum VPD from the daily data
#climate$SVP <- 610.78*exp(climate$T/(climate$T+237.3)*17.2694)
#climate$SVP <- 0.61078*exp(17.27/(climate$T+237.3))
climate$SVP <- 0.61078 * exp((17.27 * climate$T) / (climate$T + 237.3))
climate$VPD <- climate$SVP * (1 - (climate$RH / 100)) # kPa
#climate$VPD <- climate$SVP*(1-(climate$RH/100))*1000 # Pa
#climate$VPD <- climate$SVP*(1-(climate$RH/100))*10 # kPa
climate$SVP <- NULL

# reorder treatments for plot
vwc$treatment  <- factor(vwc$treatment,  levels = treat, ordered = TRUE)
site$treatment <- factor(site$treatment, levels = treat, ordered = TRUE)

vwc$sd <- NULL
#vwc <- melt(vwc,
#         id.vars = c('seedling', 'species', 'treatment'),
#         variable = 'date')
#vwc$year <- ifelse(grepl('2021', vwc$date), '2021', '2022')
climate$year <- ifelse(grepl('2021', climate$date), '2021', '2022')
vwc$type <- ifelse(grepl('d', vwc$treatment), 'dry', 'wet')
site$type <- ifelse(grepl('d', site$treatment), 'dry', 'wet')

#vwc$date <- gsub('X', '', vwc$date)
vwc$date <- as.Date(vwc$date, format = '%e.%m.%Y')
vwc$doy <- as.numeric(format(vwc$date, "%j"))

# mean+sd by treatments
vwc_sum <- vwc %>%
    group_by(species, treatment, year, date, doy, type) %>%
    summarise_at(vars(value),
                 list(mean = mean,
                      sd = sd)) %>%
    as.data.frame()
vwc_sum %>% head
colnames(vwc_sum)[which(names(vwc_sum) == 'mean')] <- 'value'

site_sum <- site %>%
    group_by(species, treatment, type) %>%
    summarise_at(vars(c(d_before, d_after, h_before, h_after)),
                 #list(mean = mean,
                 #     sd = sd)) %>%
                 list(
                     mean = ~mean(.x, na.rm = TRUE),
                     sd   = ~sd(.x, na.rm = TRUE)
                 )) %>%
    as.data.frame()

site_sum <- site_sum %>%
    pivot_longer(
        cols = c(d_before_mean, d_after_mean, h_before_mean, h_after_mean,
                 d_before_sd,   d_after_sd,   h_before_sd, h_after_sd),
        names_to = c("variable", "stat"),
        names_pattern = "(d_before|d_after|h_before|h_after)_(mean|sd)",
        values_to = "value"
    ) %>%
    pivot_wider(
        names_from = stat,
        values_from = value
    )
colnames(site_sum)[which(names(site_sum) == 'mean')] <- 'value'
site_sum %>% head

# post hoc

# factors
site$treatment <- as.character(site$treatment)

site$treatment1 <- ifelse(site$treatment %in% c("d","w"), "base",
                   ifelse(site$treatment %in% c("dh","wh"), "h",
                   ifelse(site$treatment %in% c("dr","wr"), "r",
                   ifelse(site$treatment %in% c("dhr","whr"), "hr", NA))))

site$treatment1 <- factor(
  site$treatment1,
  levels = c("base","h","r","hr")
)

# to long
site_long <- site %>%
    pivot_longer(
        cols = c(d_before, d_after, h_before, h_after),
        names_to = "variable",
        values_to = "value"
    )

# post-hoc letters
ph <- site_long %>%
    group_by(species, variable) %>%
    do({
        m <- lm(value ~ treatment1 * type, data = .)
        multcomp::cld(
            emmeans::emmeans(m, ~ treatment1 | type),
            Letters = letters,
            adjust = "tukey"
        ) %>% as.data.frame()
    }) %>%
    ungroup()

# y pos
ypos <- site_long %>%
    group_by(species, variable, treatment1, type) %>%
    summarise(y = max(value, na.rm = TRUE), .groups = "drop")

# join letters and pos
ph_plot <- ph %>%
    mutate(treatment1 = as.character(treatment1)) %>%
    left_join(
        ypos %>% mutate(treatment1 = as.character(treatment1)),
        by = c("species","variable","treatment1","type")
    ) %>%
    mutate(
        treatment1 = factor(treatment1, levels = levels(site$treatment1))
    )

# now do the plot in site_plot.R

# climate melt
climate <- melt(climate, id.vars = c('date', 'doy', 'year'))

# write
write.csv(vwc, row.names = FALSE, here('data/site/vwc/clean/vwc.csv'))
write.csv(vwc_sum, row.names = FALSE, here('data/site/vwc/clean/vwc_sum.csv'))
write.csv(site_sum, row.names = FALSE, here('data/site/site/clean/site_sum.csv'))
write.csv(climate, row.names = FALSE, here('data/site/climate/clean/climate.csv'))
