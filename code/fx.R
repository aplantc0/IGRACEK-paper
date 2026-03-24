here::i_am('code/fx.R')

library('here')
library('reshape')
library('reshape2')
library('magrittr')
library('ggplot2')
library('ggpubr')

treat <- c( 'd', 'dh', 'dr', 'dhr', 'w', 'wh', 'wr', 'whr')
treat2 <- c( 'Base', 'H', 'CR', 'H+CR')

oak    <- read.csv(here('data/anatomy/oak/clean/oak_all.csv'))
spruce <- read.csv(here('data/anatomy/spruce/clean/spruce_all.csv'))
funct  <- read.csv(here('data/functional/clean/functional.csv'))

# unify dfs
oak$species    <- 'db'
spruce$species <- 'sm'
funct$variable <- 'F_x'

# filter for 2022
#oak <- subset(oak, subset = year == '2022')
#spruce <- subset(spruce, subset = year == '2022')
#funct <- subset(funct, subset = year == '2022')

# all with 2021
funct <- subset(funct, subset = year != 'total')
funct <- funct[!grepl("sm101", funct$seedling), ]

# cat
fx <- rbind(oak, spruce, funct)

# oak

# filter for species and vars
oakfx <- subset(
    fx, species == 'db' & variable %in% c(
        'TRW', 'D_h', 'V_a', 'TVLA', 'F_x'))
oakfx %>% head

# reorder treatments for plot
oakfx$treatment <- factor(
    oakfx$treatment, levels = treat, ordered = TRUE)

# reshape to get variables as cols
oakfx <- cast(oakfx, value = 'value')
oakfx %>% head

# spruce

# filter for species and vars
sprucefx <- subset(
    fx, species == 'sm' & variable %in% c(
        'TRW', 'TD_EW', 'CWT_EW', 'TD_LW',
        'CWT_LW', 'LW_perc', 'F_x', 'D_h'))
sprucefx %>% head

# reorder treatments for plot
sprucefx$treatment <- factor(
    sprucefx$treatment, levels = treat, ordered = TRUE)

#sprucefx$seedling <- NULL

# reshape to get variables as cols
sprucefx <- cast(sprucefx, value = 'value')
sprucefx %>% head

# !fixed
# # deal with spruce df
# # because of sm[1-5]
# # https://www.reddit.com/r/rstats/comments/184a5xc/
# sprucefx$seedling <- NULL
# 
# f <- function(x){
#     no_rows <- length(x)
#     v <- x[!is.na(x)]
#     length(v) <- no_rows
#     v
# }
# 
# x <- subset(sprucefx, subset = treatment == 'd')
# y <- as.data.frame(lapply(x, f)) %>% na.omit()
# 
# a <- NULL
# for (x in treat) {
#      a[[x]] <- subset(sprucefx, subset = treatment == x)
#      a[[x]] <- as.data.frame(lapply(a[[x]], f)) %>% na.omit()
#
# }
# 
# sprucefx <- do.call(rbind, a)

# prepare complete df
oakfx %>% head
sprucefx %>% head

#oakfx$seedling <- NULL # rm one col
oakfx_melted <- melt(
    oakfx, id.vars = c("treatment", "seedling", "year", "type", "species"),
    variable.name = "variable", value.name = "value"
)
#oakfx_melted <- subset(oakfx_melted, variable != 'seedling')
sprucefx_melted <- melt(
    sprucefx, id.vars = c("treatment", "seedling",  "year", "type", "species"),
    variable.name = "variable", value.name = "value"
)
setdiff(names(oakfx_melted), names(sprucefx_melted)) # check diff
dbsm <- rbind(oakfx_melted, sprucefx_melted)

# add treatment1 for two-way anova
dbsm$treatment1 <- ifelse(dbsm$treatment %in% c("d", "w"), "base",
                   ifelse(dbsm$treatment %in% c("dh", "wh"), "h",
                   ifelse(dbsm$treatment %in% c("dr", "wr"), "r", "hr")))

dbsm$value <- signif(dbsm$value, 4) # signif digits
write.csv(dbsm, here('data/dbsm.csv'), row.names = FALSE)

#

oakfx$treatment1 <- ifelse(oakfx$treatment %in% c("d", "w"), "base",
                   ifelse(oakfx$treatment %in% c("dh", "wh"), "h",
                   ifelse(oakfx$treatment %in% c("dr", "wr"), "r", "hr")))
sprucefx$treatment1 <- ifelse(sprucefx$treatment %in% c("d", "w"), "base",
                   ifelse(sprucefx$treatment %in% c("dh", "wh"), "h",
                   ifelse(sprucefx$treatment %in% c("dr", "wr"), "r", "hr")))

treat <- c( 'd', 'dh', 'dr', 'dhr', 'w', 'wh', 'wr', 'whr')
treat1 <- c( 'base', 'h', 'r', 'hr')

# as factor
oakfx$treatment <- as.factor(oakfx$treatment)
oakfx$treatment1 <- as.factor(oakfx$treatment1)
oakfx$type <- as.factor(oakfx$type)
sprucefx$treatment <- as.factor(sprucefx$treatment)
sprucefx$treatment1 <- as.factor(sprucefx$treatment1)
sprucefx$type <- as.factor(sprucefx$type)

# order
oakfx$treatment <- factor(oakfx$treatment, levels = treat)
oakfx$treatment1 <- factor(oakfx$treatment1, levels = treat1)
sprucefx$treatment <- factor(sprucefx$treatment, levels = treat)
sprucefx$treatment1 <- factor(sprucefx$treatment1, levels = treat1)

# make plot oak_dh vs oak_fx
ggfxoak <-
    ggplot(oakfx, aes(
        y = D_h, x = F_x, color = treatment1)) +
        #y = D_h, x = F_x, color = treatment1, shape = year)) +
    #xlab('\nFunctional xylem') +
    #ylab('Hydraulic diameter\n') +
    #ylab('Hydraulic conductivity\n') +
    xlab(expression(F[X])) +
    ylab(expression(D[H])) +
    geom_point(size = 2) +
    #geom_smooth(
    #    data = subset(oakfx, treatment1 %in% c("base", "r")),
    #    method = "lm", se = FALSE, linewidth = 1.0
    #    ) +
    facet_grid(~ type,
               scales = "fixed",
               labeller = labeller(type =
                   c('dry' = 'Sessile oak - dry',
                     'wet' = 'Sessile oak - wet'))
               ) +
    #scale_color_brewer(type = 'div', palette = 5) +
    scale_color_brewer(type = 'qual', palette = 6, labels = treat2) +
    scale_shape_manual(values = c(1, 16)) + # 3, 16
    scale_x_continuous(limits = c(0, 100),
                       breaks = c(0, 25, 50, 75, 100)) +
    theme_bw() +
    theme(
        legend.position = 'right',
        legend.title = element_blank(),
        #axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.spacing = unit(0.5, "lines"),
        plot.title = element_text(hjust = 0.5),
        strip.background = element_blank(), # remove facet header
        strip.placement =  'outside' 
    )
ggfxoak

#

# make plot td vs cwt
ggfxspruce <-
    ggplot(sprucefx, aes(
        #y = D_h, x = F_x, color = treatment1, shape = year)) +
        y = D_h, x = F_x, color = treatment1)) +
    geom_point(size = 2, na.rm = TRUE) +
    xlab(expression(F[X])) +
    ylab(expression(D[H])) +
    #geom_point(size = 3, na.rm = TRUE) +
    #geom_smooth(
    #    data = subset(sprucefx, treatment1 %in% c("base", "r")),
    #    method = "lm", se = FALSE, linewidth = 1.0
    #    ) +
    facet_grid(~ type,
               scales = "fixed",
               labeller = labeller(type =
                   c('dry' = 'Norway spruce - dry',
                     'wet' = 'Norway spruce - wet'))
               ) +
    #scale_color_brewer(type = 'div', palette = 5) +
    scale_color_brewer(type = 'qual', palette = 6, labels = treat2) +
    scale_shape_manual(values = c(1, 16)) + # 3, 16
    scale_x_continuous(limits = c(0, 100),
                       breaks = c(0, 25, 50, 75, 100)) +
    theme_bw() +
    theme(
        legend.position = 'right',
        legend.title = element_blank(),
        #axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.spacing = unit(0.5, "lines"),
        plot.title = element_text(hjust = 0.5),
        strip.background = element_blank(), # remove facet header
        strip.placement =  'outside'
    )
ggfxspruce

ggfx <- ggarrange(
    ggfxoak, ggfxspruce,
    #labels = c("Sessile oak", "Norway spruce"),
    ncol = 1, nrow = 2,  
    common.legend = TRUE,
    legend = 'right',
    #labels = 'auto',
    font.label = list(size = 11, face = 'plain')
)
ggfx

ggsave(here('images/plots/ggfx.pdf'), plot = ggfx,
       device = 'pdf', width = 12, height = 15, units = 'cm')
