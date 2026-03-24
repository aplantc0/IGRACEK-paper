here::i_am('code/anatomy_plot.R')

library('here')
library('reshape')
library('ggplot2')
library('ggpubr')

dbsm  <- read.csv(here('data/dbsm.csv'))

treat <- c( 'd', 'dh', 'dr', 'dhr', 'w', 'wh', 'wr', 'whr')
treat1 <- c( 'base', 'h', 'r', 'hr')
treat2 <- c( 'Base', 'H', 'CR', 'H+CR')

# year
#dbsm <- subset(dbsm, year == '2021')
#dbsm <- subset(dbsm, year == '2022')

# as factor
dbsm$treatment <- as.factor(dbsm$treatment)
dbsm$treatment1 <- as.factor(dbsm$treatment1)
dbsm$type <- as.factor(dbsm$type)
dbsm$year <- as.factor(dbsm$year)

# # order
dbsm$treatment <- factor(dbsm$treatment, levels = treat)
dbsm$treatment1 <- factor(dbsm$treatment1, levels = treat1)

# spruce NA's
dbsm <- dbsm[complete.cases(dbsm), ]

# # vars
oak <- subset(dbsm, species == "db")
spruce <- subset(dbsm, species == "sm")
# 
# unique var names
oak_vars <- unique(oak$variable)
names(oak_vars) <- print(oak_vars)
spruce_vars <- unique(spruce$variable)
names(spruce_vars) <- print(spruce_vars)

# custom vars to plot
oak_vars <- c('TRW', 'F_x', 'TVLA', 'D_h')
names(oak_vars) <- print(oak_vars)
spruce_vars <- c('TRW', 'F_x', 'LW_perc', 'D_h')
names(spruce_vars) <- print(spruce_vars)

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

#

# single plot
ggdh <-
    ggplot(
        subset(oak, variable == oak_vars["D_h"]),
        aes(x = treatment1, y = value, color = year)) +
    #labs(
    #    x = "Treatment",
    #    #x = NULL,
    #    #y = oak_vars[1]
    #    ) +
    geom_boxplot(
        #outlier.colour = "black",
        outlier.shape = 1,
        outlier.size = 2,
        staplewidth = 0.5,
        #coef = Inf,
        #coef = 1,
        #coef = 1.5,
    ) +
    stat_summary(
        fun = "mean",
        geom = "point",
        shape = 19,
        size = 2,
        position = position_dodge(width = .75), 
    ) +
    facet_grid(. ~ type, scales = "free") +
    scale_color_grey(start = 0.8, end = 0.2) + 
    theme_bw() +
    theme(
        #axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        plot.title = element_text(hjust = 0.5),
        strip.background = element_blank()
    )
#ggdh

# common plot
ggoakall <- list()
ggspruceall <- list()

for (x in oak_vars) {
    ggoakall[[x]] <- ggplot(
            subset(oak, variable == oak_vars[x]),
            aes(x = treatment1, y = value, color = year)) +
        labs(
            #x = "treatment",
            x = NULL,
            #y = oak_vars[x]
            y = mylabs[oak_vars[x]],
            #color = 'Year'
            ) +
        geom_boxplot(
            #outlier.colour = "black",
            outlier.shape = 1,
            outlier.size = 1,
            staplewidth = 0.5,
            coef = Inf,
            #coef = 1,
            #coef = 1.5,
        ) +
        stat_summary(
            fun = "mean",
            geom = "point",
            shape = 19,
            size = 2,
            position = position_dodge(width = .75),
        ) +
        facet_grid(. ~ type, scales = "free",
                   labeller = labeller(
                       type = c('dry' = 'Dry',
                                'wet' = 'Wet'))) +
        scale_color_grey(start = 0.8, end = 0.2) +
        scale_x_discrete(labels = treat2) +
        theme_bw() +
        theme(
            #axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
            legend.title = element_blank(),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
            plot.title = element_text(hjust = 0.5),
            axis.text.x = element_text(angle = 45, hjust = 1),
            strip.background = element_blank(),
            axis.text = element_text(colour = "black"),
        )
}

for (x in spruce_vars) {
    ggspruceall[[x]] <- ggplot(
            subset(spruce, variable == spruce_vars[x]),
            aes(x = treatment1, y = value, color = year)) +
        labs(
            #x = "treatment",
            x = NULL,
            #y = spruce_vars[x]
            y = mylabs[spruce_vars[x]],
            #color = 'Year'
            ) +
        geom_boxplot(
            #outlier.colour = "black",
            outlier.shape = 1,
            outlier.size = 1,
            staplewidth = 0.5,
            coef = Inf,
            #coef = 1,
            #coef = 1.5,
        ) +
        stat_summary(
            fun = "mean",
            geom = "point",
            shape = 19,
            size = 2,
            position = position_dodge(width = .75),
        ) +
        facet_grid(. ~ type, scales = "free",
                   labeller = labeller(
                       type = c('dry' = 'Dry',
                                'wet' = 'Wet'))) +
        scale_color_grey(start = 0.8, end = 0.2) +
        scale_x_discrete(labels = treat2) +
        theme_bw() +
        theme(
            #axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
            legend.title = element_blank(),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
            plot.title = element_text(hjust = 0.5),
            axis.text.x = element_text(angle = 45, hjust = 1),
            strip.background = element_blank(),
            axis.text = element_text(colour = "black"),
        )
}

# arrange
ggoak <- ggarrange(
    plotlist = ggoakall,
    ncol = 2, nrow = 2,
    common.legend = TRUE,
    align = 'hv', # !
    legend = 'right',
    #widths = c(2, 1, 1),
    labels = 'auto',
    #labels = params,
    hjust = -1.5,
    vjust = 1.5,
    font.label = list(size = 11, face = 'plain')
)
ggoak

ggspruce <- ggarrange(
    plotlist = ggspruceall,
    ncol = 2, nrow = 2,
    common.legend = TRUE,
    align = 'hv', # !
    legend = 'right',
    #widths = c(2, 1, 1),
    labels = 'auto',
    #labels = params,
    hjust = -1.5,
    vjust = 1.5,
    font.label = list(size = 11, face = 'plain')
)
ggspruce

#

ggsave(
    here('images/plots/ggoak.pdf'),
    plot = ggoak,
    device = 'pdf',
    width = 18,
    height = 15,
    units = 'cm'
)
ggsave(
    here('images/plots/ggspruce.pdf'),
    plot = ggspruce,
    device = 'pdf',
    width = 18,
    height = 15,
    units = 'cm'
)
