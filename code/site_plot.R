here::i_am('code/site_plot.R')

library('here')
library('reshape')
library('magrittr')
library('ggplot2')
library('ggpubr')
#library('tikzDevice')
 
treat <- c( 'd', 'dh', 'dr', 'dhr', 'w', 'wh', 'wr', 'whr')
treat1 <- c( 'base', 'h', 'r', 'hr')
treat2 <- c( 'Base', 'H', 'CR', 'H+CR')

#vwc  <- read.csv(here('data/site/vwc/clean/vwc.csv'))
vwc  <- read.csv(here('data/site/vwc/clean/vwc_sum.csv'))
site <- read.csv(here('data/site/site/clean/site_sum.csv'))
climate <- read.csv(here('data/site/climate/clean/climate.csv'))

# add treatment1
vwc$treatment1 <-
                   ifelse(vwc$treatment %in% c("d", "w"), "base",
                   ifelse(vwc$treatment %in% c("dh", "wh"), "h",
                   ifelse(vwc$treatment %in% c("dr", "wr"), "r", "hr")))

vwc$treatment <- as.factor(vwc$treatment)
vwc$treatment1 <- as.factor(vwc$treatment1)
vwc$type <- as.factor(vwc$type)

# order
vwc$treatment <- factor(vwc$treatment, levels = treat)
vwc$treatment1 <- factor(vwc$treatment1, levels = treat1)

vwc <- subset(vwc, year == '2022')

# same for site
site$treatment1 <-
                   ifelse(site$treatment %in% c("d", "w"), "base",
                   ifelse(site$treatment %in% c("dh", "wh"), "h",
                   ifelse(site$treatment %in% c("dr", "wr"), "r", "hr")))

site$treatment <- as.factor(site$treatment)
site$treatment1 <- as.factor(site$treatment1)
site$type <- as.factor(site$type)

# order
site$treatment <- factor(site$treatment, levels = treat)
site$treatment1 <- factor(site$treatment1, levels = treat1)

site$variable <- factor(
    site$variable,
    levels = c("d_before", "d_after", "h_before", "h_after")
)

#vwc.leg <- c('d/w', 'H', 'CR', 'H+CR')
#vwc.labs <- c('Sessile oak', 'Norway spruce')
#vwc.col <- c('black', 'darkgrey')
#vwc.lty.col <- c('black', 'black', 'black', 'black',
#                 'darkgrey', 'darkgrey', 'darkgrey', 'darkgrey')
#vwc.lty <- c(
#    'solid', 'dashed', 'dotdash', 'longdash',
#    'solid', 'dashed', 'dotdash', 'longdash')
## 1 = solid, 2 = dashed, 3 = dotted, 4 = dotdash, 5 = longdash, 6 = twodash

# as.Date for ggplot x-axis
vwc$date <- as.Date(vwc$date)
climate$date <- as.Date(climate$date)

# range
#vwc_range <- range(vwc$date, na.rm = TRUE)
vwc_range <- as.Date(
    c('2022-04-30', '2022-09-02')) # to prevent cropping in ggvwc
climate <- subset(climate,
                  date >= vwc_range[1] &
                  date <= vwc_range[2])
t_range <- range(climate[
    climate$variable == "T", "value"], na.rm = TRUE)
rh_range <- range(climate[
    climate$variable == "RH", "value"], na.rm = TRUE)
vpd_range <- range(climate[
    climate$variable == "VPD", "value"], na.rm = TRUE)
scale_factor <- diff(rh_range) / diff(vpd_range)

facet_labels <- data.frame(
    species = c('db', 'sm'),
    label = c('Sessile oak', 'Norway spruce'),
    x = as.Date("2022-07-01"),
    y = c(50, 50)
)

#

ggvwc <-
    ggplot(vwc, aes(
        #x = date, y = value, color = type, linetype = treatment1)) +
        x = date, y = value, color = treatment1, linetype = type)) +
    #geom_vline(aes(xintercept = ), linetype = "dashed") +
    geom_line(linewidth = 0.25, na.rm = TRUE) +
    geom_errorbar(
        aes(ymin = value - sd, ymax = value + sd),
        width = 3, linetype = "solid",
        position = position_jitter(width = .5)) +
    geom_point(size = 2, position = position_jitter(width = .5), na.rm = TRUE) +
    #scale_linetype_manual(values = vwc.lty, labels = vwc.leg) +
    #scale_linetype_manual(values = vwc.lty) +
    #scale_colour_manual(values = vwc.col) +
    #scale_x_discrete(labels = treat2) +
    geom_text(data = facet_labels, aes(x = x, y = y, label = label), 
              inherit.aes = FALSE, size = 3) +
    scale_x_date(limits = vwc_range, date_breaks = "months", date_labels = "%b") +
    facet_wrap( ~ species, # https://stackoverflow.com/a/48860657
                ncol = 1,
                scales = 'fixed',
                labeller = labeller(species =
                                        c('db' = 'Sessile oak',
                                          'sm' = 'Norway spruce'))) +
    # https://stackoverflow.com/a/26798286
    #xlab('\nDate') + ylab('Volumetric water content (%)\n') + # note '\%' for TeX
    xlab('\nDate') + ylab('VWC\n') + # note '\%' for TeX
    labs(color = NULL, linetype = NULL) +
    #labs(color = 'Treatments\n', linetype = 'Type\n') +
    scale_color_brewer(type = 'qual', palette = 6, labels = treat2) + # seq/div/qual
    scale_linetype_manual(
        values = c("solid", "dashed"), labels = c("Dry", "Wet")) +
    #scale_color_grey() + # seq/div/qual
    #scale_color_brewer(type = 'qual', palette = 'Set1') +
    theme_bw() +
    theme(
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.spacing = unit(0.5, "lines"),
        strip.background = element_blank(), # remove facet header
        strip.text = element_blank(), # remove facet header
        #legend.background = element_rect(fill = "white", color = "darkgrey"), 
        #legend.position = c(0.70, 0.25),
        legend.position = 'right',
        legend.box = 'horizon',
        #legend.spacing.x = unit(1.0, "cm"), # add spacing
        legend.box.just = 'center', # just. titles
        plot.margin = unit(c(0.1, 0.1, 0.1, 0.1), "lines"),
        axis.title.y = element_text(margin = margin(r = -10)),
        axis.text = element_text(colour = "black"),
    ) +
    guides(
        color = guide_legend( # none
            override.aes = list(
                size = rel(2),
                label.position = "bottom",
                title.position = "left",
                title.vjust = 1
            )
        )
)
ggvwc

#ggclimate <-
#    ggplot(climate, aes(
#        x = date, y = value)) +
#    geom_line(color = 'grey', alpha = 0.7, na.rm = TRUE) +
#    geom_smooth(method = "gam", se = FALSE, color = 'black', linewidth = 0.5) +
#    #scale_x_date(date_breaks = "2 month" , date_labels = "%b %Y") +
#    scale_x_date(breaks = seq(as.Date("2022-01-01"), as.Date("2022-10-01"),
#                              by = "2 months"), date_labels = "%b") +
#    xlab('\nDate') + ylab(NULL) +
#    #ylab('VPD (kPa)\n') + # note '\%' for TeX
#    #labs(color = NULL, linetype = NULL) +
#    #labs(color = 'Treatments\n', linetype = 'Type\n') +
#    #scale_color_brewer(type = 'qual', palette = 3) + # seq/div/qual
#    #scale_color_grey() + # seq/div/qual
#    theme_bw() + theme(
#        panel.grid.major = element_blank(),
#        panel.grid.minor = element_blank(),
#        panel.spacing = unit(0.5, "lines"),
#        strip.background = element_blank(), # remove facet header
#        strip.placement =  'outside') +
#    facet_wrap(~ variable,
#               ncol = 1,
#               scales = 'free_y',
#               strip.position = "left", 
#               labeller = as_labeller(c(
#                   R = "R", # watts per m2
#                   T = "T",
#                   RH = "RH",
#                   VPD = "VPD"
#               ))
#               ) +
#    guides(
#        #linetype = FALSE,
#        color = guide_legend(
#            override.aes = list(
#                size = rel(2),
#                label.position = "bottom",
#                title.position = "left",
#                title.vjust = 1
#            )
#        )
#)
#ggclimate

# ribbon
t_ribbon_base <- reshape(
    climate[climate$variable %in% c("T", "T_min", "T_max"), ],
    idvar = "date",
    timevar = "variable",
    direction = "wide"
)

t_ribbon_down <- t_ribbon_base[, c("date", "value.T_min", "value.T")]
t_ribbon_up   <- t_ribbon_base[, c("date", "value.T", "value.T_max")]

ggt <-
    ggplot() +
    geom_ribbon(
        data = t_ribbon_down,
        aes(x = date, ymin = value.T_min, ymax = value.T, fill = 'Tmin'),
        #fill = RColorBrewer::brewer.pal(6, "Set1")[2],
        #color = RColorBrewer::brewer.pal(6, "Set1")[2],
        linewidth = 0.1,
        alpha = 0.6
    ) +
    geom_ribbon(
        data = t_ribbon_up,
        aes(x = date, ymin = value.T, ymax = value.T_max, fill = 'Tmax'),
        #fill = RColorBrewer::brewer.pal(6, "Set1")[1],
        #color = RColorBrewer::brewer.pal(6, "Set1")[1],
        linewidth = 0.1,
        alpha = 0.6
    ) +
    geom_line(
        data = climate[climate$variable == "T", ],
        #aes(x = date, y = value, color = variable),
        aes(x = date, y = value, color = 'T'),
        linewidth = 0.5, linetype = 'solid', na.rm = TRUE) +
    scale_y_continuous(name = 'T\n') +
    scale_x_date(limits = vwc_range, position = 'top',
                 date_breaks = "months", date_labels = "%b") +
    #scale_color_grey() +
    #scale_color_brewer(type = 'qual', palette = 6) +
    scale_fill_manual(
        values = c(
            "Tmin" = RColorBrewer::brewer.pal(6, "Set1")[2],
            "Tmax" = RColorBrewer::brewer.pal(6, "Set1")[1]
        ),
        labels = c(
            expression(T[max]),
            expression(T[min])
        )
    ) +
    scale_colour_manual(values = c("T" = "black")) +
    theme_bw() +
    theme(
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.spacing = unit(0.5, "lines"),
        strip.background = element_blank(),
        # remove facet header
        strip.placement =  'outside',
        axis.title.x = element_blank(),
        #axis.text.x = element_blank(),
        #axis.ticks.x = element_blank(),
        legend.position = 'none', 
        legend.title = element_blank(),
        plot.margin = unit(c(0.1, 0.1, 0.4, 0.1), "lines"),
        axis.title.y = element_text(margin = margin(r = -10)),
        axis.text = element_text(colour = "black"),
    )
ggt

ggvpd <-
    ggplot() +
    geom_line(
        data = climate[climate$variable == "RH", ],
        aes(x = date, y = value, color = variable),
        linetype = 'solid', na.rm = TRUE) +
    geom_line(
        data = climate[climate$variable == "VPD", ],
        aes(x = date, y = value * scale_factor, color = variable),
        linetype = 'solid', na.rm = TRUE) +
    scale_y_continuous(name = 'RH\n', sec.axis =
                           sec_axis( ~ . / scale_factor, name = 'VPD\n')) +
    scale_x_date(limits = vwc_range,
                 date_breaks = "months", date_labels = "%b") +
    #scale_color_grey() +
    scale_color_brewer(type = 'qual', palette = 6, direction = -1) +
    theme_bw() +
    theme(
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.spacing = unit(0.5, "lines"),
        strip.background = element_blank(),
        strip.placement =  'outside',
        axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        legend.title = element_blank(),
        plot.margin = unit(c(0.1, 0.1, 0.2, 0.1), "lines"),
        axis.title.y = element_text(margin = margin(r = -10)),
        axis.title.y.right = element_text(margin = margin(l = -10)),
        axis.text = element_text(colour = "black"),
    )
ggvpd

# combine
ggexp <- ggarrange(
    ggt,
    ggvpd,
    ggvwc,
    labels = 'auto',
    legend = 'right',
    ncol = 1,
    align = "v",
    heights = c(1, 1, 2.2),
    font.label = list(size = 11, face = 'plain')
)
ggexp

# run previous site.R

# # move letters at one level
# ph_plot <- ph_plot %>%
#     group_by(species, variable, treatment1) %>%
#     mutate(
#         y = max(y, na.rm = TRUE) * 1.08
#     ) %>%
#     ungroup()
# 
# # order again
# ph_plot$variable <- factor(
#     ph_plot$variable,
#     levels = c("d_before", "d_after", "h_before", "h_after")
# )

# plot

#ggsite <-
#    ggplot(site,
#           aes(x = treatment1, y = value,
#               color = treatment1, shape = type)) +
#    geom_errorbar(
#        aes(ymin = value - sd, ymax = value + sd),
#        width = .5, position = position_dodge(width = .75)) +
#    geom_point(size = 2, na.rm = TRUE,
#               position = position_dodge(width = .75)) +
#    facet_grid(variable ~ species,
#               scales = "free_y",
#               switch = "y",
#               labeller = labeller(species =
#                                        c('db' = 'Sessile oak',
#                                          'sm' = 'Norway spruce'
#                                          ),
#                                   variable = as_labeller(
#                                       c(
#                                           d_before  = "D[0]",
#                                           d_after = "D[1]",
#                                           h_before   = "H[0]",
#                                           h_after  = "H[1]"
#                                       ),
#                                       label_parsed
#                                       ))) +
#    xlab("\nTreatment") +
#    #ylab("Mean +- SD\n") +
#    labs(x = NULL, y = NULL, color = NULL, shape = NULL) +
#    scale_color_brewer(type = "qual", palette = 6, labels = treat2) +
#    scale_shape_manual(
#        values = c(dry = 16, wet = 1), labels = c("Dry", "Wet")) +
#    scale_x_discrete(labels = treat2) +
#    theme_bw() +
#    theme(
#        panel.grid.major = element_blank(),
#        panel.grid.minor = element_blank(),
#        panel.spacing = unit(0.5, "lines"),
#        strip.background = element_blank(), # remove facet header
#        #strip.text = element_blank(), # remove facet header
#        #legend.background = element_rect(fill = "white", color = "darkgrey"), 
#        #legend.position = c(0.70, 0.25),
#        legend.position = 'right',
#        legend.box = 'horizon',
#        #legend.spacing.x = unit(1.0, "cm"), # add spacing
#        legend.box.just = 'center', # just. titles
#        plot.margin = unit(c(0.1, 0.1, 0.1, 0.1), "lines"),
#        axis.text.x = element_text(angle = 45, hjust = 1),
#        axis.title.y = element_text(margin = margin(r = -10)),
#        strip.placement = 'outside'
#    ) +
#    guides(
#        color = guide_legend( # none
#            override.aes = list(
#                size = rel(2),
#                label.position = "bottom",
#                title.position = "left",
#                title.vjust = 1
#            )))
#ggsite

#ggsite <- ggsite +
#    geom_text(
#        data = ph_plot,
#        aes(x = treatment1, y = y, label = .group, group = type),
#        position = position_dodge(width = 0.75),
#        inherit.aes = FALSE,
#        size = 3
#    )
#ggsite

# before/after

#

site_ba <- site %>%
  tidyr::separate(variable, into = c("variable1", "time"), sep = "_") %>%
  dplyr::mutate(time = factor(time, levels = c("before", "after")))

ggsite <-
    ggplot(site_ba,
           aes(
               x = time,
               y = value,
               color = treatment1,
               shape = type,
               group = interaction(treatment1, type)
           )) +
    geom_errorbar(
        aes(ymin = value - sd, ymax = value + sd),
        width = .4,
        position = position_dodge(width = .4)
    ) +
    geom_line(color = 'darkgrey', alpha = 0.3, position = position_dodge(width = .4)) +
    geom_point(size = 2, position = position_dodge(width = .4)) +
    facet_grid(
        variable1 ~ species,
        scales = "free_y",
        switch = "y",
        labeller = labeller(
            species = c(db = "Sessile oak", sm = "Norway spruce"),
            variable1 = c(d = "Diameter", h = "Height")
        )
    ) +
    scale_x_discrete(labels = c(before = "Before", after = "After")) +
    scale_color_brewer(type = "qual",
                       palette = 6,
                       labels = treat2) +
    scale_shape_manual(values = c(dry = 16, wet = 1),
                       labels = c("Dry", "Wet")) +
    labs(
        x = NULL,
        y = NULL,
        color = NULL,
        shape = NULL
    ) +
    theme_bw() +
    theme(
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        strip.background = element_blank(),
        legend.position = "right",
        #axis.text.x = element_text(angle = 45, hjust = 1),
        strip.placement = "outside",
        axis.text = element_text(colour = "black"),
    )
ggsite

#

# ggsave
# A4: 21,0 × 29,7 cm
ggsave(
    plot = ggexp,
    device = 'pdf',
    width = 10,
    height = 20,
    units = 'cm',
    here('images/plots/ggexp.pdf')
)

# ggsave
ggsave(
    plot = ggsite,
    width = 15,
    height = 15,
    units = 'cm',
    here('images/plots/ggsite.pdf')
)
