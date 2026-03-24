here::i_am('code/oak.R')

library('here')
library('reshape')
library('magrittr')
 
file_ls    <- NULL
oak_import <- NULL
oak        <- NULL
oak_ls     <- NULL
oak_df     <- NULL
oak_means  <- NULL
oak_means_2021 <- NULL
oak_means_2022 <- NULL
oak_means_2021_sd <- NULL
oak_means_2022_sd <- NULL

file_ls <- list.files(path = here('data/anatomy/oak/raw'),
             full.names = TRUE, recursive = TRUE,
             pattern = '.csv$', all.files = FALSE) # excl. hidden
 
# import *.csv
oak_import <- lapply(setNames(file_ls, make.names(
    gsub(".*raw/|*.csv$", "", file_ls) # |*.csv$ -- remove .csv at the end
)),
read.csv, row.names = ) # 1st col name

# import trw with a bunch of all csv's
oak_trw <- oak_import$oak_trw
oak_import$oak_trw <- NULL

# extract total ROI area from raw data
# in raw data the first and last values are ROI areas; so remove them
# upd: also append TRW from additional measurements
for (x in names(oak_import)) {
    oak[[x]]$Area_roi <- oak_import[[x]]$Area[1]
    oak[[x]]$V_a_ind <- oak_import[[x]]$Area[ # ind -- individual m-t
        2:(length(oak_import[[x]]$Area) - 1)]
    for (y in 1:length(oak_trw$TRW)) {
        oak[[x]]$TRW <- oak_trw$TRW[oak_trw$seedling == x]
    }
}

# D is the diameter and η is the viscosity index of water
# (1.002 × 10^−9 MPa s at 20◦C).
# K_h is the hydraulic conductivity [m^4/MPa^−1 × s^−1] 
# and R_l is the m^−4 MPa s lumen resistivity [MPa × s/m^−4 ].

# Constants, Tyree & Zimmermann, 2002
p <- 998.21 
n <- 1.002e-09

# 10^-6 can be written as 1/10^6 which is 1/1000000.
for (x in names(oak)) {
    # Threshold EW and LW based on ind. vessel area
    #oak[[x]]$V_a_ind_EW <- subset(oak[[x]]$V_a_ind, oak[[x]]$V_a_ind > 1000)
    #oak[[x]]$V_a_ind_LW <- subset(oak[[x]]$V_a_ind, oak[[x]]$V_a_ind < 1000)
    # Equivalent circle diameter, um
    oak[[x]]$D_circle <- sqrt(4*oak[[x]]$V_a_ind/pi)
    # Threshold EW and LW based on vessel diameter
    #oak[[x]]$D_circle_EW <-
    #    subset(oak[[x]]$D_circle, oak[[x]]$D_circle > 50)
    #oak[[x]]$D_circle_LW <- 
    #    subset(oak[[x]]$D_circle, oak[[x]]$D_circle <= 50)
    #oak[[x]]$D_circle_EW <- sqrt(4*oak[[x]]$V_a_ind_EW/pi)
    #oak[[x]]$D_circle_LW <- sqrt(4*oak[[x]]$V_a_ind_LW/pi)
    # Hydraulic diameter, um (after Tyree & Zimmermann, 2002)
    oak[[x]]$D_h <-
        ( sum(oak[[x]]$D_circle^4) /
              length(oak[[x]]$D_circle) )^(1/4)
    #oak[[x]]$D_h_EW <-
    #    ( sum(oak[[x]]$D_circle_EW^4) /
    #          length(oak[[x]]$D_circle_EW) )^(1/4)
    #oak[[x]]$D_h_LW <-
    #    ( sum(oak[[x]]$D_circle_LW^4) /
    #          length(oak[[x]]$D_circle_LW) )^(1/4)
    # D_circle mean, um
    #oak[[x]]$D_circle_mean <- mean(oak[[x]]$D_circle)
    #oak[[x]]$D_circle_mean_EW <- mean(oak[[x]]$D_circle_EW)
    #oak[[x]]$D_circle_mean_LW <- mean(oak[[x]]$D_circle_LW)
    # D_circle max, um
    #oak[[x]]$D_circle_max <- max(oak[[x]]$D_circle)
    # Mean vessel area, um^2
    oak[[x]]$V_a <- mean(oak[[x]]$V_a_ind)
    #oak[[x]]$V_a_EW <- mean(oak[[x]]$V_a_ind_EW)
    #oak[[x]]$V_a_LW <- mean(oak[[x]]$V_a_ind_LW)
    # Total vessel area, um^2
    oak[[x]]$V_a_total <- sum(oak[[x]]$V_a_ind)
    #oak[[x]]$V_a_total_EW <- sum(oak[[x]]$V_a_ind_EW)
    #oak[[x]]$V_a_total_LW <- sum(oak[[x]]$V_a_ind_LW)
    # Total vessel lumen area per square (TLVA), %
    # Lotfiomran2015 in Janko's paper
    oak[[x]]$TVLA <-
        oak[[x]]$V_a_total / oak[[x]]$Area_roi * 100
    #oak[[x]]$TVLA_EW <-
    #    oak[[x]]$V_a_total_EW / oak[[x]]$Area_roi * 100
    #oak[[x]]$TVLA_LW <-
    #    oak[[x]]$V_a_total_LW / oak[[x]]$Area_roi * 100
    # Vessel density, n per mm2
    oak[[x]]$V_d <- length(oak[[x]]$V_a_ind) /
        oak[[x]]$Area_roi * 10^6
    #oak[[x]]$V_d_EW <- length(oak[[x]]$V_a_ind_EW) /
    #    oak[[x]]$Area_roi * 10^6
    #oak[[x]]$V_d_LW <- length(oak[[x]]$V_a_ind_LW) /
    #    oak[[x]]$Area_roi * 10^6
    # Carlquist vulnerability index
    #oak[[x]]$VI <- oak[[x]]$D_circle_mean / oak[[x]]$V_d
    # Hydraulic conductivity K_h and
    # lumen resistivity R_l based on HPL
    oak[[x]]$K_h <- # Scholz, 2013
        (pi*oak[[x]]$D_h^4 / 128*n)
    #oak[[x]]$K_h_Tyree <-
    #    (pi*p/128*n) * sum( oak[[x]]$D_circle^4 )
    #oak[[x]]$K_h_Marko <-
    #    pi*p/n/8 * (
    #        (oak[[x]]$D_h/2 * 1/10^6)^4
    #        ) * oak[[x]]$V_d * 10^6
    #oak[[x]]$R_l <- 128*n / pi*oak[[x]]$D_h^4
}

# # check vessel diameter distribution
# x <- subset(oak, grepl(pattern = 'd_', names(oak)))
# y <- list()
# 
# for (i in names(x)) {
#     y[[i]] <- print(x[[i]]$D_circle)
# }
# y$d_db72_2022 %>% hist
# 
# # check vessel diameter distribution total per treatment
# x <- subset(oak, grepl(pattern = 'd_', names(oak)))
# y <- NULL
# 
# for (i in names(x)) {
#     y <- append(y, print(x[[i]]$D_circle))
# }
# y %>% hist

# parameter selection
params <-
    c(
        #'Area_roi',
        'TRW',
        'D_h',
        #'D_h_EW',
        #'D_h_LW',
        #'D_circle_mean',
        #'D_circle_max',
        'V_a',
        #'V_a_EW',
        #'V_a_LW',
        #'V_a_total',
        'TVLA'
        #'TVLA_EW',
        #'TVLA_LW',
        #'V_d',
        #'V_d_EW',
        #'V_d_LW',
        #'VI'
        #'K_h'
    )

treat <- c( 'd', 'dh', 'dr', 'dhr', 'w', 'wh', 'wr', 'whr', 'c')
years <- c('2021', '2022')

# make list of params
for (x in names(oak)) {
    for (y in params) {
      oak_ls[[y]] <- (do.call(rbind,
                sapply(names(oak), FUN = function(x)
                        oak[[x]][[y]], simplify = FALSE))
                )
    }
}

# make df from list of params
for (x in names(oak_ls)) {
    oak_df[[x]] <- as.data.frame(oak_ls[[x]])
}

# merge all dfs from the list into a single df
# https://stackoverflow.com/a/50993424
oak_all <- lapply(oak_df, function(x) cbind(seedling = rownames(x), x))
oak_all <- Reduce(function(x, y) {
    z <- merge(x, y, all = TRUE, by = 0)
    rownames(z) <- z[[1]]
    z[-1]},
    oak_df)
colnames(oak_all) <- params

# split by years
## 2021
oak_all_2021 <- oak_all
colnames(oak_all_2021) <-
    sapply(colnames(oak_all_2021), function(x) {
        paste(x, years[1], sep = '_')
    })
oak_all_2021 <- oak_all_2021[grep(years[1], row.names(oak_all_2021)),]

## 2022
oak_all_2022 <- oak_all
colnames(oak_all_2022) <-
    sapply(colnames(oak_all_2022), function(x) {
        paste(x, years[2], sep = '_')
    })
oak_all_2022 <- oak_all_2022[grep(years[2], row.names(oak_all_2022)),]

## bind all together
oak_all_cbind <- cbind(oak_all_2021, oak_all_2022)
# or
row.names(oak_all_cbind) <- gsub('_202.', '', row.names(oak_all_cbind))

# treatment code allocation
oak_all$treatment <- gsub("_db.*", "", row.names(oak_all))
# or
oak_all_cbind$treatment <- gsub("_db.*", "", row.names(oak_all_cbind))

# reorder treatments
oak_all_cbind <- oak_all_cbind[
    order(unlist(sapply(
        oak_all_cbind$treatment, function(x) which(treat == x)))), ]

# seedling col and rm rownames
oak_all_cbind$seedling <- row.names(oak_all_cbind)
row.names(oak_all_cbind) <- NULL

# melt
oak_all_cbind_melt <- melt(oak_all_cbind, id.vars = c('treatment', 'seedling'))
# if col contains '2021', put '2021' in value; otherwise '2022;
oak_all_cbind_melt$year <- ifelse(
    grepl('2021', oak_all_cbind_melt$variable), '2021', '2022')
# trunc variable name
oak_all_cbind_melt$variable <- gsub('_202[12]', '', oak_all_cbind_melt$variable)

# mean/median for params per treatment
# note grepL!
# added sd
for (x in params) {
    for (y in treat) {
        #oak_means[[x]][y] <- ( mean(oak_all[[x]][oak_all$treat == y]) )
        oak_means_2021[[x]][y] <- ( median(oak_all[[x]][
                grepl(years[1], rownames(oak_all)) & oak_all$treat == y ]) )
        oak_means_2022[[x]][y] <- ( median(oak_all[[x]][
                grepl(years[2], rownames(oak_all)) & oak_all$treat == y ]) )
        oak_means_2021_sd[[x]][y] <- ( sd(oak_all[[x]][
                grepl(years[1], rownames(oak_all)) & oak_all$treat == y ]) )
        oak_means_2022_sd[[x]][y] <- ( sd(oak_all[[x]][
                grepl(years[2], rownames(oak_all)) & oak_all$treat == y ]) )
    }
}

# list to df! worked perfectly due to the same structure
oak_means_2021 <- as.data.frame(oak_means_2021)
colnames(oak_means_2021) <-
    sapply(colnames(oak_means_2021), function(x) {
        paste(x, years[1], sep = '_')
    })

oak_means_2022 <- as.data.frame(oak_means_2022)
colnames(oak_means_2022) <-
    sapply(colnames(oak_means_2022), function(x) {
        paste(x, years[2], sep = '_')
    })

oak_means_2021_sd <- as.data.frame(oak_means_2021_sd)
colnames(oak_means_2021_sd) <-
    sapply(colnames(oak_means_2021_sd), function(x) {
        paste(x, years[1], 'sd', sep = '_')
    })

oak_means_2022_sd <- as.data.frame(oak_means_2022_sd)
colnames(oak_means_2022_sd) <-
    sapply(colnames(oak_means_2022_sd), function(x) {
        paste(x, years[2], 'sd', sep = '_')
    })

# bind means (and sd's)
oak_means_cbind <- cbind(
    oak_means_2021, oak_means_2021_sd, oak_means_2022, oak_means_2022_sd)

# sort by colname
# https://stackoverflow.com/a/7334934
# ! treat == number of rows, otherwise won't work
oak_means_cbind <- oak_means_cbind[, order(names(oak_means_cbind))]

# melt
# new col from treat
oak_means_cbind$treatment <- treat
# melt
oak_means_cbind_melt <- melt(oak_means_cbind, id.vars = 'treatment')
# if col contains '2021', put '2021' in value; otherwise '2022;
oak_means_cbind_melt$year <- ifelse(
    grepl('2021', oak_means_cbind_melt$variable), '2021', '2022')
# trunc variable name
oak_means_cbind_melt$variable <- 
    gsub('_202[12]', '', oak_means_cbind_melt$variable)

# if col contains 'd', put 'dry' in value; otherwise 'wet;
oak_means_cbind_melt$type <- ifelse(
    grepl('d', oak_means_cbind_melt$treatment), 'dry', 'wet')
oak_all_cbind_melt$type <- ifelse(
    grepl('d', oak_all_cbind_melt$treatment), 'dry', 'wet')

# save TRW
# oak_mean_trw <- oak_means_cbind[grep('TRW', names(oak_means_cbind))]
#oak_mean_trw <- oak_all_cbind[grep('TRW|treat', names(oak_all_cbind))]

## write TRW
#write.csv(
#    oak_mean_trw, row.names = TRUE,
#    file = here('data/anatomy/oak/oak_mean_trw.csv')
#)

# reshape data back from long to wide; for statistics
oak_all_cbind_cast <- cast(data = oak_all_cbind_melt)
oak_means_cbind_cast <- cast(data = oak_means_cbind_melt)

# save
oak_cbind <- list(
    oak_all = oak_all_cbind_melt,
    oak_means = oak_means_cbind_melt,
    oak_all_wide = oak_all_cbind_cast,
    oak_means_wide = oak_means_cbind_cast
)

# rm 'c' treatment before saving
# order by treatment after cast
for (x in names(oak_cbind)) {
    oak_cbind[[x]] <-
        subset(oak_cbind[[x]], subset = !(treatment == 'c'))
    oak_cbind[[x]] <-
        oak_cbind[[x]][
            order(unlist(sapply(
                oak_cbind[[x]]$treatment,
                function(x) which(treat == x)))),]
}

# reorder treatments; example with one
#oak_all_cbind_melt <- oak_all_cbind_melt[
#    order(unlist(sapply(
#        oak_all_cbind_melt$treatment, function(x) which(treat == x)))), ]

sapply(names(oak_cbind),
       function (x)
           write.csv(
               oak_cbind[[x]],
               row.names = FALSE,
               file = paste(here('data/anatomy/oak/clean/'), 
                            x, '.csv', sep = '') ))

