here::i_am('code/spruce.R')

library('here')
library('reshape')
library('magrittr')
 
#file_ls       <- NULL
#spruce_import <- NULL
#spruce_trw    <- NULL
#spruce        <- NULL
#spruce_bind   <- NULL

treat <- c('d', 'dh', 'dr', 'dhr', 'w', 'wh', 'wr', 'whr')

#file_ls <- list.files(path = here('data/anatomy/spruce/raw'),  # list all .csvs
#             full.names = TRUE, recursive = TRUE,
#             pattern = '.csv$', all.files = FALSE) # excl. hidden
#
#spruce_import <- lapply(setNames(file_ls, make.names(
#    gsub(".*raw/|*.csv$", "", file_ls) # |*.csv$ -- remove .csv at the end
#)),
#read.csv, row.names = 1) # 1st col name

# Petr calc
#spruce_tgrams <- read.csv(here('data/anatomy/spruce/std/spruce_tgrams.csv'))
spruce_means  <- read.csv(here('data/anatomy/spruce/std/spruce_means.csv'))
spruce_all    <- read.csv(here('data/anatomy/spruce/std/spruce_all.csv'))
spruce_td     <- read.csv(here('data/anatomy/spruce/clean/spruce_td.csv'))

# now I need to extract 2CWT and LD for each `df` in the `spruce` list
# https://stackoverflow.com/a/24441774
# df[ c(TRUE, FALSE), ] # odd, 2CWT
# df[ !c(TRUE, FALSE), ] # even, LD

#for (i in names(spruce_import)) {
#    spruce[[i]]$CWT2 <- spruce_import[[i]]['Length'][ c(TRUE,FALSE), ]
#    spruce[[i]]$LD   <- spruce_import[[i]]['Length'][ !c(TRUE,FALSE), ]
#}

#   # rm(spruce_import)
#
#   # similar with sapply
#   #spruce$CWT2 <- sapply(names(spruce),
#   #       function(i) {spruce[[i]][ c(TRUE,FALSE), ] })
#   #spruce$LD <- sapply(names(spruce),
#   #       function(i) {spruce[[i]][ !c(TRUE,FALSE), ] })
#
#   # wrong;
#   # in CWT2, "double" values actually all except the first and last ones
#   # Just because I measured this way
#   # first, values 2-penultimate, last
#   # for (i in names(spruce)) {
#   #     spruce[[i]]$CWT <-  c(
#   #         spruce[[i]]$CWT2[1],
#   #         spruce[[i]]$CWT2[2:(length(spruce[[i]]$CWT2) - 1)] / 2,
#   #         spruce[[i]]$CWT2[length(spruce[[i]]$CWT2)]
#   #     )
#   # }
#
#   # same as above; we take CWT2 from the 1st to the last-1
#   for (x in names(spruce)) {
#       for (y in 1:length(spruce[[x]]$CWT2)) {
#           spruce[[x]]$CWT[y] <-
#               1/2*(spruce[[x]]$CWT2[y]/2 + spruce[[x]]$CWT2[y+1]/2)
#       }
#   }
#
#   # omit NAs in the last values of CWT
#   for (x in names(spruce)) {
#       spruce[[x]]$CWT <- spruce[[x]]$CWT[!is.na(spruce[[x]]$CWT)]
#   }
#
#   # Petr's calculation: 1/2 CWT + LD + 1/2 CWT
#   # Note c() and sums in it
#   # by here I spent ~7 hours
#   # for (x in names(spruce)) {
#   #     for (y in 1:length(spruce[[x]]$CWT)) { # error ~~is~~ was here
#   #         spruce[[x]]$TD[y] <- c(spruce[[x]]$CWT[y] + # ...and in [y]
#   #                                  spruce[[x]]$LD[y] +
#   #                                  spruce[[x]]$CWT[y + 1])
#   #     }
#   # }
#
#   # simply CWT*2; now we have an equal n of values in the vector
#   for (x in names(spruce)) {
#       for (y in 1:length(spruce[[x]]$CWT)) {
#           spruce[[x]]$TD[y] <- c(spruce[[x]]$CWT[y]*2 + spruce[[x]]$LD[y])
#       }
#   }
#
#   # cell relative position
#   for (x in names(spruce)) {
#       for (y in 1:length(spruce[[x]]$TD)) {
#           spruce[[x]]$RelPos[y] <- y / length(spruce[[x]]$TD)
#       }
#   }
#
#   # remove CWT2 since we don't need it anymore and bind
#   for (x in names(spruce)) {
#       spruce_bind[[x]] <- as.data.frame(do.call(cbind, spruce[[x]][-1]))
#   }
#
#   #for (x in treat) {
#   #    print(names(spruce[grep(x, names(spruce))]))
#   #}

#for (x in names(spruce)) {
#    for (y in 1:length(spruce[[x]]$CWT2)) {
#        spruce[[x]]$CWT[y] <-
#            1/2*(spruce[[x]]$CWT2[y]/2 + spruce[[x]]$CWT2[y+1]/2)
#    }
#    #spruce[[x]]$CWT <- spruce[[x]]$CWT[!is.na(spruce[[x]]$CWT)] # rm NA
#    spruce[[x]]$CWT <- spruce[[x]]$CWT[-length(spruce[[x]]$CWT)] # rm NA
#    for (y in 1:length(spruce[[x]]$CWT)) {
#        spruce[[x]]$TD[y] <- c(spruce[[x]]$CWT[y]*2 + spruce[[x]]$LD[y])
#    }
#    for (y in 1:length(spruce[[x]]$TD)) {
#        spruce[[x]]$RelPos[y] <- y / length(spruce[[x]]$TD)
#    }
#    spruce_bind[[x]] <- as.data.frame(do.call(cbind, spruce[[x]][-1]))
#
#}

# TRW for Roman
#for (x in names(spruce)) {
#    spruce_trw[[x]]$TRW <- sum(spruce[[x]]$CWT2, spruce[[x]]$LD)
#}
#
#spruce_trw_melt <- melt(spruce_trw)
#spruce_trw_melt$L2 <- NULL
#colnames(spruce_trw_melt) <- c('TRW', 'sample')
#spruce_trw_melt$year <- ifelse(
#    grepl('2021', spruce_trw_melt$sample), '2021', '2022')
#spruce_trw_melt$sample <- gsub('_202[12]', '', spruce_trw_melt$sample)
#head(spruce_trw_melt)
#
#write.csv(spruce_trw_melt,
#          row.names = FALSE,
#          file = paste(here('data/var/roman/spruce_trw'), '.csv', sep = ''))

## write all
#sapply(names(spruce_bind),
#       function (x)
#           write.csv(
#               spruce_bind[[x]],
#               row.names = TRUE,
#               file = paste(here('data/anatomy/spruce/clean/'), 
#                            x, '.csv', sep = '')
#           ))

## modify colnames to merge
#for (x in names(spruce_bind)) {
#        colnames(spruce_bind[[x]]) <- 
#            paste(x, colnames(spruce_bind[[x]]), sep = '_')
#}

## merge all dfs from the list into a single df
## https://stackoverflow.com/a/50993424
#spruce_df <- lapply(spruce_bind, function(x) cbind(Cell = rownames(x), x))
#spruce_df <- Reduce(function(x, y) {
#    z <- merge(x, y, all = TRUE, by = 0)
#    rownames(z) <- z[[1]]
#    z[-1]},
#    spruce_bind)

## weird rownames?
#spruce_df <- spruce_df[order(as.integer(row.names(spruce_df))),]

## write merged
#write.csv(
#    spruce_df,
#    row.names = TRUE,
#    file = here('data/anatomy/spruce/clean/spruce_all.csv')
#)

## subset data for ggplot
#td_2021 <- spruce_tgrams[, grep('relpos|^[^all]*2021.*TD', names(spruce_tgrams)),]
#td_2022 <- spruce_tgrams[, grep('relpos|^[^all]*2022.*TD', names(spruce_tgrams)),]
#cwt_2021 <- spruce_tgrams[, grep('relpos|^[^all]*2021.*CWT', names(spruce_tgrams)),]
#cwt_2022 <- spruce_tgrams[, grep('relpos|^[^all]*2022.*CWT', names(spruce_tgrams)),]
#
## melt
#td_2021 <- melt(td_2021, id = 'relpos', variable = 'treatment')
#td_2022 <- melt(td_2022, id = 'relpos', variable = 'treatment')
#cwt_2021 <- melt(cwt_2021, id = 'relpos', variable = 'treatment')
#cwt_2022 <- melt(cwt_2022, id = 'relpos', variable = 'treatment')
#
## create year var
#td_2021$year <- 2021
#td_2022$year <- 2022
#cwt_2021$year <- 2021
#cwt_2022$year <- 2022
#
## bind by rows
#cwt <- rbind(cwt_2021, cwt_2022)
#td <- rbind(td_2021, td_2022)

# means df 
spruce_means_melt <- melt(spruce_means, id.vars = c('year', 'treatment'))
# dirty solution, but anyway
spruce_all_melt <- melt(spruce_all,
    #measure.vars = c('sm1', 'sm2', 'sm3', 'sm4', 'sm5', 'mean', 'sd'),
    measure.vars = c('sm1', 'sm2', 'sm3', 'sm4', 'sm5'),
    id.vars = c('year', 'treatment', 'variable'))
names(spruce_all_melt)[4] <- 'seedling'
head(spruce_all_melt)

spruce_all_melt <- subset(spruce_all_melt, treatment != 'c')

# fix Petr's seedling notation
spruce_all_melt$seedling <- with(spruce_all_melt, 
  ifelse(treatment == "d" & seedling == "sm1", "d_sm20",
  ifelse(treatment == "d" & seedling == "sm2", "d_sm23",
  ifelse(treatment == "d" & seedling == "sm3", "d_sm68",
  ifelse(treatment == "d" & seedling == "sm4", "d_sm71",

  ifelse(treatment == "dh" & seedling == "sm1", "dh_sm13",
  ifelse(treatment == "dh" & seedling == "sm2", "dh_sm21",
  ifelse(treatment == "dh" & seedling == "sm3", "dh_sm37",
  ifelse(treatment == "dh" & seedling == "sm4", "dh_sm45",
  ifelse(treatment == "dh" & seedling == "sm5", "dh_sm69",

  ifelse(treatment == "dr" & seedling == "sm1", "dr_sm16",
  ifelse(treatment == "dr" & seedling == "sm2", "dr_sm19",
  ifelse(treatment == "dr" & seedling == "sm3", "dr_sm48",
  ifelse(treatment == "dr" & seedling == "sm4", "dr_sm67",
  ifelse(treatment == "dr" & seedling == "sm5", "dr_sm72",

  ifelse(treatment == "dhr" & seedling == "sm1", "dhr_sm14",
  ifelse(treatment == "dhr" & seedling == "sm2", "dhr_sm41",
  ifelse(treatment == "dhr" & seedling == "sm3", "dhr_sm65",
  ifelse(treatment == "dhr" & seedling == "sm4", "dhr_sm53",
  ifelse(treatment == "dhr" & seedling == "sm5", "dhr_sm58",

  ifelse(treatment == "w" & seedling == "sm1", "w_sm08",
  ifelse(treatment == "w" & seedling == "sm2", "w_sm27",
  ifelse(treatment == "w" & seedling == "sm3", "w_sm35",
  ifelse(treatment == "w" & seedling == "sm4", "w_sm56",

  ifelse(treatment == "wh" & seedling == "sm1", "wh_sm01",
  ifelse(treatment == "wh" & seedling == "sm2", "wh_sm09",
  ifelse(treatment == "wh" & seedling == "sm3", "wh_sm33",
  ifelse(treatment == "wh" & seedling == "sm4", "wh_sm49",
  ifelse(treatment == "wh" & seedling == "sm5", "wh_sm57",

  ifelse(treatment == "wr" & seedling == "sm1", "wr_sm04",
  ifelse(treatment == "wr" & seedling == "sm2", "wr_sm12",
  ifelse(treatment == "wr" & seedling == "sm3", "wr_sm28",
  ifelse(treatment == "wr" & seedling == "sm4", "wr_sm36",

  ifelse(treatment == "whr" & seedling == "sm1", "whr_sm02",
  ifelse(treatment == "whr" & seedling == "sm2", "whr_sm05",
  ifelse(treatment == "whr" & seedling == "sm3", "whr_sm29",
  ifelse(treatment == "whr" & seedling == "sm4", "whr_sm53",
  ifelse(treatment == "whr" & seedling == "sm5", "whr_sm58", NA
)))))))))))))))))))))))))))))))))))))) # lol

# view the updated df
head(spruce_all_melt)

# fix LW_perc
spruce_all_melt$value[spruce_all_melt$variable == 'LW_perc'] <- 
    spruce_all_melt$value[spruce_all_melt$variable == 'LW_perc'] * 100

# if col contains 'd', put 'dry' in value; otherwise 'wet;
#cwt$type <- ifelse(
#    grepl('d', cwt$treatment), 'dry', 'wet')
#td$type <- ifelse(
#    grepl('d', td$treatment), 'dry', 'wet')
spruce_means_melt$type <- ifelse(
    grepl('d', spruce_means_melt$treatment), 'dry', 'wet')
spruce_all_melt$type <- ifelse(
    grepl('d', spruce_all_melt$treatment), 'dry', 'wet')

# cnange var names
#cwt$treatment <- gsub('_sm_202[12]_CWT', '', cwt$treatment)
#td$treatment  <- gsub('_sm_202[12]_TD', '', td$treatment)

# reshape data back from long to wide; for statistics
spruce_all_cast   <- cast(data = spruce_all_melt)
spruce_means_cast <- cast(data = spruce_means_melt)

# Dh
spruce_td <- subset(spruce_td, treatment != 'c')

# init df
spruce_dh <- data.frame(
    seedling = character(),
    year = numeric(),
    value = numeric(),
    var = character(),
    stringsAsFactors = FALSE
)

for (z in unique(spruce_td$seedling)) {
    for (y in unique(spruce_td$year)) {
        x <- subset(spruce_td, seedling == z & year == y)$value
        dh <- (sum(x ^ 4, na.rm = TRUE) / sum(!is.na(x))) ^ (1 / 4)
        spruce_dh <- rbind(spruce_dh, data.frame(
            seedling = z,
            year = y,
            value = dh,
            variable = "D_h"
        ))
    }
}

print(spruce_dh)

# treat
spruce_dh$treatment <-
    ifelse(grepl('^dhr', spruce_dh$seedling), 'dhr',
       ifelse(grepl('^dh', spruce_dh$seedling), 'dh', 
       ifelse(grepl('^dr', spruce_dh$seedling), 'dr',
       ifelse(grepl('^d', spruce_dh$seedling), 'd',
       ifelse(grepl('^whr', spruce_dh$seedling), 'whr',
       ifelse(grepl('^wh', spruce_dh$seedling), 'wh',
       ifelse(grepl('^wr', spruce_dh$seedling), 'wr', 'w')))))))

spruce_dh$type <- ifelse(grepl('d', spruce_dh$treatment), 'dry', 'wet')
spruce_dh <- spruce_dh[, c( # ensure cols
    "year", "treatment", "variable", "seedling", "value", "type")]
spruce_all_melt <- rbind(spruce_all_melt, spruce_dh)

subset(spruce_all_melt, variable == 'D_h')

# save melted dfs
save_ls <- list(
              #spruce_cwt = cwt, spruce_td = td, 
              spruce_means = spruce_means_melt,  spruce_all = spruce_all_melt,
              spruce_means_wide = spruce_means_cast, spruce_all_wide = spruce_all_cast)

# rm 'c' treatment before saving
for (x in names(save_ls)) {
   save_ls[[x]] <- subset(save_ls[[x]], subset = !(treatment == 'c'))
}

sapply(names(save_ls),
       function (x)
           write.csv(
               save_ls[[x]],
               row.names = FALSE,
               file = paste(here('data/anatomy/spruce/clean/'), 
                            x, '.csv', sep = '') ))

