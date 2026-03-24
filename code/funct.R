here::i_am('code/funct.R')

library('here')
library('reshape')
library('magrittr')

file_ls <- list.files(path = here('data/functional/raw'),
               full.names = TRUE, recursive = TRUE,
               pattern = '.csv$', all.files = FALSE)
 
# import *.csv
funct_list <- lapply(setNames(file_ls, make.names(
    gsub(".*raw/|*.csv$", "", file_ls) # |*.csv$ -- remove .csv at the end
)),
read.csv, row.names = ) # 1st col name

# allocate treatment code from sample name
funct_list$functional_per_ring$treatment <- 
    gsub("_db.*|_sm.*", "", funct_list$functional_per_ring$seedling)
funct_list$functional_per_ring %>% head

# drop unnecessary cols
funct_list$functional_total <- 
    subset(funct_list$functional_total, select = -c(CR, H))
funct_list$functional_total %>% head

# subset by 2022
#funct_list$functional_per_ring <- 
#    funct_list$functional_per_ring %>% subset(subset = year == '2022')

# assign type
funct_list$functional_per_ring$type <- ifelse(
    grepl('d', funct_list$functional_per_ring$treatment), 'dry', 'wet')

funct_list$functional_total %>% head
funct_list$functional_per_ring %>% head

functional <- rbind(
    funct_list$functional_per_ring,
    funct_list$functional_total) # bind two dfs
functional <- functional[order(functional$seedling),] # sort by seedling name
row.names(functional) <- 1:length(functional$seedling) # fix row.names

#

functional$variable <- 'F_x'
functional_cast <-
    cast(functional,
         treatment + seedling + year + type + species ~ variable, mean)

#

save_ls <- list(functional = functional,
                functional_wide = functional_cast)

sapply(names(save_ls),
       function (x)
           write.csv(
               save_ls[[x]],
               row.names = FALSE,
               file = paste(here('data/functional/clean/'), 
                            x, '.csv', sep = '') ))
