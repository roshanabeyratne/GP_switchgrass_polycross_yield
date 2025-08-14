rm(list=ls())
setwd("/lustre/orion/syb111/proj-shared/Personal/abeyratnecr/switchgrass/sub_proj/polycross/")

library(tidyverse)
library(readxl)
library(fields)

# Reading in the data files with Athens and UTK yield related data that has extra phenotypes collected for Athens. This will be the dataset to use for yield traits.
ath_fn = './GP_switchgrass_polycross_yield/data/Athens_Tift_All_Traits_Aug11_2025_Corrected.xlsx'
utk_fn = './GP_switchgrass_polycross_yield/data/UTK_RawData_Aug11_2025.xlsx'

dt_ath = read_xlsx(path = ath_fn, col_names = TRUE)
colnames(dt_ath)[ncol(dt_ath)] <- 'Lodging_0_100'
dt_utk = read_xlsx(path = utk_fn, col_names = TRUE)
dt_utk  = dt_utk %>% 
mutate(Perimeter = NA,
      HtTip_cm = NA, 
      HtFlag_cm = NA,
       FlgLen_cm = NA,
      FlgWid_mm = NA,
      TillDia1_mm = NA,
      TillDia2_mm = NA,
      TillDia3_mm = NA,
      Avg_Till_dia = NA,
      Lodging_0_100 = NA)

dim(dt_ath)
dim(dt_utk)

stopifnot(all(colnames(dt_ath) == colnames(dt_utk)))
yield_db = rbind(dt_ath, dt_utk)
colnames(yield_db)[10] <- 'FID'

# str(dt_ath)
# str(dt_utk)

yield_db = yield_db %>% 
mutate(
    Range = as.numeric(str_replace(Range, "R.*ge", "")),
    Row = as.numeric(str_replace(Row, "Row", "")),
    Yield = as.numeric(Yield))

dim(yield_db)
str(yield_db)

disease_fn = './GP_switchgrass_polycross_yield/data/GS_combined_data_disease_8_14_25.xlsx'
disease_db = read_xlsx(path = disease_fn, col_names = TRUE)
dim(disease_db)
str(disease_db)

combined_db = merge(yield_db, disease_db, by = c('Year', 'Location', 'FID', 'Rep'), all = TRUE)
combined_db = combined_db %>% dplyr::select(Year, Location, Rep, Row, Range, FID, Family:FS_C) %>% mutate(Rep = str_replace(Rep, "Rep", ''))

colnames(combined_db)
combined_db %>% head()
write.csv(combined_db, file = './GP_switchgrass_polycross_yield/data/curated_combined_data_GP.csv')












# ^^^ SE_JD (Spring emergence Julian date)
# FT_JD (Flowering time Julian date)

# How many year, location, Rep information is available?
pheno_meta$UTK_IHF_TIFT_Yield_Raw %>%
dplyr::select(Year, Location, Rep) %>% 
distinct() %>% 
arrange(Year, Location)

head(pheno_meta$UTK_IHF_TIFT_Yield_Raw )

pheno_meta$UTK_IHF_TIFT_Yield_Raw  %>% 
filter(Location == 'Athens') %>%
filter(UniqueID == 'A-1-1-1')




# For each of the 16 entries, need to figure out the layout of the plots

options(repr.plot.width = 10, repr.plot.height = 10)
pheno_meta$UTK_IHF_TIFT_Yield_Raw %>%
filter(!is.na(Yield)) %>%
mutate(Range = as.numeric(str_replace(Range, "R.*ge", '')),
      Row = as.numeric(str_replace(Row, 'Row', ''))) %>%
ggplot(aes(x = Row, y = Range)) +
geom_point() + 
labs(title = "Yield") +
facet_grid(Year ~ Location) +
theme_bw()

options(repr.plot.width = 10, repr.plot.height = 10)
pheno_meta$UTK_IHF_TIFT_Yield_Raw %>%
filter(!is.na(SE_JD)) %>%
mutate(Range = as.numeric(str_replace(Range, "R.*ge", '')),
      Row = as.numeric(str_replace(Row, 'Row', ''))) %>%
ggplot(aes(x = Row, y = Range)) +
geom_point(color = 'darkgreen') + 
labs(title = "Spring emergence") +
facet_grid(Year ~ Location) +
theme_bw()

options(repr.plot.width = 10, repr.plot.height = 10)
pheno_meta$UTK_IHF_TIFT_Yield_Raw %>%
filter(!is.na(FT_JD)) %>%
mutate(Range = as.numeric(str_replace(Range, "R.*ge", '')),
      Row = as.numeric(str_replace(Row, 'Row', ''))) %>%
ggplot(aes(x = Row, y = Range)) +
geom_point(color = 'orange') + 
labs(title = "Flowering Time") +
facet_grid(Year ~ Location) +
theme_bw()

library(ggplot2)
library(dplyr)
library(stringr)
library(viridis)
options(repr.plot.width = 10, repr.plot.height = 10)
pheno_meta$UTK_IHF_TIFT_Yield_Raw %>%
  filter(!is.na(Yield)) %>%
  mutate(
    Range = as.numeric(str_replace(Range, "R.*ge", "")),
    Row = as.numeric(str_replace(Row, "Row", "")),
    Yield = as.numeric(Yield)
  ) %>%
  ggplot(aes(x = Row, y = Range, z = Yield)) +
  stat_summary_2d(fun = mean, bins = 30, aes(fill = after_stat(value))) +
  scale_fill_viridis_c() +
  facet_grid(Year ~ Location) +
  labs(title = "Binned Smoothed Yield", fill = "Mean Yield") +
  theme_bw()

pheno_meta$UTK_IHF_TIFT_Yield_Raw %>%
  filter(!is.na(SE_JD)) %>%
  mutate(
    Range = as.numeric(str_replace(Range, "R.*ge", "")),
    Row = as.numeric(str_replace(Row, "Row", "")),
    Yield = as.numeric(SE_JD)
  ) %>%
  ggplot(aes(x = Row, y = Range, z = SE_JD)) +
  stat_summary_2d(fun = mean, bins = 30, aes(fill = after_stat(value))) +
  scale_fill_viridis_c() +
  facet_grid(Year ~ Location) +
  labs(title = "Binned Smoothed SE_JD", fill = "Mean SE_JD") +
  theme_bw()

pheno_meta$UTK_IHF_TIFT_Yield_Raw %>%
  filter(!is.na(FT_JD)) %>%
  mutate(
    Range = as.numeric(str_replace(Range, "R.*ge", "")),
    Row = as.numeric(str_replace(Row, "Row", "")),
    Yield = as.numeric(FT_JD)
  ) %>%
  ggplot(aes(x = Row, y = Range, z = FT_JD)) +
  stat_summary_2d(fun = mean, bins = 30, aes(fill = after_stat(value))) +
  scale_fill_viridis_c() +
  facet_grid(Year ~ Location) +
  labs(title = "Binned Smoothed FT_JD", fill = "Mean FT_JD") +
  theme_bw()

dim(pheno_meta$UTK_IHF_TIFT_Yield_Raw)

# pheno %>% filter(Uniq_trait == 'Tifton_Yield_2024') %>% pull(Range) %>% max()
# pheno %>% filter(Uniq_trait == 'UTK_Yield_2024') %>% pull(Range) %>% max()
# pheno %>% filter(Uniq_trait == 'Athens_Yield_2024') %>% pull(Range) %>% max()

# pheno %>% filter(Uniq_trait == 'Tifton_Yield_2024') %>% pull(Row) %>% max()
# pheno %>% filter(Uniq_trait == 'UTK_Yield_2024') %>% pull(Row) %>% max()
# pheno %>% filter(Uniq_trait == 'Athens_Yield_2024') %>% pull(Row) %>% max()
# # ^^^ Following are then number of rows and ranges for each plantation
# # Tifton (50,32), Athens(40, 40), UTK(40, 40)

# Total number of observations if there aren't missing values
(50*32) + (40*40) + (40*40)

# into the respective number of years of observations
((50*32) *3) + ((40*40) * 2) + ((40*40) * 2)

# into three traits
(((50*32) *3) + ((40*40) * 3) + ((40*40) * 2)) * 3

d_row = 1
d_range = 1
# Change the above if the between row and betwee range distance is different

pheno = pheno_meta$UTK_IHF_TIFT_Yield_Raw %>% 
mutate(
    Range = as.numeric(str_replace(Range, "R.*ge", "")),
    Row = as.numeric(str_replace(Row, "Row", "")),
    Yield = as.numeric(Yield)) %>%
mutate(COORD_X = Row * d_row,
       COORD_Y = Range * d_range) %>%
pivot_longer(
    cols = c(SE_JD, FT_JD, Yield),
    names_to = 'Trait',
    values_to = 'Trait_value') %>% 
mutate(Uniq_trait = paste0(Location, '_', Trait, '_', Year)) %>% 
filter(!is.na(Trait_value)) # removing NA values

dim(pheno)
head(pheno)

# Need to clarify what these notes mean and then corrrect if required
pheno %>% filter(!is.na(Notes)) %>% dim
pheno %>% filter(!is.na(Notes)) %>% pull(Notes) %>% unique()
pheno %>% filter(Notes == 'Late flowered') 

# ##### OUTLIER ANALYSIS
# # Here I am removing outliers based on 6*MADs 
# remove_outliers_mad <- function(x, threshold = 6) {
#   med <- median(x, na.rm = TRUE)
#   mad_value <- mad(x, constant = 1, na.rm = TRUE)
#   x[abs(x - med) > threshold * mad_value] <- NA  # Replace outliers with NA
#   return(x)
# }

# pheno = pheno %>% 
# group_by(Uniq_trait) %>%
# mutate(Trait_value_MADS = remove_outliers_mad(Trait_value)) %>%
# ungroup()

# head(pheno)

# pheno_long <- pheno %>%
# select(Uniq_trait, Trait_value, Trait_value_MADS) %>%
# pivot_longer(cols = c(Trait_value, Trait_value_MADS),
#              names_to = "Type",
#              values_to = "Value")

# # options(repr.plot.width = 20, repr.plot.height = 20)
# # ggplot(pheno_long, aes(x = Value, fill = Type, color = Type)) +
# #   geom_histogram(position = "identity", alpha = 0.2, bins = 30) +
# #   facet_wrap(~ Uniq_trait, scales = "free") +
# #   scale_fill_manual(values = c("Trait_value" = "yellow", "Trait_value_MADS" = "blue")) +
# #   # scale_color_manual(values = c("Trait_value" = "yellow", "Trait_value_MADS" = "blue")) +
# #   labs(
# #     title = "Trait Value Distributions Before and After MAD Filtering",
# #     x = "Trait Value",
# #     y = "Frequency",
# #     fill = "Type",
# #     color = "Type"
# #   ) +
# #   theme_minimal() +
# #   theme(
# #     strip.text = element_text(size = 10),
# #     axis.text = element_text(size = 8),
# #     legend.position = "bottom"
# #   )

# options(repr.plot.width = 15, repr.plot.height = 15)

# uniq_traits <- unique(pheno_long$Uniq_trait)
# n <- length(uniq_traits)
# n_col <- ceiling(sqrt(n))
# n_row <- ceiling(n / n_col)

# par(mfrow = c(n_row, n_col), mar = c(3, 3, 2, 1), oma = c(4, 4, 5, 1))

# # Step 3: Loop through each trait and plot histograms
# for (trait in uniq_traits) {
#   subset_trait <- subset(pheno_long, Uniq_trait == trait)
#   x1 <- subset(subset_trait, Type == "Trait_value")$Value
#   x2 <- subset(subset_trait, Type == "Trait_value_MADS")$Value
  
#   # Determine common x-axis range
#   xlim <- range(c(x1, x2), na.rm = TRUE)
  
#   # Histogram bins
#   hist1 <- hist(x1, breaks = 30, plot = FALSE)
#   hist2 <- hist(x2, breaks = hist1$breaks, plot = FALSE)
  
#   # Plot MAD-filtered first (usually less extreme)
#   plot(hist2, col = alpha('blue', 0.5), xlim = xlim, main = trait, xlab = "", ylab = "", ylim = range(0, hist1$counts, hist2$counts))
  
#   # Overlay original
#   plot(hist1, col = alpha('yellow', 0.5), add = TRUE)
# }

# # Step 4: Add shared axis labels and title
# mtext("Trait Value", side = 1, outer = TRUE, line = 2)
# mtext("Frequency", side = 2, outer = TRUE, line = 2)
# mtext("Trait Value Distributions Before and After MAD Filtering", side = 3, outer = TRUE, line = 2)

# # Step 5: Add legend
# par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
# plot(0, 0, type = "n", axes = FALSE, xlab = "", ylab = "")
# legend("bottom", horiz = TRUE,
#        legend = c("Trait_value (Original)", "Trait_value_MADS (Filtered)"),
#        fill = c(rgb(1, 1, 0, 0.3), rgb(0, 0, 1, 0.3)),
#        border = c("orange", "blue"),
#        cex = 0.8, bty = "n")

# # checking what the breakdown of observations removed are
# pheno %>% 
# filter(is.na(Trait_value_MADS)) %>% 
# group_by(Uniq_trait) %>% 
# summarise(count = n())

# ##### OUTLIER ANALYSIS...Contd
# # chesking if the four individuals identifieda as outliers are the same across years
# pheno %>% 
# filter(Location == 'Tifton' & Trait == 'Yield') %>% 
# filter(is.na(Trait_value_MADS)) 

# pheno %>% 
# filter(Location == 'Tifton' & Trait == 'Yield') %>% 
# filter(is.na(Trait_value_MADS)) %>%
# pull(UniqueID) %>%
# table()

# ##### OUTLIER ANALYSIS...Contd
# # checking for all yield outliers
# pheno %>% 
# filter(Trait == 'Yield') %>% 
# filter(is.na(Trait_value_MADS)) 

# pheno %>% 
# filter(Trait == 'Yield') %>% 
# filter(is.na(Trait_value_MADS)) %>%
# pull(UniqueID) %>%
# table()

# Based on discussion with Hari, I am applying threshold = 8*MADs only for the yield traits other traits will not be changed 
remove_outliers_mad <- function(x, threshold = 8) {
  med <- median(x, na.rm = TRUE)
  mad_value <- mad(x, constant = 1, na.rm = TRUE)
  x[abs(x - med) > threshold * mad_value] <- NA  # Replace outliers with NA
  return(x)
}

pheno = pheno %>% 
group_by(Uniq_trait) %>%
mutate(Trait_value_MADS = if_else(Trait == "Yield", remove_outliers_mad(Trait_value), Trait_value)) %>%
ungroup()

pheno %>% 
filter(is.na(Trait_value_MADS)) %>% 
group_by(Uniq_trait) %>% 
summarise(count = n())

# #^^^none of the Triat_value items are removed with this function.
pheno %>% filter(is.na(Trait_value_MADS))

pheno %>% 
filter(!is.na(Trait_value)) %>% 
dim()

# Checking if Row and Range has any significant contribution
library(lme4)
coord_mod_df = NULL
for (t in 1:length(unique(pheno$Uniq_trait))) {
    # t=5
    ut = unique(pheno$Uniq_trait)[t]
    data = pheno %>% filter(Uniq_trait == ut) %>% 
    mutate(Trait_value = scale(Trait_value))
    
    lm_mod <- lm(as.formula("Trait_value ~ Row + Range"), data=data)
    sum_lm_mod = summary(lm_mod)
    p_row = sum_lm_mod$coefficients['Row', 'Pr(>|t|)']
    p_range = sum_lm_mod$coefficients['Range', 'Pr(>|t|)']
    # aov_mod <- aov(as.formula("Trait_value ~ Row + Range"), data=data)
    # sum_aov_mod = summary(aov_mod)

    coord_mod_df = rbind(coord_mod_df, c(Uniq_trait = ut, p_row = p_row, p_range = p_range))
        
}
coord_mod_df = as.data.frame(coord_mod_df)

coord_mod_df

head(pheno)

pheno %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% dim
pheno %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(UniqueID) %>% unique() %>% length()
pheno %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(FID...10) %>% unique() %>% length()
pheno %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(FID...7) %>% unique() %>% length()
pheno %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(Family) %>% unique() %>% length()
pheno %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(Parent_Accn) %>% unique() %>% length()
pheno %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(Ecotype) %>% unique() 

# I am coloring a single plot by the family ID in order to check why the Row and Range factors are significant
options(repr.plot.width = 15, repr.plot.height = 15)
pheno %>%
# filter(Uniq_trait == 'Athens_Yield_2023') %>%
filter(Uniq_trait == 'Tifton_Yield_2023') %>%
# filter(Uniq_trait == 'UTK_Yield_2023') %>%
ggplot(aes(x = Row, y = Range, fill = factor(Parent_Accn))) +
geom_tile(color = "white") + 
geom_text(aes(label = as.numeric(factor(Parent_Accn))), size = 3) +  
scale_fill_viridis_d(option = "turbo") +  
labs(title = "", fill = "Family") +
theme_bw() +
theme(panel.grid = element_blank(),
    axis.text = element_text(size = 10),
    legend.position = "none")

# based on above I checked ShivaMakaju's presentation and it seems row-row space = 6Ft and each HS-fam-HS-fam = 6Ft. However within each HS-Fam the plants are spaced 3Ft.
# Now I am implementing those coordinates to COORD_X & COORD_Y.
# I checked the physical layout to conform to this pattern manually across Athens, Tifton & UTK
redisperse_coords_range <- function(x, grpSize){
    setid = (x - 1) %/% grpSize
    x_ = x -1
    coord = ((x_ * 3) + 1) + (setid * 3)
    return(coord)
}

redisperse_coords_row <- function(x){
    x_ = x -1
    coord = ((x_ * 6) + 1) 
    return(coord)
}
# code to test
# redisperse_coords_range(1:15, 4)
# redisperse_coords_row(1:15)

pheno = pheno %>% 
mutate(COORD_X = redisperse_coords_row(Row),
      COORD_Y = redisperse_coords_range(Range, grpSize=4))

options(repr.plot.width = 20, repr.plot.height = 20)
pheno %>%
filter(Trait == 'Yield') %>%
ggplot(aes(x = COORD_X, y = COORD_Y)) +
geom_point() + 
labs(title = "Yield") +
facet_grid(Year ~ Location) +
coord_fixed() +
theme_bw()

options(repr.plot.width = 20, repr.plot.height = 20)
pheno %>%
filter(Trait == 'SE_JD') %>%
ggplot(aes(x = COORD_X, y = COORD_Y)) +
geom_point() + 
labs(title = "SE_JD") +
facet_grid(Year ~ Location) +
coord_fixed() +
theme_bw()

options(repr.plot.width = 20, repr.plot.height = 20)
pheno %>%
filter(Trait == 'FT_JD') %>%
ggplot(aes(x = COORD_X, y = COORD_Y)) +
geom_point() + 
labs(title = "FT_JD") +
facet_grid(Year ~ Location) +
coord_fixed() +
theme_bw()

options(repr.plot.width = 15, repr.plot.height = 15)
pheno %>%
filter(Uniq_trait == 'Athens_Yield_2023') %>%
ggplot(aes(x = Row, y = Range, fill = factor(Family))) +
geom_tile(color = "white") + 
geom_text(aes(label = as.numeric(factor(Family))), size = 3) + 
scale_fill_viridis_d(option = "turbo") + 
labs(title = "", fill = "Family") +
theme_bw() +
theme(panel.grid = element_blank(),
    axis.text = element_text(size = 10),
    legend.position = "none")

options(repr.plot.width = 15, repr.plot.height = 15)
pheno %>%
  filter(Uniq_trait == 'Athens_Yield_2023') %>%
  ggplot(aes(x = Row, y = Range, fill = factor(UniqueID))) +
  geom_tile(color = "white") +  # outlines for better visibility
  geom_text(aes(label = as.numeric(factor(UniqueID))), size = 3) +  # place family label in the center
  scale_fill_viridis_d(option = "turbo") +  # or choose another palette if >20 colors
  labs(title = "", fill = "Family") +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(size = 10),
    legend.position = "none"  # hide if labels are shown in tiles
  )

options(repr.plot.width = 15, repr.plot.height = 15)
pheno %>%
  filter(Uniq_trait == 'Tifton_Yield_2023') %>%
  ggplot(aes(x = Row, y = Range, fill = factor(Family))) +
  geom_tile(color = "white") +  # outlines for better visibility
  geom_text(aes(label = as.numeric(factor(Family))), size = 3) +  # place family label in the center
  scale_fill_viridis_d(option = "turbo") +  # or choose another palette if >20 colors
  labs(title = "", fill = "Family") +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(size = 10),
    legend.position = "none"  # hide if labels are shown in tiles
  )

# Are there any NA values for MADS?
pheno %>% filter(is.na(Trait_value_MADS))

# ### TPS APPLICATION
# pheno_tps = NULL
# for (t in 1:length(unique(pheno$Uniq_trait))) {
#     # t=5
#     ut = unique(pheno$Uniq_trait)[t]
#     pheno_ = pheno %>% filter(Uniq_trait == ut) %>% filter(!is.na(Trait_value_MADS))
#     t_mean = mean(pheno_$Trait_value, na.rm=TRUE)
#     fitTps <- Tps(x=pheno_[,c('COORD_X', 'COORD_Y')], Y = as.numeric(pheno_$Trait_value))

#     # predicting the fits and plotting
#     out.p <- predictSurface(fitTps)
#     png(paste0('./plots/tps/', ut, '.png'), , width = 8, height = 8, units = "in", res = 150)
#     surface(out.p, type="C", xlab="Row", ylab="Range", xlim=range(out.p$x), ylim=range(out.p$y), levels=c(min(out.p$z,na.rm=T)/2,max(out.p$z,na.rm=T)*2), main = ut)
#     dev.off()

#     # extract the residuals and add back the trait-mean
#     stopifnot(length(resid(fitTps)) == nrow(pheno_))
#     pheno_ = pheno_ %>% mutate(Tps_Trait_value = resid(fitTps))
#     pheno_tps <- rbind(pheno_tps, pheno_)
# }
# pheno_tps = as.data.frame(pheno_tps)
# pheno_tps$Tps_Trait_value = as.numeric(pheno_tps$Tps_Trait_value)

# write.csv(pheno_tps, './data/IHF_TIFT_UTK_Yield_tps_adjusted.csv', quote = FALSE, row.names = FALSE)
pheno_tps <- read.csv('./data/IHF_TIFT_UTK_Yield_tps_adjusted.csv', header = TRUE, stringsAsFactors = FALSE)

dim(pheno_tps)
head(pheno_tps)

options(repr.plot.width = 10, repr.plot.height = 10)
pheno_tps %>% 
filter(Trait == 'Yield') %>%
ggplot(aes(x = Trait_value, y = Tps_Trait_value)) +
geom_point() +
facet_wrap(~ Year + Location, scales = "free") +
labs(title = "Yield") +
theme_bw()

pheno_tps %>% 
filter(Trait == 'SE_JD') %>%
ggplot(aes(x = Trait_value, y = Tps_Trait_value)) +
geom_point() +
facet_wrap(~ Year + Location, scales = "free") +
labs(title = "SE_JD") +
theme_bw()

pheno_tps %>% 
filter(Trait == 'FT_JD') %>%
ggplot(aes(x = Trait_value, y = Tps_Trait_value)) +
geom_point() +
facet_wrap(~ Year + Location, scales = "free") +
labs(title = "FT_JD") +
theme_bw()

# ^^^ Checking the extent of correspondence of TPS corrected trait values vs. raw trait values 

library(png)
library(grid)

for (loc in c('Athens', 'Tifton', 'UTK')) {

    files <- list.files('./plots/tps', pattern = paste0(loc, '.*\\.png$'), full.names = TRUE)
    files <- sort(files)  # Optional: ensures order
    
    img_list <- lapply(files, readPNG)
    # Open a new PNG device for the combined output
    png(paste0("plots/tps/collated_grid_base_", loc, ".png"), width = 4800, height = 4800)  # adjust size as needed
    
    # Set up layout
    n_dim = ifelse(loc == 'UTK', 2, 3)
    grid.newpage()
    pushViewport(viewport(layout = grid.layout(nrow = 3, ncol = n_dim)))
    
    # Function to place each image in its grid cell
    for (i in seq_along(img_list)) {
      row <- ceiling(i / n_dim)
      col <- i - (row - 1) * n_dim
      print(row)
      print(col)
      vp <- viewport(layout.pos.row = row, layout.pos.col = col)
      pushViewport(vp)
      grid.raster(img_list[[i]])
      popViewport()
    }
    
    dev.off()
}

# pheno_ %>% dim
# pheno_ %>% pull(UniqueID) %>% unique() %>% length()
# pheno_ %>% pull(FID...10) %>% unique() %>% length()
# pheno_ %>% pull(FID...7) %>% unique() %>% length()
# pheno_ %>% pull(Family) %>% unique() %>% length()
# pheno_ %>% pull(Parent_Accn) %>% unique() %>% length()
# pheno_ %>% pull(Ecotype) %>% unique() 

# Check the heritability before and after TPS heritability. Does the TPS correction improve or damage the genetic signal?
# Looking at intraclass correlation
library(lme4)

grp_v = 'UniqueID'
cln_rept = NULL
for (t in 1:length(unique(pheno_tps$Uniq_trait))) {
    # t=5
    ut = unique(pheno_tps$Uniq_trait)[t]
    data = pheno_tps %>% filter(Uniq_trait == ut) %>% 
    mutate(Trait_value = scale(Trait_value),
          Tps_Trait_value = scale(Tps_Trait_value))
    
    icc_mod <- lmer(as.formula(paste("Trait_value ~ (1 | ", grp_v, ")")), data=data, REML = TRUE)
    var_comp <- as.data.frame(VarCorr(icc_mod))
    vbtwn = var_comp$vcov[var_comp$grp == grp_v]
    vwithin = var_comp$vcov[var_comp$grp == 'Residual']
    icc = vbtwn / (vbtwn + vwithin)

    icc_mod_tps <- lmer(as.formula(paste("Tps_Trait_value ~ (1 | ", grp_v, ")")), data=data, REML = TRUE)
    var_comp_tps <- as.data.frame(VarCorr(icc_mod_tps))
    vbtwn_tps = var_comp_tps$vcov[var_comp_tps$grp == grp_v]
    vwithin_tps = var_comp_tps$vcov[var_comp_tps$grp == 'Residual']
    icc_tps = vbtwn_tps / (vbtwn_tps + vwithin_tps)

    cln_rept = rbind(cln_rept, c(Uniq_trait = ut, pre_tps = icc, post_tps = icc_tps))
        
}
cln_rept = as.data.frame(cln_rept)

options(repr.plot.width = 16, repr.plot.height = 8)

cln_rept %>% 
pivot_longer(cols = c(pre_tps, post_tps), names_to = 'tps_status', values_to = 'clonal_repeatability') %>% 
mutate(tps_status = factor(tps_status, levels = c('pre_tps', 'post_tps'))) %>%
mutate(clonal_repeatability = as.numeric(clonal_repeatability)) %>% 
ggplot(aes(x = Uniq_trait, y = clonal_repeatability, fill = tps_status)) +
geom_bar(stat="identity", position=position_dodge(width = 0.8), width = 0.7) +
theme_bw(base_size=15) +
labs(x = "", y="Clonal-repeatability", fill=NULL) +
theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 16),  # Increase x-axis text size
    axis.text.y = element_text(size = 16),
    axis.title.x = element_text(size = 18, face = "plain"),
    axis.title.y = element_text(size = 18, face = "plain"),
    legend.position = "bottom",
    legend.text = element_text(size = 18),
    legend.key.size = unit(1.5, "cm"), 
    legend.spacing.y = unit(0.5, "cm"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
) +
guides(fill = guide_legend(override.aes = list(size = 10))) +
scale_fill_manual(values = c('grey', 'black'))
# scale_fill_brewer(palette = "Paired")

head(pheno_tps)

# Trying to understand the polycross structure. i.e number of genotypes and family IDs etc in order to do the subsequent analysis
pheno_tps %>% dim
pheno_tps %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(UniqueID) %>% unique() %>% length()
pheno_tps %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(FID...10) %>% unique() %>% length()
pheno_tps %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(FID...7) %>% unique() %>% length()
pheno_tps %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(Family) %>% unique() %>% length()
pheno_tps %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(Parent_Accn) %>% unique() %>% length()
pheno_tps %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(Ecotype) %>% unique() 

pheno_tps %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(Parent_Accn) %>% unique() %>% length()
pheno_tps %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(Parent_Accn) %>% unique()

pheno_tps %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(Parent_Accn) %>% table() %>% sort(decreasing =T)

pheno_tps %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% pull(Family) %>% table() %>% sort(decreasing =T) 

pheno_tps %>% filter(Uniq_trait == 'Athens_Yield_2023') %>% filter(Rep == 'Rep1') %>% pull(Family) %>% table() %>% sort(decreasing =T) 

pheno_tps %>% 
filter(Uniq_trait == 'Athens_SE_JD_2022') %>%
filter(Family == 'Fam_1')

# There are 200 half-sib families and for each site there are two reps for each half-sib family
# Only 798 / 800 individuals are sequenced.

# Since there are stated differences in FT among ecotypes, below I am checking what this looks like for each site for non-NA data.
options(repr.plot.width = 10, repr.plot.height = 10)

pheno_tps %>% 
filter(Trait == 'FT_JD') %>% 
ggplot(aes(x = Ecotype, y = Trait_value, fill = Ecotype)) +
geom_boxplot(outlier.shape = NA, alpha = 0.7) +  # boxplot without outlier dots
# geom_jitter(width = 0.2, alpha = 0.2, size = 1.5, color = "black") +  # jittered points
facet_grid(Year ~ Location) +
theme_bw(base_size = 14) +
labs(x = "Ecotype", y = "Trait Value", fill = "Ecotype", title = "FT_JD") +
theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10),
    strip.text = element_text(size = 12, face = "bold"),
    legend.position = "none"
    ) +
scale_fill_viridis_d()


# Check the trait distributions by Parent_Accession
options(repr.plot.width = 20, repr.plot.height = 10)

pheno_tps %>% 
filter(Trait == 'Yield') %>%
ggplot(aes(x = Parent_Accn, y = Trait_value, fill = Parent_Accn)) +
geom_boxplot(outlier.shape = NA, alpha = 0.7) +  # boxplot without outlier dots
# geom_jitter(width = 0.2, alpha = 0.2, size = 1.5, color = "black") +  # jittered points
facet_grid(Year ~ Location) +
theme_bw(base_size = 14) +
labs(x = "Parent_Accn", y = "Trait Value", fill = "Group") +
theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10),
    strip.text = element_text(size = 12, face = "bold"),
    legend.position = "none"
    ) +
scale_fill_viridis_d()

# Arranging the x-labs by the increasing order based on Athens_Yield_2023

medians <- pheno_tps %>%
# filter(Uniq_trait == 'Athens_Yield_2023') %>%
# filter(Uniq_trait == 'Tifton_Yield_2023') %>%
filter(Uniq_trait == 'UTK_Yield_2023') %>%
group_by(Parent_Accn) %>%
summarize(median_value = mean(Trait_value, na.rm = TRUE)) %>%
arrange(median_value)

pheno_tps %>%
filter(Trait == 'Yield') %>%
mutate(Parent_Accn = factor(Parent_Accn, levels = medians$Parent_Accn)) %>%
ggplot(aes(x = Parent_Accn, y = Trait_value, fill = Parent_Accn)) +
geom_boxplot(outlier.shape = NA, alpha = 0.7) +  # boxplot without outlier dots
# geom_jitter(width = 0.2, alpha = 0.2, size = 1.5, color = "black") +  # jittered points
facet_grid(Year ~ Location) +
theme_bw(base_size = 14) +
labs(x = "Parent_Accn", y = "Trait Value", fill = "Group") +
theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10),
    strip.text = element_text(size = 12, face = "bold"),
    legend.position = "none"
    ) +
scale_fill_viridis_d()

# Based on above plotting I see good year to year correpondence for Parental accession means for a given site but not across site even within the same year

#  I am taking the uniqueID of each observation for each Location_Trait_Year combination.
# avg_pheno = pheno_tps %>% 
# dplyr::select(UniqueID, Family, Parent_Accn, Uniq_trait, Trait, Trait_value) %>%
# group_by(Uniq_trait, UniqueID) %>%
# summarise(Mean_trait_value = mean(Trait_value, na.rm =TRUE), .groups = 'drop') %>%
# pivot_wider(names_from = Uniq_trait, values_from = Mean_trait_value) %>% head()


avg_pheno <- pheno_tps %>% 
dplyr::select(UniqueID, Parent_Accn, Family, Uniq_trait, Trait, Trait_value) %>%
group_by(UniqueID, Parent_Accn, Family, Uniq_trait) %>%
summarise(Mean_trait_value = mean(Trait_value, na.rm = TRUE), .groups = 'drop') %>%
pivot_wider(names_from = Uniq_trait, values_from = Mean_trait_value)

colnames(avg_pheno)

avg_pheno_cor = cor(avg_pheno[,-(1:3)], use = "complete.obs", method = 'pearson')
# avg_pheno_cor = cor(avg_pheno[,-(1:3)], use = "complete.obs", method = 'spearman')
# avg_pheno_cor = cor(avg_pheno[,-(1:3)], use = "complete.obs", method = 'kendall')

library(pheatmap)

options(repr.plot.width = 15, repr.plot.height = 15)
col_palette <- hcl.colors(100, "Blue-Red")
max_col_val = max(abs(as.numeric(as.matrix(avg_pheno_cor))))
pheatmap(avg_pheno_cor,
         clustering_distance_rows = "correlation",
         clustering_distance_cols = "correlation",
         clustering_method = "average",
         color = col_palette,
         breaks = seq(-1*max_col_val, max_col_val, length.out = 101),  # ensures white is at 0
         main = "Trait Correlation Heatmap",
         fontsize_row = 12,
         fontsize_col = 12,
         angle_col = 45,
        display_numbers = TRUE,
         number_color = "black", 
         fontsize_number = 8)

# ^^^ High repeatability across years and across sites. Trait-trait correlations are weaker

# END
