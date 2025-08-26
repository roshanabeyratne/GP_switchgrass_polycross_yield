#########################################################################################################
## Genomic Prediction in a Switchgrass Polycross Population Across Multiple Environments.
## University of Georgia and Oak Ridge National Laboratory. 
### Data contributed by Jazib Ali and Samikshya Rijal based on their Ph.D. research projects.
#### Workfow created for genomic prediction model comparison for all traits
#### by RoshanAbeyratne 08172025
#########################################################################################################


# Set environment, load libraries and helper-scripts
rm(list=ls())
library(tidyverse)
library(BGLR)

wdir = "/lustre/orion/syb111/proj-shared/Personal/abeyratnecr/switchgrass/sub_proj/polycross/GP_switchgrass_polycross_yield/"
setwd(wdir)
source(paste0(wdir, 'scripts/gp_params.r')) # source the script for ios

# Retrieve command line arguments
args <- commandArgs(trailingOnly=TRUE)
rep = as.numeric(args[1])
ntrait = as.numeric(args[2])
mod_idx = as.numeric(args[3])

# Load phenotype and marker data
pheno_fn = './data/inputs/curated_combined_data_GP_long.csv'
mrkr_fn = "/lustre/orion/syb111/proj-shared/Personal/abeyratnecr/switchgrass/sub_proj/polycross/data/geno/X.RData"
grm_fn = "./data/geno/Gmatrix.VanRaden.RData"
drm_fn = "./data/geno/Gmatrix.Vitezica.RData"
pheno_db <- read.csv(pheno_fn, header = TRUE, stringsAsFactors = FALSE)
load(file = mrkr_fn)
load(file = grm_fn)
load(file = drm_fn)

# Read the imputed markers
BX = X$X
BX = BX + 1
BX = ceiling(BX)

# define the trait
# trait_names = pheno_db %>% filter(Trait %in% c('Yield', 'SE', 'FT')) %>% pull(Uniq_trait) %>% unique()
trait_names = pheno_db %>% filter(Trait == 'FT') %>% pull(Uniq_trait) %>% unique()
trait_name = trait_names[ntrait]

# subset the phenotype data to a given trait and btain the mean trait value for genets
trait_pheno <- pheno_db %>%
filter(Uniq_trait == trait_name) %>% 
dplyr::select(UniqueID, Trait_value) %>%
rename(trait = Trait_value) %>% 
rename(id=UniqueID) %>% 
filter(!is.na(trait)) %>%
filter(!is.na(id)) %>%
filter(id %in% rownames(BX)) %>% 
group_by(id) %>%
summarise(mean_trait = mean(trait, na.rm=TRUE), .groups = 'drop')

# extract genets that have pheno and geno data
shared_genets = intersect(rownames(BX), trait_pheno$id) 

# make order of the genotype & phenotype data the same
match_bx_idx = match(shared_genets, rownames(BX))
match_pheno_idx = match(shared_genets, trait_pheno$id)
match_grm_idx = match(shared_genets, colnames(Gmatrix.VanRaden))
match_drm_idx = match(shared_genets, colnames(Gmatrix.Vitezica))

BX_ss = BX[match_bx_idx, ]
# subset the markers to 100k as CP predictive ability plataeus around this marker number for yield
markr_num = 100000
set.seed(markr_num)
subset_idx = sample(1:ncol(BX_ss), markr_num)
BX_ss = BX_ss[,subset_idx]

trait_pheno_ss = trait_pheno[match_pheno_idx, ]
GRM = Gmatrix.VanRaden[match_grm_idx, match_grm_idx]
DRM = Gmatrix.Vitezica[match_drm_idx, match_drm_idx]

# checking whether entries are in the same order
stopifnot(all(trait_pheno_ss$id == rownames(BX_ss)))
stopifnot(all(trait_pheno_ss$id == rownames(GRM)))
stopifnot(all(trait_pheno_ss$id == rownames(DRM)))

# extract the phenotype vector
y = trait_pheno_ss$mean_trait

# create a list with CV folds for all iterations
fold_list = GenerateRepeatedCVFolds(idx_vec=1:length(y), num_reps=num_reps, tst_frac=tst_frac, num_folds=num_folds, n_min=n_min, seed_val=seed_val)

model_name = model_names[mod_idx] 

pcc_df = NULL
for (fold in 1:num_folds) {
    save_mod_name = paste0('./data/mod_comp/', model_name, '_', trait_name, '_iter', rep, '_fold', fold, '_')
    test_idx = fold_list[[rep]][[fold]]$validation
    gp_result = GenomicPredWithCV(y = y,
                              MX = BX_ss,
                              GRM = GRM,
                              DRM = DRM,
                              CV = TRUE,  
                              model_name = model_name,
                              test_idx = test_idx,
                              save_mod_name = save_mod_name,
                              num_iters = num_iters,
                              num_burnin = num_burnin,
                              num_thin = num_thin)
    pcc_df = rbind(pcc_df, c(trait = trait_name, rep = rep, fold = fold, model = model_name, pcc = gp_result$pcc))
}

write.csv(pcc_df,  file = paste0('./data/mod_comp/', model_name, '_', trait_name, '_iter', rep, '.pcc.csv'))
### END
#########################################################################################################