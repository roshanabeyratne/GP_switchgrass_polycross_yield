#########################################################################################################
## Genomic Prediction in a Switchgrass Polycross Population Across Multiple Environments.
## University of Georgia and Oak Ridge National Laboratory. 
### Data contributed by Jazib Ali and Samikshya Rijal based on their Ph.D. research projects.
#### Workfow created to check the predictive ability sensitivity to number of markers
#### by RoshanAbeyratne 08182025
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
m_idx = as.numeric(args[3])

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
trait_names = pheno_db %>% filter(Trait =='Yield') %>% pull(Uniq_trait) %>% unique()
trait_name = trait_names[ntrait]

# define the number of markers
mrkr_subsets = c(1e2, 5e2, 1e3, 2.5e3, 5e3, 2.5e4, 5e4, 1e5)
markr_num = as.numeric(mrkr_subsets[m_idx])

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
BX_ss = BX[match_bx_idx, ]
trait_pheno_ss = trait_pheno[match_pheno_idx, ]

# subset the markers
mod_seed_val = as.numeric((markr_num + (rep*10)))
set.seed(mod_seed_val)
subset_idx = sample(1:ncol(BX_ss), markr_num)
BX_ss = BX_ss[,subset_idx]

# checking whether entries are in the same order
stopifnot(all(trait_pheno_ss$id == rownames(BX_ss)))

# extract the phenotype vector
y = trait_pheno_ss$mean_trait

# create a list with CV folds for all iterations
fold_list = GenerateRepeatedCVFolds(idx_vec=1:length(y), num_reps=num_reps, tst_frac=tst_frac, num_folds=num_folds, n_min=n_min, seed_val=seed_val)

model_name = model_names[1] # Using BRR as the GP model of choice for this analysis

pcc_df = NULL
for (fold in 1:num_folds) {
    save_mod_name = paste0('./data/mrkr_subset/mrkrnum_', format(markr_num, scientific = FALSE), '_', model_name, '_', trait_name, '_iter', rep, '_fold', fold, '_')
    test_idx = fold_list[[rep]][[fold]]$validation
    gp_result = GenomicPredWithCV(y = y,
                              MX = BX_ss,
                              GRM = NULL,
                              DRM = NULL,
                              CV = TRUE,  
                              model_name = model_name,
                              test_idx = test_idx,
                              save_mod_name = save_mod_name,
                              num_iters = num_iters,
                              num_burnin = num_burnin,
                              num_thin = num_thin)
    pcc_df = rbind(pcc_df, c(trait = trait_name, rep = rep, fold = fold, model = model_name, pcc = gp_result$pcc))
}
write.csv(pcc_df,  file = paste0('./data/mrkr_subset/mrkrnum_', format(markr_num, scientific = FALSE), '_', model_name, '_', trait_name, '_iter', rep, '.pcc.csv'))
### END
#########################################################################################################