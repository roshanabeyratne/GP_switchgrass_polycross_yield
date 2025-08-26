#########################################################################################################
## Genomic Prediction in a Switchgrass Polycross Population Across Multiple Environments.
## University of Georgia and Oak Ridge National Laboratory. 
### Data contributed by Jazib Ali and Samikshya Rijal based on their Ph.D. research projects.
#### Workfow created to estimate heritability and obtain GEBVs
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
ntrait = as.numeric(args[1])

# Load phenotype and marker data
pheno_fn = './data/inputs/curated_combined_data_GP_long.csv'
grm_fn = "./data/geno/Gmatrix.VanRaden.RData"
pheno_db <- read.csv(pheno_fn, header = TRUE, stringsAsFactors = FALSE)
load(file = grm_fn)

# define the trait
trait_names = pheno_db %>% filter(Trait %in% c('Yield', 'SE', 'FT')) %>% pull(Uniq_trait) %>% unique()
trait_name = trait_names[ntrait]

# subset the phenotype data to a given trait and btain the mean trait value for genets
trait_pheno <- pheno_db %>%
filter(Uniq_trait == trait_name) %>% 
dplyr::select(UniqueID, Trait_value) %>%
rename(trait = Trait_value) %>% 
rename(id=UniqueID) %>% 
filter(!is.na(trait)) %>%
filter(!is.na(id)) %>%
filter(id %in% rownames(Gmatrix.VanRaden)) %>% 
group_by(id) %>%
summarise(mean_trait = mean(trait, na.rm=TRUE), .groups = 'drop')

# extract genets that have pheno and geno data
shared_genets = intersect(rownames(Gmatrix.VanRaden), trait_pheno$id) 
# make order of the genotype & phenotype data the same
match_pheno_idx = match(shared_genets, trait_pheno$id)
match_grm_idx = match(shared_genets, colnames(Gmatrix.VanRaden))
trait_pheno_ss = trait_pheno[match_pheno_idx, ]
GRM = Gmatrix.VanRaden[match_grm_idx, match_grm_idx]

# checking whether entries are in the same order
stopifnot(all(trait_pheno_ss$id == rownames(GRM)))

# extract the phenotype vector
y = trait_pheno_ss$mean_trait

model_name = model_names[6] # Using GBLUP model for GEBVs and heritability estimates

save_mod_name = paste0('./data/gebvs/', model_name, '_', trait_name, '_')
gp_result = GenomicPredWithCV(y = y,
                          MX = NULL,
                          GRM = GRM,
                          DRM = NULL,
                          CV = FALSE,  
                          model_name = model_name,
                          test_idx = NULL,
                          save_mod_name = save_mod_name,
                          num_iters = num_iters,
                          num_burnin = num_burnin,
                          num_thin = num_thin)
save(gp_result,  file = paste0(save_mod_name, 'gp_result.RData'))
### END
#########################################################################################################