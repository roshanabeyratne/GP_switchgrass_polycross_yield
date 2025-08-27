##########
## Standard parameters genomic predition accuracy
## RoshanAbeyratne 08152025
## *** Do not change these parameters or functions without careful consideration.
##########

# parameters for repeated-k-fold cross-validaion
seed_val = 1918
tst_frac = 0
num_reps = 30
num_folds = 5 
n_min = 5


# parameters for genomic prediction models
model_names = c('BRR', 'BL', 'BayesA', 'BayesB', 'BayesC', 'GBLUP', 'GBLUPD') # assigns different priors for marker effect variance
num_iters = 1e4
num_burnin = 2.5e3 
num_thin = 10


#### K-fold CV funciton.
# Function to generate repeated CV folds
GenerateRepeatedCVFolds <- function(idx_vec, num_reps, tst_frac, num_folds, n_min, seed_val) {

  set.seed(seed_val)
  repeated_cv_list <- vector("list", num_reps)

  for (iter in seq_len(num_reps)) {

    # Randomize indices for the current iteration
    shuffled_indices <- sample(x = idx_vec, length(idx_vec), replace = FALSE)

    # Split into test and remaining indices
    test_size <- floor(tst_frac * length(idx_vec))
    test_indices <- shuffled_indices[1:test_size]
    remaining_indices <- shuffled_indices[(test_size + 1):length(shuffled_indices)]

    # Ensure there are enough samples for cross-validation
    if (length(remaining_indices) < (num_folds * n_min)) {
      stop(paste0("Not enough samples for ", num_folds, "-fold cross-validation with minimum n = ", n_min))
    }

    # Assign fold IDs for the remaining indices
    fold_ids <- cut(seq_along(remaining_indices), breaks = num_folds, labels = FALSE)

    # Store folds for the current repetition
    folds <- vector("list", num_folds)
    for (i in seq_len(num_folds)) {
      folds[[i]] <- list(
        test = test_indices,
        validation = remaining_indices[fold_ids == i],
        train = remaining_indices[fold_ids != i]
      )
    }
    repeated_cv_list[[iter]] <- folds
  }
  return(repeated_cv_list)
}
####


#### Genomic prediction model
GenomicPredWithCV <- function(
    y = y,
    MX = MX,
    GRM = GRM,
    DRM = DRM,
    CV = TRUE, # Make this false if you need to run without CV
    model_name = model_name,
    test_idx = test_idx,
    save_mod_name = save_mod_name,
    num_iters = num_iters,
    num_burnin = num_burnin,
    num_thin = num_thin) {

    
    y_NA = y
    if (CV) {
        y_NA[test_idx] = NA
    }
    
    if (model_name %in% c('BRR', 'BL', 'BayesA', 'BayesB', 'BayesC')) {     
        eta <- list(add = list(X=MX, model=model_name, saveEffects = TRUE))
    } else if (model_name == 'GBLUP') {
        eta <- list(add = list(K = GRM, model = 'RKHS', saveEffects = TRUE)) 
    } else if (model_name == 'GBLUPD') {
        eta <- list(add = list(K = GRM, model = 'RKHS', saveEffects = TRUE),
                    dom = list(K = DRM, model = 'RKHS', saveEffects = TRUE))
    } else {
        stop("Other models have not been developed yet")
    }

    fit <- BGLR::BGLR(y_NA,
                  response_type = 'gaussian',
                  a = NULL,
                  b = NULL,
                  ETA = eta,
                  nIter = num_iters,
                  burnIn = num_burnin,
                  thin = num_thin,
                  saveAt = save_mod_name,
                  S0 = NULL,
                  df0 = 5,
                  R2 = 0.5,
                  weights = NULL,
                  verbose = FALSE,
                  rmExistingFiles = TRUE,
                  groups = NULL)
    if (CV) {
        pcc_ = cor(y[test_idx], fit$yHat[test_idx], method = 'pearson')
    } else {
        pcc_ = cor(y, fit$yHat, method = 'pearson')
    }
    gebvs = fit$yHat
    if (model_name == 'GBLUP') {
        names(gebvs) <- rownames(GRM)
    } else {
        names(gebvs) <- rownames(MX)
    }

    # Estimate SNP-h2 with the BRR model
    if (model_name == 'GBLUP') {
        varU=scan(paste0(save_mod_name, 'ETA_add_varU.dat'))
        varE=scan(paste0(save_mod_name, 'varE.dat'))
        h2=varU/(varU+varE)
    } else {
        h2 = NULL
    }
    
    gp_list <- list()
    gp_list[['pcc']] = pcc_
    gp_list[['gebvs']] <- gebvs
    gp_list[['h2']] <- h2
    return(gp_list)
}
####
# number of runs 
# num_reps * num_folds * num_mods * num_different_iterations * num_different_burnin * num_different_thin
##########
## END