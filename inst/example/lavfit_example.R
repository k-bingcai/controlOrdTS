# Seed for reproducibility
set.seed(300)

# Generate VAR model
nvars             <- 6
Psi               <- random_Psi(nvars)
Phi               <- bringmann_2017_dataset1()
sVAR_params       <- standardize_VAR(Phi, Psi)
newVAR            <- simulateVAR$new(Phi = sVAR_params$Phi,
                                     Psi = sVAR_params$Psi)
newVAR$initialize_models()

# Generate data
gen_ts            <- newVAR$generate_ts_from_model()
head(gen_ts$ord.ts$`5`)

# Fit the VAR model
lav_fit <- fit_lavaan_VAR(input_ts = gen_ts$ord.ts$`5`)
lav_fit$VAR_est