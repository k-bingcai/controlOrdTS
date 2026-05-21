### Overview 

This repository contains a collection of functions used to run the simulations for assessing controllability metrics in VARs. 

Ideally, the R packages should be installed as part of a conda environment. Most simulations (except for study 1) were ran on a HPC cluster with a SLURM scheduler. For the HPC environment, the following should be installed as part of the conda environment:
- `controlOrdTS`
- `netcontrol`

For the local environment, we will need the following packages:
- `tseries`  
- `Amelia`
- `graphicalVAR`

Most of these local-specific packages are for the analysis of empirical data only. 

#### Simulation Studies 

Three sets of simulation studies were conducted (as listed below). For full details, please see the accompanying manuscript. 
1. Comparing Graph-Theoretic Metrics and Controllability
2. Comparing Continuous vs Ordinal Estimators of Controllability
3. Estimating Controllability in Pre-Post Designs

##### Study 1 

In this study, we compared and contrasted graph-theoretic metrics with the controllability gramian in the absence of estimation error. 

This study was run on a local machine. The main code for this is in 
```
inst/
├── simulation_I/
│   ├── simulate_I.R
```
This script relies on R functions that can be found in 
```
R/
├── simulate_skeleton.R
```
Functions in this file can also be used to generate network structures mentioned in the manuscript. As an example, to generate an adjancency matrix for the 6-node system (i.e. structure II), we can run
```
> bringmann_2017_dataset1()
         [,1]        [,2]      [,3]        [,4]      [,5]      [,6]
[1,] 0.4528318  0.15177829 0.0000000  0.00000000 0.0000000 0.3990301
[2,] 0.0000000  0.17090461 0.2018814 -0.27680020 0.0000000 0.0000000
[3,] 0.3111091  0.01945574 0.3155191 -0.06154503 0.0000000 1.0307974
[4,] 0.0000000 -0.14663408 0.0000000  0.39724914 0.2248017 0.0000000
[5,] 0.0000000  0.00000000 0.0000000  0.09109522 0.7060754 0.0000000
[6,] 0.0000000  0.50783069 0.0000000  0.00000000 0.0000000 0.3359018
```
to obtain a random sparse adjacency matrix that corresponds to the network structure. Other network structures can be similarly obtained using these functions:
- `two_broken_chains`
- `bringmann_2017_dataset2`
- `scale_free_seeded`


##### Study 2

In the second study, we compared two estimators using the block-toeplitz SEM approach to estimating VAR models. The two estimators in question are the ML and DWLS estimators. We were specifically interested in comparing their performance when the variables are measured on an ordinal scale. 

This study was run on a HPC. The main scripts used are the following:
```
inst/
├── longleaf/
│   ├── run_step1_create_data.sh        # Creates simulated data
│   ├── run_step2_fit_models.sh         # Fits models to data
│   ├── run_step3_extract_results.sh    # Extracts results
│   ├── R
│   │   ├── step-1-create-data.R                # Main helper code to generate data
│   │   ├── step-2-fit-models.R                 # Main helper code to fit models
│   │   ├── step-3-extract-results.R            # Main helper code to extract results
│   │   ├── step-1-create-data-SLURM.R          # Creates SLURM file for HPC
│   │   ├── step-2-fit-models-SLURM.R           # Creates SLURM file for HPC
│   │   ├── step-3-extract-results-SLURM.R      # Creates SLURM file for HPC
```
On a properly configured HPC platform, the main scripts to run are the `run_step*_*.sh` scripts. These scripts depend on core R functions that are found in 
```
R 
├── generate_simulation_data.R
├── fit_models_simulation_data.R
├── extract_fitted_results.R
```
Other scripts bearing the same name (but with different suffixes) are variations of these files hard-coded for different conditions. 

To fit a VAR model for a single time series, there is also a wrapper around `lavaan` in 
```
R 
├── lavaan_VAR.R
```
An example usage is given below:
```r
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
```

The ordinal-valued data looks like this: 
```r
# Inspect data
> head(gen_ts$ord.ts$`5`)
  V1 V2 V3 V4 V5 V6
1  3  1  3  3  3  1
2  1  3  1  3  3  3
3  3  3  3  4  5  4
4  4  2  3  5  5  4
5  4  4  3  5  4  5
6  3  2  4  3  5  3
```

We fit the VAR as follows:
```r
# Fit the VAR model
lav_fit <- fit_lavaan_VAR(input_ts = gen_ts$ord.ts$`5`)
```

The output looks like this: 
```r
> lav_fit$VAR_est
$Phi
            [,1]        [,2]        [,3]        [,4]         [,5]        [,6]
[1,] -0.05504817 -0.21986515  0.04241496 -0.20491684  0.255913211  0.86585011
[2,] -0.16139557 -0.08935528  0.64737997 -0.36401047  0.147535600  0.22517914
[3,] -0.07849871 -0.06567773  0.69297285 -0.30432715 -0.005757876  0.99336770
[4,] -0.08777063 -0.06841262  0.06461658  0.65807083  0.200928355 -0.02276246
[5,]  0.07642844  0.12038759 -0.07682748  0.30593553  0.455775937 -0.03899478
[6,] -0.16831511 -0.11312772  0.02501906  0.05254684  0.256719513  0.20220257

$Psi
             [,1]        [,2]         [,3]        [,4]        [,5]        [,6]
[1,]  0.483045796  0.17761438 -0.003480378 -0.03147393 -0.12028823  0.38089264
[2,]  0.177614384  0.69470985 -0.024311606  0.06180628  0.09697361  0.32734816
[3,] -0.003480378 -0.02431161  0.040518498  0.04336905  0.09247041 -0.05533153
[4,] -0.031473933  0.06180628  0.043369053  0.38162700  0.10056614  0.29723255
[5,] -0.120288227  0.09697361  0.092470410  0.10056614  0.53096230 -0.11421251
[6,]  0.380892636  0.32734816 -0.055331527  0.29723255 -0.11421251  0.87540570
```

##### Study 3 

In study 3, we consider the quality of estimation in a pre-post design. 

This study was run on a HPC. The main scripts used are the following:
```
inst/
├── longleaf/
│   ├── run_step1c_create_data_prepost.sh       # Creates simulated data
│   ├── run_step2_fit_models_prepost.sh         # Fits models to data
│   ├── run_step3_extract_results_prepost.sh    # Extracts results
│   ├── R
│   │   ├── step-1c-create-data-prepost.R               # Main helper code to generate data
│   │   ├── step-2-fit-models.R                         # Main helper code to fit models
│   │   ├── step-3-extract-results-prepost.R            # Main helper code to extract results
│   │   ├── step-1c-create-data-prepost-SLURM.R         # Creates SLURM file for HPC
│   │   ├── step-2-fit-models-SLURM.R                   # Creates SLURM file for HPC
│   │   ├── step-3-extract-results-prepost-SLURM.R      # Creates SLURM file for HPC
```
Step-1c builds off files generated from Step-1 in study 2.  

#### Empirical Example

The empirical data is based on a 100-day EMA study where participants were prompted to respond once a day. For each prompt, participants were presented with the same 5 adjectives related to negative affect (i.e. Afraid, Asham ed, Hostile, Nervous, Upset). These adjectives were taken from the Positive and Negative Affect Schedule. 

Code to reproduce the empirical example can be found in the following:
```
inst/
├── empirical/
│   ├── 01a_empirical_example_ordinal_updated.R
│   ├── 01b_empirical_example_contdiff_updated.R
│   ├── 02a_plot_results_ordinal.R
│   ├── 02b_plot_results_contdiff.R
```
More instructions on reproducibility can be found in `inst/empirical/README.md`. 


<!-- #### Other Notes

The `controlOrdTS` library should be installed in a conda environment. 
The conda environment should also contain the `netcontrol` package.

We also installed `tseries` (and associated packages for local copy of the environment)
- This was to handle the empirical data section
- This does not affect any computations done on the server

We also need the `Amelia` package for imputation of the empirical data (local only)
Also installed `graphicalVAR` for analysis of empirical data (local only)
Added `fit_lavaan_VAR` to exports in local installation of `controlOrdTS` (local only)
Installed `vars` locally for debugging (local only) -->
