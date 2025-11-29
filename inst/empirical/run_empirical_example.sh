#!/bin/bash

# Activate conda
source /Users/bingcai/anaconda3/etc/profile.d/conda.sh
conda activate local_controlOrdTS

# Call scripts in order
Rscript 01a_empirical_example_ordinal_updated.R
Rscript 01b_empirical_example_contdiff_updated.R
Rscript 02a_plot_results_ordinal.R
Rscript 02b_plot_results_contdiff.R

conda deactivate 