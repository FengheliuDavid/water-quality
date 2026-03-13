#!/bin/bash

#SBATCH -J fuzzy_match
#SBATCH --mem-per-cpu=60G
#SBATCH -t 12:00:00
#SBATCH --mail-type=ALL

module purge
module load gnu12/12.3.0
module load R

Rscript step2_fuzzy_match_general.R