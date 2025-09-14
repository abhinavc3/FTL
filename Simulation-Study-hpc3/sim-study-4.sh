#!/bin/bash
#$ -N sim-study           # <- name your job
#$ -j y              # <- join output and error for easy reading
#$ -pe mpi 30    # <- requesting 30 cores
#$ -l m_mem_free=5G  # <- start with MUCH LESS RAM
module load R
time Rscript --no-save simulation-main-4.R