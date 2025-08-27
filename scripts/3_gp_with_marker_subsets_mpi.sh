#!/bin/bash
#SBATCH --account=SYB114
#SBATCH --job-name=MarkerSubsets
#SBATCH --nodes=4
#SBATCH --ntasks=32
#SBATCH --mem=0
#SBATCH -t 48:00:00 
#SBATCH -o ./jobber/%x-%j-%a.o
#SBATCH -e ./jobber/%x-%j-%a.e

date

vmstat -s

# activate the conda env
module load python
source /ccs/home/abeyratnecr/loadmyconda.sh
source activate /lustre/orion/syb111/proj-shared/Personal/abeyratnecr/libraries/andes/anaconda3/envs/ORNL_ENV_2

# set directories 
wdir_path='/lustre/orion/syb111/proj-shared/Personal/abeyratnecr/switchgrass/sub_proj/polycross/GP_switchgrass_polycross_yield'

# set variables
rep=30
ntrait=8
m_idx=8

# missing_runs=( 177 )
# for i in "${missing_runs[@]}"
for i in $(seq 1 ${rep}) 
do
    for j in $(seq 1 ${ntrait})
    do
        for k in $(seq 1 ${m_idx})
        do 
            echo "Rscript ${wdir_path}/scripts/3_gp_with_marker_subsets.r ${i} ${j} ${k}"
        done
    done 
done > ${wdir_path}/scripts/GP_mpi_commands.txt

srun python ${wdir_path}/scripts/pyscript_mpi.py -c ${wdir_path}/scripts/GP_mpi_commands.txt

conda deactivate

date