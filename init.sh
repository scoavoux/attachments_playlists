#!/bin/bash
# Exemple : https://git.drees.fr/drees_code_public/ressources/tutos/-/blob/diffusion/contenu/init.sh
# On enregistre tous les logs dans log.out pour pouvoir déboguer
exec 3>&1 4>&2
trap 'exec 2>&4 1>&3' 0 1 2 3
exec 1>log.out 2>&1

# Install needed packages
cd ~/work/attachments_playlists
R -f init.R
pip install -q -r playlist_annotation/requirements.txt

mkdir data
mkdir data/temp
mkdir output
# DuckDB budget of the pipeline (README, "Server settings"): sized for a service capped at 200 GiB and 30 CPUs.
# Without these lines the code falls back to laptop limits. Change the values here for a smaller service.
if ! grep -q "^DUCKDB_MEMORY_LIMIT=" ${HOME}/.Renviron 2>/dev/null; then
cat >> ${HOME}/.Renviron <<'EOF'
DUCKDB_MEMORY_LIMIT=60GB
DUCKDB_THREADS=12
DUCKDB_TEMP_DIR=/tmp/duckdb_tmp
EOF
fi
# Access to files created by this script
chown -R ${USERNAME}:${GROUPNAME} ${HOME}
