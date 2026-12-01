sync-m3:
    rsync -avrz --progress --delete m3:bc41_scratch/sleep_biomarkers/_targets/ ./_targets/

push-m3-data:
    rsync -avrz --progress ./data/ m3:bc41_scratch/sleep_biomarkers/data/

# Invented data only: regenerate synthetic inputs and run the full pipeline on them.
synthetic:
    nix develop -c Rscript --vanilla synthetic/generate.R
    TAR_PROJECT=synthetic nix develop -c Rscript --vanilla -e 'targets::tar_make()'
