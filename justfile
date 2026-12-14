# Synthetic run: generates invented inputs and builds every output from them.
# Needs no study data. Outputs go to outputs/synthetic/.
run:
    Rscript -e 'targets::tar_make()'

# Real run: reads input paths from .env (see .env.sample). Human operator only.
run-real:
    TAR_PROJECT=real nix develop -c Rscript -e 'targets::tar_make()'

test:
    Rscript -e 'testthat::test_dir("tests/testthat", stop_on_failure = TRUE)'

sync-m3:
    rsync -avrz --progress --delete m3:bc41_scratch/sleep_biomarkers/_targets/ ./_targets/

push-m3-data:
    rsync -avrz --progress ./data/ m3:bc41_scratch/sleep_biomarkers/data/
