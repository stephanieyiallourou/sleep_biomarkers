sync-m3:
    rsync -avrz --progress --delete m3:bc41_scratch/sleep_biomarkers/_targets/ ./_targets/

push-m3-data:
    rsync -avrz --progress ./data/ m3:bc41_scratch/sleep_biomarkers/data/
