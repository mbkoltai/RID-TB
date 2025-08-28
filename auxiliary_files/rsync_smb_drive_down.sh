#!/bin/bash

# Get the directory where this script lives (so local paths are correct)
SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"

# Local base path (where the files will be saved)
LOCAL_BASE="$SCRIPT_DIR/../"  # Adjust if you want a subfolder

# Remote base path
REMOTE_BASE="mkoltai@wpia-dide314.dide.ic.ac.uk:/home/mkoltai/Desktop/research/models/RID-TB"

# Folders to sync
FOLDERS=("background" "data" "output")

# Loop through folders and rsync each
for FOLDER in "${FOLDERS[@]}"; do
    LOCAL_PATH="$LOCAL_BASE/$FOLDER/"
    REMOTE_PATH="$REMOTE_BASE/$FOLDER/"
    rsync -au --exclude=".*" --no-perms "$REMOTE_PATH" "$LOCAL_PATH"
done



# access Q drive
# cd /run/user/1001/gvfs/smb-share\:server\=fi--san03.dide.ic.ac.uk\,share\=homes/mkoltai/research/models/TB_init/
# rsync -au --exclude=".*" --no-perms TB_papers/ ~/Desktop/research/models/TB_init/background/TB_papers/
# rsync -au --exclude=".*" --no-perms mkoltai@wpia-dide314.dide.ic.ac.uk:/home/mkoltai/Desktop/research/models/RID-TB/background/ background/
# rsync -au --exclude=".*" --no-perms mkoltai@wpia-dide314.dide.ic.ac.uk:/home/mkoltai/Desktop/research/models/RID-TB/data/ data/
# rsync -au --exclude=".*" --no-perms mkoltai@wpia-dide314.dide.ic.ac.uk:/home/mkoltai/Desktop/research/models/RID-TB/output/ output/
