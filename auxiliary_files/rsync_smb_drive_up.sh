#!/bin/bash

# Get the directory where this script lives
SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"

# Remote base path
REMOTE_BASE="mkoltai@wpia-dide314.dide.ic.ac.uk:/home/mkoltai/Desktop/research/models/RID-TB"

# Array of folders to sync
FOLDERS=("background" "data" "output")

# Loop through folders and rsync each
for FOLDER in "${FOLDERS[@]}"; do
    LOCAL_PATH="$SCRIPT_DIR/../$FOLDER/"
    REMOTE_PATH="$REMOTE_BASE/$FOLDER/"
    rsync -au --exclude=".*" --no-perms "$LOCAL_PATH" "$REMOTE_PATH"
done

# remote desktop
# rsync -au --exclude=".*" --no-perms background/ mkoltai@wpia-dide314.dide.ic.ac.uk:/home/mkoltai/Desktop/research/models/RID-TB/background/
# rsync -au --exclude=".*" --no-perms data/ mkoltai@wpia-dide314.dide.ic.ac.uk:/home/mkoltai/Desktop/research/models/RID-TB/data/
# rsync -au --exclude=".*" --no-perms output/ mkoltai@wpia-dide314.dide.ic.ac.uk:/home/mkoltai/Desktop/research/models/RID-TB/output/

