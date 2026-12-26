#!/bin/sh
# Purpose: Shoot ten candidate sets of App Store and Google Play images and pick the new ones on a page (every two weeks when scheduled)
# The name its users type: scripts/store_images.py is the tool, and its header says what it does, and how.
exec python3 -B "$(dirname "$0")/store_images.py" "$@"
