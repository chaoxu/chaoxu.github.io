#!/bin/bash
# Temporarily store uncommited tracked changes
stashed=false
if ! git diff --quiet || ! git diff --cached --quiet; then
    git stash || exit 1
    stashed=true
fi

restore_stash() {
    if "$stashed"; then
        git stash pop
    fi
}

# Verify correct branch
git checkout develop || { restore_stash; exit 1; }
# Abort loudly on a failed pull (e.g. divergent branches with pull.ff=only):
# continuing here would build from a stale tree and publish a regression.
git pull || { echo "ERROR: git pull failed. develop diverged from origin? Aborting before build."; restore_stash; exit 1; }

# Compile the current generator before using it.
stack build || { echo "ERROR: stack build failed."; restore_stash; exit 1; }
# Clean before building: incremental builds leave dependent pages (rss.xml,
# sitemap.xml, index/listing pages, cross-referencing pages) stale, and those
# stale pages then get force-published. Correctness beats a faster publish.
stack exec chaosite clean || { echo "ERROR: 'stack exec chaosite clean' failed. Aborting."; restore_stash; exit 1; }
# Abort if the site build fails (e.g. chaosite not compiled for the current
# resolver): without this, _site is left stale and gets published silently.
stack exec chaosite build || { echo "ERROR: 'stack exec chaosite build' failed. Run 'stack build' under lts-20.26 first? Aborting."; restore_stash; exit 1; }

# make python environment
if command -v uv >/dev/null 2>&1; then
    uv venv --allow-existing --python 3.12 venv || { restore_stash; exit 1; }
    uv pip install --python venv/bin/python -r requirements.txt || { restore_stash; exit 1; }
    source venv/bin/activate || { restore_stash; exit 1; }
else
    python3 -m venv venv || { restore_stash; exit 1; }
    source venv/bin/activate || { restore_stash; exit 1; }
    python3 -m pip install -r requirements.txt || { restore_stash; exit 1; }
fi
# Build homepage, publications page, and lazy abstracts JSON atomically.
python3 pub.py --out-dir _site || { echo "ERROR: pub.py failed. Aborting."; restore_stash; exit 1; }
python3 check-site.py _site || { restore_stash; exit 1; }

# Get previous files
git fetch --all || { restore_stash; exit 1; }
git checkout -b master --track origin/master || { restore_stash; exit 1; }

# Overwrite existing files with new files
rsync -a --checksum --filter='P _site/' --filter='P _cache/' --filter='P .git/' --filter='P .stack-work/' --filter='P .gitignore' --filter='P .gitattributes' --delete-excluded _site/ . || { echo "ERROR: rsync failed. Stopped on master."; exit 1; }
if [ -d drafts ]; then rm -r drafts || exit 1; fi

# Commit
touch .nojekyll
git add -A || exit 1
if ! git diff --cached --quiet; then
    git commit -m 'Publish.' || exit 1
fi

# Push
git push origin master:master || { echo "ERROR: Push failed. Kept local master."; exit 1; }

# Restoration
git checkout develop || exit 1
git branch -D master
restore_stash
