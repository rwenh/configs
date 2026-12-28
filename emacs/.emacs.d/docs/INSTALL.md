# Installing emacspire

emacspire needs Emacs 29.1 or newer. The gate runs on 29.3, 29.4 and 30.1.

## Into your home directory

1. Move any existing configuration aside: `mv ~/.emacs.d ~/.emacs.d.bak`.
2. Extract the archive into your home directory: `tar -xzf emacspire-complete-home.tar.gz -C ~`. This creates `~/.emacs.d`.
3. Start Emacs. The first start installs the packages, which needs network access and takes a few minutes.
4. Optional: put the command line on your path, `export PATH="$HOME/.emacs.d/bin:$PATH"`.
5. Run `emacspire doctor`. It lists what is missing, with an install line for each problem. The same report is `C-c i D` inside Emacs.

## Into your repository

1. Extract the archive at the root of your repository: `tar -xzf emacspire-complete-repo.tar.gz -C <repo-root>`. This writes `emacs/.emacs.d` and `.github/workflows/emacspire.yml`.
2. Remove the old workflow, which GitHub never reads from inside the configuration folder: `git rm emacs/.emacs.d/.github/workflows/ci.yml`.
3. Commit and push. The workflow runs the gate, the package boot, the full-warning compile, and the lock job.
4. The lock job fails until `emacspire.lock.el` is committed. Take that file from the `emacspire-lock` artifact of the first run, and commit it.

## Checking it works

`emacspire check` runs the repository gate: 262 tests, none unexpected, with 3 skipped when no network or real spell checker is available.

## Where you change things

- `config.yml` is the one file to edit. It is validated against a schema, and the problems are reported at start.
- `local/init.el`, if you create it, is loaded last. It is git-ignored, so personal Elisp stays out of the repository.

## What the archive does not include

Packages, which the first start installs. The `var/` state folder, which Emacs creates. The lock file, which the CI lock job records.
