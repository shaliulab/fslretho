# fslretho

fslretho is a Shiny app to analyse the sleep and circadian rhythm of flies recorded with
[ethoscopes](https://gilestrolab.github.io/ethoscope/) or DAM monitors, built on the
[rethomics](https://rethomics.github.io/) packages. The app has a Help tab that explains how it
works and what every parameter means.

The rethomics packages it uses (with changes made at the Sha Liu lab) are git submodules under
`inst/dependencies/`, pinned to the exact versions the app is tested with.

## Run with Docker

```bash
git clone --recursive -b v3 https://github.com/shaliulab/fslretho
cd fslretho
# the version shown in the app (the commit, -dirty if there are uncommitted changes)
VERSION=$(git rev-parse --short HEAD)
if [ -n "$(git status --porcelain --ignore-submodules=all --untracked-files=no)" ]; then VERSION=$VERSION-dirty; fi
docker build --build-arg GIT_COMMIT=$VERSION -t fslretho-v3 .

docker run -d --name fslretho-v3 --restart unless-stopped \
  -p 3839:3838 \
  -v /ethoscope_data:/ethoscope_data \
  -v /DAM_data:/DAM_data \
  -v /fslretho_data_v3:/fslretho_data \
  fslretho-v3
```

The app is then at `http://<server>:3839`.

* `/ethoscope_data` must contain `results/` (the ethoscope database) and `cache/` (writable; the
  snapshot viewer also extracts pictures there).
* `/DAM_data/results` holds the DAM monitor files (optional, for DAM data).
* To load ethoscope data from another computer (remote option in the Load tab), mount `/ethoscope_data/results`
  writable: the .db files that are needed are downloaded there. See [Remote result folders](#remote-result-folders).
* `/fslretho_data` holds the saved sessions and the usage logs (`sessions/` and `logs/`, writable).
  Use a different folder for each version so their sessions don't mix.
* Flies are loaded in parallel: `ncores` in `/etc/scopr.conf` (8 by default, in `inst/configuration/scopr.conf`)
  is the number of cores used by each load, and `async_workers` in `/etc/fslretho.conf` (4) the number of loads
  that can run at the same time.
* The container runs as user 1000 by default; build with `--build-arg USER_ID=... --build-arg GROUP_ID=...`
  to match the owner of the data folders.

### Running v3 next to the previous version

Each version is a separate image and container, so they don't interfere: keep the old one
(e.g. container `fslretho`, port 3838) running and start v3 with its own name and port (3839 above).
Both can read the same ethoscope database and cache. When everyone has switched, stop the old
container and, if you like, map v3 to port 3838.

## Run without Docker

```r
# from a clone with submodules (git submodule update --init)
for (pkg in c("behavr", "zeitgebr", "ggetho", "damr", "scopr", "sleepr", "esquisse")) {
  install.packages(file.path("inst/dependencies", pkg), repos = NULL, type = "source")
}
install.packages(".", repos = NULL, type = "source")
fslretho::main()
```

The folders are configured in `/etc/fslretho.conf` and `/etc/scopr.conf` (see `inst/configuration/`).

## Remote result folders

`remote_results` in `/etc/fslretho.conf` (`inst/configuration/fslretho.conf`, copied into the Docker image) sets the
ethoscope result folders of another computer that the Load tab searches. `path` is the http(s) or ftp address of a
folder, or a list of them:

```json
"remote_results": {
  "path": [
    "http://10.43.205.161:8000",
    "http://10.43.205.161/download/2022-01-04_ethoscope_data/results",
    "http://10.43.205.161/download/2021-04-14_ethoscope_data/results"
  ],
  "index_file": "index.txt"
}
```

(`http://<node>/download/<path>` is how the web server of the ethoscope node serves the files of the node.)

* Each folder has its own index file, with a line `machine_id/machine_name/date_time/file.db,size` per recording.
  For an archive that does not change, it can be made once, in the folder:
  `find . -type f -name "*.db" -printf "%P,%s\n" | sort > index.txt` (hidden files and folders are ignored by the app)
* All the folders are searched, and each recording is downloaded from the folder it was found in. Without a `time` in the
  metadata, the last recording of the day is used, whatever its folder.
* A recording (same ethoscope, date and time) that is in several folders is taken from the first one of the list. If the
  size of the copies differs, the Load tab warns about it: one of them may be incomplete. To load the other copy, leave only
  its folder in the Load tab.
* A folder that cannot be read is reported in the Load tab, and the others are still searched. Meanwhile, a copy from a later
  folder does not replace a local file.
* The files of all the folders are downloaded into the same local result folder: their paths have the ethoscope, date and time,
  so only copies of the same recording have the same path.

## Updating a dependency

Move the submodule to the new commit, update the matching `Remotes:` entry in `DESCRIPTION`,
and commit both.
