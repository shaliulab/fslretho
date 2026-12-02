fslretho 3.1.0
---------------------------------------------------------------------

* Optional user accounts (Account menu): anybody can create one; the app still works without signing in. Passwords are stored as salted bcrypt hashes, and a browser stays signed in for 60 days.
* Signed-in users can save sessions only for themselves, besides the shared ones, and delete them.
* Metadata library (Load tab): the users listed in the configuration (metadata_library) select flies from the metadata sheets kept on the server, combined into one table and filtered by any column and by date; selections can be saved, and sessions remember the selection they were loaded from.
* New Download datasets tab: a card per file with what it contains, what one row is and its first rows (from an example experiment, made with inst/download_examples/make_examples.R). The menu of the top bar stays, with a link to the tab.
* New About tab: credits and the versions of R and of every R package the app uses (with the GitHub commit of the rethomics packages). The About link of the Welcome page opens it.
* The Revise metadata tab is removed.
* Remote ethoscope data is searched in several result folders, not only one: `path` in `remote_results` (configuration) can be a list, and the Load tab takes one folder per line. A single path works as before. Each recording is downloaded from the folder it was found in. If several folders have it, the first one is used, with a warning if the copies differ. A folder that cannot be read is reported and the others are still searched.
* By default, the app searches the current result folder of cv1 and its 2022-01-04 and 2021-04-14 archives.
* A recording that cannot be downloaded only excludes its flies, instead of stopping the whole link.

fslretho2 2.1.0
---------------------------------------------------------------------

* The linked metadata keeps the date column of the metadata next to datetime, so flies loaded on different days can be compared to explore batch effects (link_ethoscope_keep_date).
* New automatically generated fields allow to filter time by hours.
* Behavioral traces use now hours as unit in the x axis.
* New rhythm analysis implemented in the period analysis tab. Periodograms and spectrograms can now be generated with the application.
* New snapshot viewer removes the need to download the dbfile to manually check frames. An "SD only" button makes it easy to look only at SD. Another button automates the generation of an .mp4 video for the selected frames.
* Updated unified download center where all datasets produced by the application can be downloaded in .csv format, including the dbfiles (as a .zip file).
* New annotation functions sd_inprogress_annotation and distance_annotation annotate on the datasets whether SD was active and how much fly the animal traverses in each time bin respectively. More annotation functions can be implemented. More than 1 annotation function can be used simultaneously.
* Aesthetical mappings now get automatic default values, that persist to loading new datasets.
* Downloaded plots now have a proper white background.
* A new raw section makes it possible to plot the raw positional trace (position along the tube) of one animal at a time.
* A new reproducibility section generates an R script that reproduces part of the pipeline implemented in the app
* A new quality control filter called "Pareto rule/principle" can be used to increase the quality of the sleep deprivation labeling. An SD is considered successful not just if the fly moves a few pixels frame to frame, but also the animal must traverse a minimal section of the tube in a minimal amount of time. If it does not, the SD is considered failed. More information under `help(apply_pareto_rule)`

fslretho2 1.0.0
------------------------------------------------------------------

* Fix bug in local esquisse build that prevented correct time filtering
* Fix bug in fslggetho that prevented correct LD annotations
