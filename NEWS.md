fslretho 3.15.1
---------------------------------------------------------------------

* Window length (Scoring parameters, default and SD): multiples of 5 s from 5 to 60 s (10 s by default, as before); only multiples of 10 s could be chosen since 3.4.0.
* Fixed: without SD parameters, a window length that is not a multiple of 10 s lost or repeated windows, because the SD in-progress annotation (`sd_on`) was merged by time in steps of 10 s: for OR88 fly 01, 15 s gave one row every 30 s (8350 rows instead of 16700) and 5 s or less repeated each time. `sd_on` is now computed after the scoring, as it already was with SD parameters: every window is kept once, at any length (5, 15, 25 s: one row per window, spaced by the window). With 10 s the data is the same as in 3.15.0. The flies are scored once more the first time they are loaded (the cache files of 3.15.0 are kept, not used).
* A session saved with windows lost or repeated in this way still gets the warning when it is opened; complete data scored at 5, 15, 25... s does not.

fslretho 3.15.0
---------------------------------------------------------------------

* Download "Sleep (scored)": the columns are now id, t, asleep, moving, max_velocity, max_distance, sum_distance, n_points and midline_crosses (ethoscope data; DAM data keeps id, t, asleep and moving).
  - `sum_velocity` of 3.14.0 is renamed `sum_distance`: it is a distance (fraction of the ROI width) with no time unit. The values do not change. A session saved with 3.14.0 opens with the new name (the file is not changed); the cached scorings of 3.14.0 are not used (see below), so the old name is nowhere in the data.
  - `max_velocity` keeps its name, for compatibility with the rest of rethomics, but it is not a velocity either: the largest frame-to-frame distance of the window divided by the Velocity correction coefficient, with no unit.
  - New `max_distance`: the largest of the distances that `sum_distance` adds up (same unit, so never more than `sum_distance`), with masked frames as 0. It is not exactly `max_velocity` x coefficient: `max_velocity` keeps the 1 / ROI width offset of the .db (about 0.0027) and leaves out the step into the window. In OR88 (61 flies, 1,238,018 windows) the median difference is 0.0027 and the largest 0.70; `moving` computed from `max_distance` would differ in 3.6% of the windows, so `moving` and `max_velocity` are kept as they are (sleepr's scoring).
  - New `n_points`: the number of frames of the fly in the window (rows of the .db whose time is in the window; frames masked after an interaction count, inferred frames are not read). 0 in a window without frames; a window removed by curate (20 frames or fewer in its minute) keeps its number. Median 20 per 10 s window in OR88.
  - New `midline_crosses`: the number of times the fly crossed the middle of its tube in the window, with a margin against tracking jitter. The side of the fly is known only when it is more than d from the middle (x < 0.5 - d or x > 0.5 + d, x as a fraction of the ROI width, as scopr reads it); in the band, and in frames without a position, it keeps the last side known. A crossing is counted in the window where the fly reaches the far edge of the band, once, also when it started in the window before; going into the band and back is not a crossing, nor a crossing reached in a frame masked after an interaction. The side at the start is that of the first frame outside the band. d is the new scoring parameter "Midline margin for midline crosses", 0.02 of the ROI width by default (about 7 pixels or 1.3 mm, half a fly); it also applies during the SD. With d = 0 every change of side counts, as sleepr's beam_crosses. In OR88, median crossings per fly and day: 1070 with d = 0, 1048 with 0.005, 1029 with 0.01, 1027 with 0.02, 1022 with 0.04 and 1014 with 0.06: the jitter is gone by 0.01, and 0.02 leaves room for it.
  - max_distance, sum_distance and midline_crosses are empty in a window without frames (is_interpolated); n_points is 0 there.
* The flies are scored once more from their .db files the first time they are loaded (the cached scorings of 3.14.0 lack the new columns and are not used; they are kept): for OR88, 50.3 s instead of 48.8 s the first time and 33.9 s instead of 32.6 s afterwards (a busier machine than for the 3.14.0 times), and 101 MB of cache files instead of 80 MB.
* Sleep analysis, first plot (and the download Sleep (binned)): the data now has `max_distance`, `sum_distance`, `n_points` and `midline_crosses` (moving and max_velocity were already there), to plot on Y, use as filters or colours. Their bins are not made with the Summary function of Sleep binning: `sum_distance` (distance moved, in ROI widths), `n_points` (frames) and `midline_crosses` (crossings) are the totals of the windows of the bin, and `max_distance` the largest of them (ROI widths), whatever the function chosen. The function still applies to the other variables: `asleep` and `moving` as before (with the mean, the fraction of the bin), and `max_velocity` (the mean of the windows by default, not their largest, so that Sleep (binned) does not change; choose max to get the largest). Each window counts once, also in a bin across the start or end of the SD with windows of two lengths, and windows without frames are left out (a bin without frames has them empty, and n_points 0). In Sleep (binned) they keep their names (no `mean_` prefix) and come after sd_on; for OR88 fly 01 in 30 min bins, each bin equals the sum (max) of its windows in Sleep (scored). The Y axis says the unit (e.g. "Distance moved per 30 min bin (ROI widths)", "Midline crosses per 30 min bin"). Their filters are sliders: `n_points` and `midline_crosses` in steps of 1 (they stay numbers, not lists: a list would make them categories in the plot). One value per fly offers them too: the mean over the bins shown of these totals, per bin (the label says so); the average of flies (Sleep (binned, average of flies)) is the mean of the flies' totals in each bin. The other variables, the downloads that rebin (sleep summary by day, latency) and Sleep (scored) do not change.

fslretho 3.14.0
---------------------------------------------------------------------

* Download "Sleep (scored)": besides asleep, each row (one fly and one scored window) now has `moving`, `max_velocity` and `sum_velocity`, for ethoscope data. `moving` and `max_velocity` are those used to score sleep: `max_velocity` is the largest distance between two consecutive frames of the window (without the step into the first frame of the window, from the previous window, as when scoring), as a fraction of the width of the region of interest, divided by the Velocity correction coefficient; `moving` is `max_velocity` above 1. `sum_velocity` is the distance moved in the window: the sum of the distances between consecutive frames, as a fraction of the width of the region of interest (not divided by the coefficient), including the step from the last frame of the previous window. It adds distances frame by frame: it does not use the time between frames, so a lower frame rate or missing frames do not change it the way velocity x time would (a missing frame merges two steps into one). The frames after an interaction (masking duration, 6 s) count 0, as for `max_velocity`; the windows without frames (is_interpolated) have no `sum_velocity` (empty), while `moving` and `max_velocity` are copied from the previous window as when scoring. With other parameters during the SD, the SD windows have their own values (e.g. 20 s windows and their own coefficient). DAM data has asleep and moving only, as before. The columns id, t and asleep do not change. The flies are scored once more from their .db files the first time they are loaded (the cache files of 3.13.2 are not used, and are kept): for OR88 (61 flies), 37.1 s instead of 34.4 s the first time, 20.4 s instead of 19.3 s afterwards, and 80 MB of cache files instead of 70 MB. Sleep (binned) does not get `sum_velocity`: its values are the mean of the windows of each bin (or the summary chosen), not their sum.
* Plot filters (Data panel of the Sleep and Bout analysis tabs): the other columns of whole numbers are lists of their values, in increasing order, as the day since 3.13.0: `n_inactive` and `n_active` (minutes used for P(Wake) and P(Doze) in each bin), `sd_shift_days` and every column of the metadata with whole numbers only (e.g. `reference_hour`). Values that are not consecutive can be kept; the values of a range keep the same rows as that range of the slider did. A list of more than 15 values scrolls and has two links, All and None (then type the values to keep: the list searches as you type). A column with 50 values or more (`n_inactive` and `n_active` with bins of 50 min or more: one value per minute) keeps a slider, now in steps of 1 instead of decimals (e.g. 0 to 60 in steps of 0.5 before): datamods leaves out lists of 50 values or more. Columns with decimals keep their slider: `start_sd` and `end_sd` (seconds with decimals in OR88), the measures. A column with a single value has no filter. In the plot builder these columns are categories (one colour per value, one position per value on an axis); the summaries, the period analysis and the downloads get them as numbers, as before. The line under the plots with one value per fly gives these filters as ranges (e.g. "n_inactive 0-3, 7"), and the values left out when the filter is written that way (e.g. "day 1 left out").

fslretho 3.13.2
---------------------------------------------------------------------

* One value per fly (Sleep analysis), sleep per day: the per-day values change when the plot has a filter on the phase or on values (e.g. asleep). The sleep in the bins shown (all filters, as before) is now divided by the days of data of each fly within the time and day filters only (its hours of data there / 24; for "Light phase, per day" and "Dark phase, per day", its light or dark phases there, hours / 12); phase and value filters no longer shrink it. Before, with only the light phase kept, "Average per day" was divided by the light hours only and was about twice the light-phase sleep per day; it is now about half of what it was. Without such filters, the values do not change. A fly whose recording ends early still uses its own hours. With Over on the dark phase and a filter keeping only the light phase (or the reverse), the values are empty instead of missing flies, and the line under the plot says why. That line now gives the hours each value is divided by. The download "Sleep summary (one row per fly, as plotted)" follows the plot; the Sleep summary by day, the whole-period totals, the variables that are averages (P(Wake)...), the bouts and the sleep latency do not change.

fslretho 3.13.1
---------------------------------------------------------------------

* My metadata library: a Stop button next to "Link & load these flies", the same as the one next to Link & load in the Load tab. Both are enabled together while a linking or loading runs, wherever it was started (Load tab, library, reload, session), and either one stops it. How stopping works does not change.
* Dark theme: plots are drawn with dark colours instead of being inverted by the browser: dark background, light text, axes and grid, and nights (D phases) shaded darker than days (L phases), as in the light theme (in 3.13.0 the inverted nights looked lighter). This applies to every plot on screen (Sleep and Bout analysis, period analysis, Premade, Raw, the summaries and latency). The shading of the phases is drawn under the data, so that the darker nights do not dim the lines. Points and lines drawn black because nothing gives them a colour are drawn light, and dark colours given to a whole plot (e.g. the dark blue line of the plot builder) lighter with the same hue; the colours of the data (one per genotype, etc.) are the same as in the light theme, as in their legend. Switching theme redraws the plots without loading the data again. In the light theme the plots are as before, and the plots and files downloaded are the same in both themes (light).
* Dark theme: the blue and red buttons (e.g. Link & load, Stop, Run, Plot) are blue and red again, a little darker than in the light theme and with white text (WCAG AA contrast); in 3.13.0 they were grey.
* Plots with one value per fly (Sleep analysis: One value per fly, Groups and Sleep latency; Bout analysis: One value per fly and Groups): hovering a bar or a point outlines that fly in orange and dims the others, in that plot and in the other plots of the tab where the fly is, with a tooltip giving its id, machine, ROI, date, groups (genotype, sex... and the variable used for the colours or the X axis) and its value with the unit (and the hours of data, sleep bouts or nights behind it). It works in the browser alone (no waiting for the server) and in both themes. Below each of these plots, a line says which data the values come from: the times, days and phases of the data used (e.g. "Sleep from ZT 0 to ZT 72 (days 1-3), light and dark phases, 61 flies (72 h of data per fly)"), what Over does with them, the filters of the plot above and the SD alignment if any; it follows the filters. For the sleep latency it lists the nights used, and says that the whole night is used whatever the filters on times, phases or values. The values, the plots and the downloads do not change.

fslretho 3.13.0
---------------------------------------------------------------------

* Dark theme: a button in the top bar, next to reload (a moon; a sun in the dark theme), switches the whole app between light and dark at once, without reloading the page or losing the data loaded. Light is the default, as before; each browser remembers its choice (if the browser blocks storage, the button still works for that page). Every part of the app has dark colours (top bar and its menus, sidebar, boxes, tables, inputs, date pickers, sliders, notifications and warnings, Help, the plot builder and its Data panel, the download cards), with text at least at the WCAG AA contrast. Plots are shown with a dark background, light text and grid: on screen only, the browser inverts the plot images and turns their colours back to the same hues, so the shaded dark phases look lighter than the rest. The plots and files downloaded are made as before and are the same in both themes.
* Date pickers (Recordings started between, in My metadata library): weeks start on Monday instead of Sunday. The dates that can be chosen do not change (up to today in Brussels).
* Plot filters (Data panel of the Sleep and Bout analysis tabs): the day filter is a list of the days in the data (1, 2, 3...; day 0 or negative days if there are any), in increasing order, instead of a slider with decimals (1 to 4 in steps of 0.02). Days that are not consecutive can be kept (e.g. days 1 and 4); the days 2 and 3 keep the same rows as the range 2 to 3 of the slider did. The period analysis, the summaries and the downloads use the days kept as before. As for region_id, day is now a category in the plot builder: used as colour or fill it gives one colour per day instead of a gradient, and on the X axis one position per day. Saved sessions do not keep plot filters, so they open as before.

fslretho 3.12.0
---------------------------------------------------------------------

* Load tab: a Stop button next to Link and Link & load stops the linking or loading that is running (also Load selected flies, reload from the top bar, Link & load of my metadata library and the downloads of a remote database) within a second. It is enabled only while something runs. The data loaded before stays in use (the new dataset only replaces it once loaded completely), a notification says what was stopped, and linking or loading again works as usual. Only that user's task is stopped. To make this possible, linking and loading now run each in its own R process, which the stop ends with the processes it started; a .db file whose download was cut short, or a file of the scopr cache cut short, is deleted. Loading OR88 (61 flies) takes about 1 s longer than in 3.11.0 (13 s instead of 12 s with the cache, 23 s without it).

fslretho 3.11.0
---------------------------------------------------------------------

* Download datasets (cards and menu): the columns in minutes are renamed from _min to _minutes (e.g. sleep_min is now sleep_minutes), so that they are not read as a minimum. **Scripts that read these columns by their old names will break: use the new names.** Only the names change: the values, the order of the columns and the file names are the same. Columns where min is the minimum keep their name (min_bout_duration_minutes in Sleep bouts summary, and min_asleep, min_moving... with the Summary function min of Sleep binning), as do the columns of your metadata. The plots, their labels (e.g. "Sleep (min)") and saved sessions do not change. The same table is in the Help tab.

  | Old name | New name | Files |
  |---|---|---|
  | `sleep_min` | `sleep_minutes` | Sleep (binned); Sleep (binned, average of flies) when it is on the Y axis; Sleep summary; Sleep summary, as plotted (Sleep, whole period shown) |
  | `sleep_min_L` | `sleep_minutes_L` | Sleep summary |
  | `sleep_min_D` | `sleep_minutes_D` | Sleep summary |
  | `data_min_L` | `data_minutes_L` | Sleep summary |
  | `data_min_D` | `data_minutes_D` | Sleep summary |
  | `sleep_per_day_min` | `sleep_per_day_minutes` | Sleep summary, as plotted (Sleep, average per day) |
  | `sleep_in_the_light_phase_per_day_min` | `sleep_in_the_light_phase_per_day_minutes` | Sleep summary, as plotted (Sleep, light phase) |
  | `sleep_in_the_dark_phase_per_day_min` | `sleep_in_the_dark_phase_per_day_minutes` | Sleep summary, as plotted (Sleep, dark phase) |
  | `sleep_latency_min` | `sleep_latency_minutes` | Sleep latency (first sleep bout) |
  | `latency_to_the_longest_sleep_bout_min` | `latency_to_the_longest_sleep_bout_minutes` | Sleep latency (longest sleep bout) |

fslretho 3.10.0
---------------------------------------------------------------------

* Reload (top bar) loads again the last source of data. After a saved session is opened, that is the session: its flies are linked again (downloading the recordings that changed) and loaded, with the scoring parameters of the top bar and the nights to keep of the Load tab, as for a metadata file. Until now reload did nothing if no metadata had been uploaded before, or loaded that earlier metadata over the session. Uploading a metadata file or using my metadata library afterwards makes it the source again. The metadata of a session is rebuilt from the flies it keeps, so sessions saved by earlier versions can be reloaded too; one that cannot (e.g. without the ethoscope of its flies) says why, and nothing is loaded. The tooltip of the reload button says what it will load, and the Load tab names the session instead of the metadata file used before it.
* Opening a saved session fills "Normal nights to keep before the first SD night" with the nights it was aligned with, or empties it if it was not aligned (or was saved before the alignment existed). Reload uses what is in the box, so it aligns the session the same way unless it is changed.
* Opening a session (or loading a metadata file, a library selection or reloading) after other data no longer shows "Error while applying the plot filters: column(s) not found". The filtered data of the plots, used by the period analysis, was rebuilt from the new dataset and the plot data of the previous one, before the plot had the new data; now the new dataset is used as it is until the plot has it, then with the plot filters.

fslretho 3.9.1
---------------------------------------------------------------------

* My metadata library: "Recordings started between" can be set up to today (the date in Brussels), even when no sheet has a fly of today yet. Until now it stopped at the last date found in the sheets. If a sheet has a later date, that date is the limit. The default dates do not change (the last date in the sheets and the two days before it). Today is taken when the page is opened and when the sheets are read again: a page left open past midnight moves on to the new day with "Read the sheets again" or by reloading it.

fslretho 3.9.0
---------------------------------------------------------------------

* A .db file that cannot be read (malformed, cut short, 0 bytes, without the tables of a recording, or that could not be downloaded from the remote database) only leaves out the flies of its recording: the other recordings are linked and loaded as before. Until now one such file stopped the whole linking or loading (e.g. "database disk image is malformed"). One warning, in the same box as the recordings without snapshots, lists the ethoscope, the date, the path, the reason and the number of flies left out of each of those files; it is also written to the log of the app, and the flies say why in the table. A file that breaks only when loading (e.g. copied again after linking) is left out the same way. Damaged files are not listed again as "could not be checked for snapshots".

fslretho 3.8.0
---------------------------------------------------------------------

* My metadata library: a button next to the list of sheets selects all of them or, when they all are selected, none.
* My metadata library: by default only the last recordings are shown, from two days before the last day found in any sheet of the library (selected or not) to that day. Until now it was all the dates. Choose other dates in "Recordings started between": they are kept when sheets are selected or deselected. The dates that can be chosen are those of the whole library. Saved selections and sessions keep the dates they were saved with.
* Linking flies checks that each ethoscope .db file has snapshots (a table IMG_SNAPSHOTS with at least one entry). If not, a warning lists the ethoscope, the date and the path of each of those files. The flies are linked and loaded as before. Files that cannot be read are listed as not checked.

fslretho 3.7.0
---------------------------------------------------------------------

* Results change: the mean bout duration of every fly is now the mean of all its sleep bouts, each weighing the same. Until now it was the average of the time bins, so a bout alone in its bin weighed more than one that shared it, and the value depended on the Bout binning. The bar plot of bout duration, the plot of the groups below it and their statistics change, and will not match those of earlier versions: make them again before comparing. The column mean_bout_duration_minutes of the download "Sleep bouts summary" is the same value, and changes too.
* With the light or the dark phase chosen, a bout belongs to the phase in which it starts, for the mean, max and min of the bout duration. Until now it was the phase of its bin, which is different only with bins across ZT12 or ZT24 (e.g. of 25 min).
* The bout duration per fly does not depend any more on the Bin length and the Summary function of Bout binning, except for filters on the plot, which choose bins. Hovering a bar shows the number of sleep bouts instead of the hours of data.
* Saved sessions do not have to be loaded again: the bouts are computed when a session is opened. The plot of bout duration over time, the files "Sleep bouts (binned)" and "Sleep bouts (one row per bout)", and the values of sleep, P(Wake), P(Doze), activity and sleep latency do not change.

fslretho 3.6.0
---------------------------------------------------------------------

* Download "Sleep bouts summary": the longest and the shortest sleep bout of every fly (max_bout_duration_minutes and min_bout_duration_minutes), next to the mean. The column bout_duration_min is now called mean_bout_duration_minutes, because _min (minutes) could be read as the minimum; its values do not change. Its name is the same for every period (before, it ended in _light_phase or _dark_phase if one was chosen). Scripts that read the old name have to be changed. Flies without sleep bouts are in the file, with empty values.

fslretho 3.5.0
---------------------------------------------------------------------

* Bout results change for everybody: the Bout analysis plot, the "Sleep bouts" file and the "Sleep bouts summary" use only the sleep bouts. Since June 2021 they averaged the sleep and the wake bouts together, although they were described as sleep bouts. Make again the plots, files and statistics of bouts obtained with earlier versions. Saved sessions do not have to be loaded again for this: the bouts are computed when a session is opened. Sleep, P(Wake), P(Doze) and the sleep latency were not affected.
* Results change with "Use different parameters during SD": only the SD scoring counts during the SD. Until now the windows of the SD were in the data twice, scored with the default and with the SD parameters, and the plots and bouts used both. Now every window of a fly is in the data once: during the SD scored with the SD parameters, and the rest of the time with the default ones. Sessions saved with this option must be loaded again from the Load tab: the app warns when one is opened. This does not change the results without the option, nor those of controls and DAM data.
* The window that starts at the SD start has the SD scoring, and the one that starts at the SD end the default scoring. If the SD does not start or end at a multiple of both window lengths, the scoring changes at the next multiple inside the SD. SDs with several date ranges are scored with the SD parameters in all of them (until now, only in the first). Parts of the SD without data in the SD scoring are left empty.
* Binned data has one row per fly and bin, also for the bins across the start or end of the SD: they are computed on all their windows, each weighing its length, and their interval is the one that covers most of the bin. A bout across the start or end of the SD is one bout.
* The metadata has a new column with this option, sd_scored: TRUE for the flies with SD, FALSE for those without.
* Window length (default and SD scoring): only multiples of 10 s can be chosen, from 10 to 60 s. With the other lengths (5, 15, 25...) half of the windows were lost (or repeated, with 5 s) because the SD in-progress annotation works in steps of 10 s: load data scored with them again. The app warns when a session saved with them is opened.
* New download, "Sleep bouts (one row per bout)": every sleep bout of every fly, with its start (t, not rounded to a bin) and its duration (bout_duration_s), both in seconds. Averaged in bins it gives the "Sleep bouts (binned)" file, whose name does not change (-bouts.csv).
* Download "Sleep (binned, average of flies)": new columns, after the ones it had (which do not change), with the mean over the flies of moving, P(Wake), P(Doze) and SD interactions, and their number of flies (_n), standard deviation (_sd) and standard error (_sem), e.g. p_wake, p_wake_n, p_wake_sd and p_wake_sem. Flies without P(Wake) or P(Doze) in a bin are left out of its mean.
* Download "Sleep summary": it now has one row per fly and day, with the minutes asleep in the light phase (sleep_min_L), in the dark phase (sleep_min_D) and their sum (sleep_min), and the minutes of data of each phase (data_min_L and data_min_D, 720 if it is complete), which tell the incomplete days. Scripts that read one row per fly must add up the days of each fly, or use the new file "Sleep summary (one row per fly, as plotted)", which is the previous one (the value of the bar plot, for the variable and period chosen there), with a new name: -sleep-summary-flies.csv.
* New functions load_ethoscope_sd and bin_dataset, used by the reproducibility script when the SD has its own parameters.

fslretho 3.4.0
---------------------------------------------------------------------

* The reproducibility script runs to the end: it stopped with an error before writing binned_dataset.csv and plot.png. binned_dataset.csv has the same bins and values as the Sleep (binned) download, also when the SD is scored with its own parameters, followed by the metadata of each fly.
* Download datasets tab: tidier cards, all with a title, one line of description, a preview of the table and the download button in the same place. The preview has more space between columns, and numbers aligned and rounded (the files do not change). The whole description is under Details, and the card says what to do when a dataset is not available yet.
* Different scoring parameters during the SD: the windows of the SD were repeated in the data, so the minutes of sleep (sleep_min) were doubled in the bins of the SD, and the windows of the SD weighed twice in the bins across its start or end. Load the data again to correct a saved session.
* Sleep binning with the median no longer stops with an error.

fslretho 3.3.0
---------------------------------------------------------------------

* New input in the Load tab, "Normal nights to keep before the first SD night", to line up the sleep deprivation (SD) night of recordings with a different number of normal nights before it. Recordings with an SD schedule are moved by whole days, and the data before the new ZT0 is dropped. Controls without SD follow the SD recordings of the same date. DAM data is not changed. Empty (the default), nothing changes. The Load tab shows what was done with each recording, and the number of nights stays with the dataset and its saved sessions (align_sd_nights).
* New download, "Sleep (binned, average of flies)": the plotted variable of the binned sleep averaged over the flies in each time bin, with the number of flies, SD and SEM. One row per bin and group: the columns used in the Sleep analysis plot as color, fill, facet... Without any, the average of all flies.
* A recording whose SD schedule cannot be read no longer stops the load of all the others: it is loaded as if it had no SD, with a warning.

fslretho 3.2.1
---------------------------------------------------------------------

* Load tab: the column "Frames per second" is now called "Average frames per second (rows / (hours * 3600))". Its values are the same.

fslretho 3.2.0
---------------------------------------------------------------------

* The app shows its version number (top bar and About tab) instead of the git commit, which is now in the tooltip of the version. The README describes how versions are numbered and released.
* Version 3.1.0 was withdrawn before it was deployed. Its search of several remote result folders at the same time is removed: the remote address is chosen in the Load tab, as before. Its other changes, listed below, are released with this version.

fslretho 3.1.0
---------------------------------------------------------------------

* Optional user accounts (Account menu): anybody can create one; the app still works without signing in. Passwords are stored as salted bcrypt hashes, and a browser stays signed in for 60 days.
* Signed-in users can save sessions only for themselves, besides the shared ones, and delete them.
* Metadata library (Load tab): the users listed in the configuration (metadata_library) select flies from the metadata sheets kept on the server, combined into one table and filtered by any column and by date; selections can be saved, and sessions remember the selection they were loaded from.
* New Download datasets tab: a card per file with what it contains, what one row is and its first rows (from an example experiment, made with inst/download_examples/make_examples.R). The menu of the top bar stays, with a link to the tab.
* New About tab: credits and the versions of R and of every R package the app uses (with the GitHub commit of the rethomics packages). The About link of the Welcome page opens it.
* The Revise metadata tab is removed.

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
