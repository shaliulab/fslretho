#' Help tab: how the app works and what every parameter means

help_table <- function(rows) {
  tags$table(
    class = "fsl-help-table",
    tags$tbody(lapply(rows, function(r) tags$tr(tags$td(tags$b(r[[1]])), tags$td(r[[2]]))))
  )
}

help_workflow <- function() {
  tagList(
    tags$p("FSLRetho turns the tracking data recorded by ethoscopes into sleep and circadian rhythm measurements."),
    tags$ol(
      tags$li(tags$b("Load"), ": upload a metadata file (one row per fly) and press ", tags$b("Link"),
              ": the app checks it, finds the recording of every fly and lists the flies. Untick the ones you don't want and press ",
              tags$b("Load selected flies"), " to load them and score sleep (or press ", tags$b("Link & load"),
              " to link and load every fly in one click). A .db file that cannot be read (damaged, empty, or not downloaded) ",
              "only leaves out the flies of its recording: a warning lists each of those files, with why and how many flies were left out. ",
              tags$b("Stop"), " (next to Link & load, and next to Link & load these flies in My metadata library) ends the linking or loading that is running, including downloads and reload: ",
              "the data loaded before stays in use, and a .db file cut short by the stop is deleted, not kept as if complete."),
      tags$li(tags$b("Scoring parameters"), " (top bar): decide when a fly counts as moving and when as asleep. Changing them re-scores the loaded data."),
      tags$li(tags$b("Sleep / Bout binning"), " (top bar): choose the bin length and how each bin is summarised."),
      tags$li(tags$b("Sleep analysis / Bout analysis"), ": plot the binned data (top) and one value per fly (bottom)."),
      tags$li(tags$b("Period analysis"), ": periodograms and spectrograms of the data shown in Sleep analysis, with its filters applied."),
      tags$li(tags$b("Raw"), ": look at the tracking of a single fly, to check that the scoring makes sense."),
      tags$li(tags$b("Snapshot viewer"), ": the pictures the ethoscope took during the experiment, as images or as a video."),
      tags$li(tags$b("Download datasets"), " (tab, and a menu in the top bar): export any table as .csv; ", tags$b("Reproducibility script"), ": the same analysis as an R script.")
    ),
    tags$p("Times are in hours since ZT0 (lights on) of the day the experiment started, as given by the reference_hour of each fly."),
    tags$p(
      "The moon button of the top bar (next to reload) switches to a dark theme, and the sun button back to the light one. ",
      "Your browser remembers the choice. In the dark theme the plots are drawn with dark colours: dark background, light ",
      "text, axes and grid, nights (D phases) shaded darker than days (L phases), and the colours of the data as in the light ",
      "theme. The plots and files you download are the same in both themes (light)."
    )
  )
}

help_metadata <- function() {
  tagList(
    tags$p(
      "The metadata is a .csv file with one row per fly and one column per piece of information. ",
      "The app supports ethoscopes and DAM monitors; it tells which one a file is for from its columns ",
      "(one kind per file)."
    ),
    tags$h4("Ethoscopes"),
    tags$p("Example:"),
    tags$pre("machine_name,date,region_id,reference_hour,genotype\nETHOSCOPE_008,2021-06-18,1,9,wild type\nETHOSCOPE_008,2021-06-18,2,9,mutant"),
    help_table(list(
      list("machine_name", "Name of the ethoscope, exactly as in the database, e.g. ETHOSCOPE_008."),
      list("date", "Day the ethoscope started recording, as YYYY-MM-DD (e.g. 2021-06-18). Not the day the SD or the experiment of interest started."),
      list("region_id", "Number of the tube (ROI), 1 to 20. Without this column, all 20 tubes are loaded with the same metadata."),
      list("reference_hour", "Hour of the day when the lights turn on (ZT0), e.g. 9 or 9.5. All times in the app are relative to it."),
      list("time (optional)", "Time the recording started, as HH:MM:SS. Needed if the ethoscope was started more than once that day (otherwise the last recording of the day is used), and to say which flies were in which recording when the same ROI is described by more than one row."),
      list("Any other column", "Genotype, sex, treatment... They can be used to colour, group and filter the plots. Cells must not be empty: write NONE instead.")
    )),
    tags$h4("Ethoscope data on another computer"),
    tags$p(
      "Choose ", tags$i("Remote (download what is needed)"), " in the Load tab to use the ethoscope database of another ",
      "computer (by default the node, cv1). The metadata is checked against the list of recordings of that computer (its index.txt), ",
      "and the .db files of your flies are downloaded into the local result folder, with the same folders. ",
      "A file is only downloaded again if it changed (e.g. the recording was still running), so the next loads are fast."
    ),
    tags$h4("DAM monitors"),
    tags$pre("file,start_datetime,stop_datetime,region_id,genotype\nMonitor22.txt,2019-06-17 08:00:00,2019-06-20,1,wild type\nMonitor22.txt,2019-06-17 08:00:00,2019-06-20,2,mutant"),
    help_table(list(
      list("file", "Name of the monitor file, relative to the DAM result folder (set in the Load tab), e.g. Monitor22.txt."),
      list("start_datetime", "First day and time to load, as YYYY-MM-DD HH:MM:SS. It is also ZT0: use the time the lights turn on."),
      list("stop_datetime", "Last day (YYYY-MM-DD) or day and time to load."),
      list("region_id", "Channel of the monitor, 1 to 32. Without this column, all 32 channels are loaded with the same metadata."),
      list("Any other column", "As for ethoscopes.")
    )),
    tags$p("The check also verifies that the monitor files exist and have data between start_datetime and stop_datetime."),
    tags$h4("Problems with Excel and other spreadsheet programs"),
    tags$p(
      "Spreadsheet programs often change dates when they open or save a .csv. The date can end up as a number ",
      "(e.g. 44365, the number of days since 30 December 1899, which means 2021-06-18), or in your regional format ",
      "(e.g. 18/06/2021). The app does not recognise those as dates. When this happens, the metadata check tells you ",
      "which rows are affected and which date they most likely mean."
    ),
    tags$p(
      "To avoid it, format the date column as Text before typing the dates (right click > Format cells > Text), ",
      "or check the .csv in a text editor before uploading it. Excel files saved in some regions use ; instead of , ",
      "as separator: the app accepts both."
    ),
    tags$h4("The metadata check"),
    tags$p(
      "Before linking, every row is checked: missing columns, empty cells, dates, times, reference hours and region_ids ",
      "that cannot be read, duplicated flies, and ethoscopes or dates that are not in the database ",
      "(listing the closest recordings that do exist). All problems are listed at once, with the rows as numbered in Excel. ",
      "Problems of the whole file (e.g. a missing column) must be fixed before linking. Problems of some rows only ",
      "(e.g. a date with no recording) only exclude those rows: the table of flies shows them with the reason, and ",
      "the other flies can still be loaded. So do flies whose tube has no tracking data."
    ),
    tags$h4("The same fly in more than one row"),
    tags$p(
      "Two or more rows with the same ethoscope, date and region_id (in one sheet or in several sheets of the library) describe the same tube. ",
      "Each row is linked to its recording: the one started at its time, or without a time the last recording of the day. ",
      "If every row is linked to a different recording, the row whose recording started latest is used and the others are left out. ",
      "If that cannot be decided, none of them is used: when they are all linked to the same recording (e.g. no time column, ",
      "so all of them go to the last recording of the day), when some are linked and others are not (no recording that day or at their time, ",
      "or another problem of the row), or when none is. ",
      "A warning lists every row left out, the reason and the recordings of that day; add a time column (HH:MM:SS, the start of the recording) ",
      "to say which flies were loaded when, e.g. when flies were swapped and the ethoscope started again the same day."
    ),
    tags$p(
      "The same fly in several flyhostel experiments (one row per experiment) is not a problem: when every row has a flyhostel_date ",
      "(YYYY-MM-DD), all different, and the other columns filled in all of them are the same (the flyhostel columns, such as flyhostel_time, ",
      "basedir, identity and number_of_animals, and comments may differ), the fly is loaded once. Its flyhostel columns get the values of all ",
      "its rows in flyhostel_date order, separated by \"; \" (e.g. flyhostel_date 2026-05-04; 2026-05-06), and an info message lists these flies."
    ),
    tags$h4("Lining up the sleep deprivation (SD) night"),
    tags$p(
      "Some recordings have one normal night before the SD, others two or more, and then the SD night of some flies falls on a normal ",
      "night of others in the mean of all flies. Write in ", tags$i("Normal nights to keep before the first SD night"), " how many ",
      "normal nights all of them should have. Every recording with an SD schedule is moved by whole days, so that its first SD starts ",
      "after that number of nights, and the data before the new ZT0 is dropped. For example, with 1, a recording with two normal nights ",
      "loses the data before ZT24, and its SD moves from ZT60 to ZT36. A recording with fewer nights is moved to later days and loses nothing."
    ),
    tags$p(
      "Only the start of the first SD, as set in the ethoscope, is used. Recordings without SD schedule (controls) follow the SD recordings ",
      "loaded with the same date in the metadata: their nights are counted up to the SD of those recordings, and they are moved in the same way. ",
      "A control is not changed if no SD recording was loaded with its date, or if the SD recordings of its date give different numbers of nights. ",
      "DAM data is not changed. "
    ),
    tags$p(
      "Sleep is scored before the alignment, on all the data. A table below the flies says what was done with each recording, ",
      "and the number of nights is next to the name of the dataset in the top bar, also in saved sessions ",
      "(columns sd_nights_kept and sd_shift_days of the metadata). To change it, load the flies again."
    ),
    tags$h4("Loading only some hours: the time window"),
    tags$p(
      "Write in ", tags$i("Time window (ZT hours)"), " the first and the last hour to load, e.g. From 0 and To 72 for the first 3 days. ",
      "Only these hours of each fly are read from the .db files: the rest never reaches the memory of the server, so large datasets load ",
      "with less memory (and somewhat faster: the files are still gone through). Empty boxes: from the start, or to the end of the recording; ",
      "both empty, all the data, as before. The hours are those of the data in the app: since ZT0 of each fly (its reference_hour), ",
      "and after the alignment on the SD if ", tags$i("Normal nights to keep before the first SD night"), " is set (then 0 to 72 is ",
      "the same 3 days around the SD for every fly: the shift of each recording is worked out from its SD schedule before reading). ",
      "A row at exactly To is left out (0-24 and 24-48 share no row). The window is used when the flies are loaded (Load tab, the metadata ",
      "library, which loads with the options of the Load tab, and reload); it is shown next to the name of the dataset in the top bar. ",
      "The Raw tab reads only the hours of the window too (its time range is kept inside it)."
    ),
    tags$p(
      "The edges. A run without movement is sleep when it lasts the minimum time immobile (5 min), and then all of it is asleep. To score ",
      "the first and last minutes as in the whole recording, a few minutes before From and after To are also read (the longest minimum time ",
      "immobile, plus the window length, the masking duration and 2 min, rounded up to whole minutes: 8 min with the defaults), scored and ",
      "then dropped. So everything inside the window is the same as in the full load cut to the window, with one exception in the first ",
      "minutes: midline_crosses may miss one crossing if the fly stayed in the band around the midline during those minutes (the side it came ",
      "from is not known). The distances (sum_distance, max_distance) are measured, as in the full load, from the step of a frame without ",
      "movement of the whole recording (one number read from the .db file). The SD scored with its own parameters is cut in the same way ",
      "(an SD cut by the window may have slightly different distances in it). Scoring windows, bins and ",
      "days are counted from ZT0 as always: a bin cut by the window (e.g. From 1.5 with 1 h bins) holds only the part inside it."
    ),
    tags$p(
      "The table of flies still describes the whole recording (From, To, Hours, Rows). Flies without data in the window say so and are ",
      "not loaded. Saved sessions keep the window: opening one puts it back in the Load tab, so reload loads the same hours, and the ",
      "reproducibility script reads the same window. The cache keeps a windowed load apart from a full one. DAM data (one row per minute) ",
      "is read whole and cut to the window once loaded."
    ),
    tags$h4("Choosing the flies to load"),
    tags$p(
      "After linking, every fly is listed with the data available for it, and all the flies that can be loaded are ticked. ",
      "Untick the flies you don't want (e.g. dead or escaped flies), or use ", tags$i("Select all / Deselect all"), ", and press ",
      tags$i("Load selected flies"), ". Changing the scoring parameters, or loading again, keeps the selection. ",
      "The reproducibility script only loads the flies selected."
    )
  )
}

help_scoring <- function() {
  tagList(
    tags$p(
      "The ethoscope records the position of each fly several times per second. The app splits the recording into ",
      "short windows and decides, for each window, whether the fly moved. A fly is ", tags$b("asleep"),
      " when it has not moved for at least the minimum time immobile (classically 5 minutes)."
    ),
    help_table(list(
      list("Window length", "Length (s) of the windows the data is split into (default 10 s). Each window is scored as moving or not moving. Multiples of 5 s, from 5 to 60 s. Every window is kept, whatever its length (since 3.15.1; before, 5, 15, 25... s lost or repeated half of the windows, so only multiples of 10 s were offered from 3.4.0 to 3.15.0). With short windows some have no frame of the fly (ethoscopes record about 2 frames per second) and moving and asleep are computed on less movement: sleep values change with the window length."),
      list("Movement threshold (velocity correction coefficient)",
           "A window is scored as moving if, between two consecutive frames, the fly moved more than this fraction of the tube width. Lower values detect smaller movements (less sleep); higher values ignore them (more sleep). Default 0.0048."),
      list("Minimum time immobile", "Time (s) a fly must stay immobile to be considered asleep. 300 s is the standard 5 minute rule."),
      list("Annotations", tagList(
        "Always the same two: the ", tags$b("sleep annotation"), " (the moving and asleep variables) and the ",
        tags$b("SD in-progress annotation"), " (sd_on, TRUE while the sleep deprivation is running). ",
        "The distance moved is in the movement columns (Compute movement columns in the Load tab)."
      )),
      list("Curate", "Discard minutes with too little tracking data (20 positions or fewer per minute), typically when the fly was not detected.")
    )),
    tags$p(
      "Movement in the 6 s after an interaction (the sleep depriver moving the tube) is ignored, so the SD itself does not count as the fly waking up. ",
      "Change it with ", tags$i("Ignore movement after an interaction"), ": use 0 when the interaction is light (optogenetic stimulation), ",
      "which does not move the tube, so all the movement of the fly counts."
    ),
    tags$p(
      tags$i("Midline margin for midline crosses"), " (default 0.02 of the ROI width, about 7 pixels or 1.3 mm, half a fly; ",
      "from 0 to 0.49; shown only when ", tags$i("Compute movement columns"), " of the Load tab is on, see below): ",
      tags$code("midline_crosses"), " of the Sleep (scored) download counts a crossing of the middle of the tube only when the ",
      "fly gets more than this past the middle, on the other side, so that tracking jitter around the middle does not count. ",
      "In OR88 (61 flies), median crossings per fly and day: 1070 with 0, 1048 with 0.005, 1029 with 0.01, 1027 with 0.02, ",
      "1022 with 0.04, 1014 with 0.06. It applies to the whole recording, SD included, and does not change the sleep scoring. ",
      "It is not used by DAM data. Changing it scores the flies again (each margin has its own cache), and a session keeps it."
    ),
    tags$p(
      tags$i("Compute movement columns"), " (switch of the Load tab, off by default): with it on, the flies are scored with ",
      tags$code("max_distance"), ", ", tags$code("sum_distance"), ", ", tags$code("n_points"), " and ", tags$code("midline_crosses"),
      " (see the Sleep (scored) download), and the Sleep analysis plot, its filters, One value per fly and the downloads offer them. ",
      "Off, they are not computed (loading is lighter and the cache smaller) and nowhere in the app; ", tags$code("moving"),
      " and ", tags$code("max_velocity"), " are always there. Turning it on or off scores the loaded flies again. ",
      "A session saved with it on opens with it on (and with its midline margin), and reload uses the switch as it is."
    ),
    tags$h4("DAM monitors"),
    tags$p(
      "DAM monitors count how many times the fly crosses an infrared beam each minute (", tags$code("activity"), "). ",
      "A minute with at least one beam cross is a minute moving, and the fly is asleep after the minimum time immobile without crossing. ",
      "The other parameters (window length, movement threshold, annotations, curate, SD) only apply to ethoscopes, ",
      "and so do the Raw tab and the snapshot viewer."
    ),
    tags$h4("Different parameters during sleep deprivation (SD)"),
    tags$p(
      "The tube rotations of the SD can make the tracking noisier. Tick ", tags$i("Use different parameters during SD"),
      " to score the SD period with its own window length, threshold and minimum time immobile. The SD period is read ",
      "from the SD schedule (date range) set in the ethoscope, e.g. ", tags$code("2021-06-19 17:00:00 > 2021-06-20 05:00:00"),
      ". Flies of ethoscopes without SD schedule are scored with the default parameters."
    ),
    tags$p(
      "Every window is in the data once: during the SD it is scored with the SD parameters, and the rest of the time with the default ones. ",
      "The ", tags$code("interval"), " column (default or sd) tells which were used, and ", tags$code("sd_scored"),
      " in the metadata is TRUE for the flies with SD. The window that starts at the SD start has the SD scoring, and ",
      "the one that starts at the SD end the default scoring. If the SD does not start or end at a multiple of both window lengths, the ",
      "scoring changes at the next multiple inside the SD (also if the first window of the SD could not be scored). An SD with several date ranges is scored with the SD parameters in all of them."
    ),
    tags$p(
      "The SD is scored on its own: a fly immobile since before the SD is asleep in it only once it reaches the minimum time immobile of the SD ",
      "within the SD. Parts of the SD without data in the SD scoring are left empty, not filled with the default scoring. ",
      "A bin across the start or end of the SD is one bin with all its windows, each weighing its length, and its ",
      tags$code("interval"), " is the one that covers most of it. A bout across them is one bout."
    ),
    tags$p(
      "Changing a parameter scores the loaded flies again. If they are still loading, they are scored again ",
      "with the new parameters as soon as the current load is done."
    )
  )
}

help_binning <- function() {
  tagList(
    tags$p(
      "The scored data has one row every few seconds. To plot it, it is summarised in bins (default 30 minutes): ",
      "each bin gets one value per fly and variable."
    ),
    help_table(list(
      list("Bin length", "Length of each bin, in minutes."),
      list("mean", "Average over the bin. For asleep, this is the fraction of the time spent asleep (0 to 1)."),
      list("median, max, min", "Median, maximum and minimum value in the bin.")
    )),
    tags$h4("P(Wake) and P(Doze)"),
    tags$p(
      "Every binned dataset also has the columns ", tags$code("p_wake"), " and ", tags$code("p_doze"), ", computed as in ",
      external_link("Wiggin et al. 2020 (PNAS)", "https://www.pnas.org/doi/10.1073/pnas.1917573117"),
      ": the recording is split in 1 minute bins, active if the fly moved in that minute (DAM: any beam cross). ",
      tags$b("P(Wake)"), " is the fraction of inactive minutes followed by an active minute; ",
      tags$b("P(Doze)"), " the fraction of active minutes followed by an inactive one. ",
      "A high P(Wake) means a lighter sleep; a high P(Doze) a higher sleep pressure."
    ),
    tags$p(
      "The sketch below uses the same example as Fig. 1A of the paper (left) and shows how the app computes it (right), ",
      "with the differences numbered. The bins here are 5 minutes long to keep it small."
    ),
    tags$img(
      src = fsl_asset("static/p_wake_doze.svg"), class = "fsl-help-figure",
      alt = "P(Wake) and P(Doze): the method of Wiggin et al. 2020 next to the one of FSLRetho"
    ),
    tags$p(
      "In a bin where a fly was inactive only for a minute or two, a single transition gives P(Wake) = 0.5 or 1, ",
      "and these values make the population average jump. Such bins are left empty: set the minimum number of minutes ",
      "in the binning menu (", tags$code("n_inactive"), " and ", tags$code("n_active"), " give the number of minutes used; ",
      "0 keeps every value, as in the paper). Longer bins also give smoother traces: the paper used 90 minute intervals. ",
      "Minutes without data (e.g. removed by Curate) are skipped: no transition is counted across them."
    ),
    tags$p(
      "Sleep binning applies to the Sleep analysis tab, Bout binning to the Bout analysis tab. During SD, ",
      tags$code("sd_on"), " is TRUE only for bins where the SD was running the whole time, and ",
      tags$code("pareto"), " flags bins where an awake fly stayed in a small part of the tube (a sign of poor tracking)."
    ),
    tags$h4("Bouts"),
    tags$p(
      "A sleep bout is a run of consecutive windows asleep. The bout analysis finds every sleep bout with its ",
      tags$code("duration"), " (seconds) and start time, and bins them by start time: ",
      tags$code("duration"), " is then the average length of the sleep bouts that started in the bin. Wake bouts separate the sleep bouts, ",
      "and are not averaged (they were until version 3.4.0). Bouts cut by the start or the end of the data are counted with the part recorded."
    ),
    tags$h4("One value per fly"),
    tags$p(
      "The bar plot at the bottom of the Sleep and Bout tabs shows one bar per fly, computed on the data of the plot above ",
      "(with all its filters: times, days, phases, metadata and values). Flies are sorted by date, machine and ROI. Hover a bar ",
      "(or a point of the Groups and Sleep latency plots) to see which fly it is: it is outlined in all these plots of the tab, ",
      "with its details next to the mouse. The line below each plot says which data the values come from (times, days, phases, ",
      "flies, filters, SD alignment). For sleep, the value ",
      "is minutes of sleep: over the whole period shown, per day, or in the light (ZT 0-12) or dark (ZT 12-24) phase per day. ",
      "Per day, the sleep in the bins shown (all filters) is divided by the days of data of the fly within the time and day ",
      "filters only (its hours of data there / 24; for the light or dark phase, its light or dark phases there: hours / 12). ",
      "Filters on the phase or on values (e.g. asleep) never shrink these days: with only the light phase kept, the sleep per day ",
      "is the light-phase sleep of each whole day (before version 3.13.2 it was divided by the light hours only, about twice as ",
      "much). A fly whose recording ends early has fewer days. With Over on the dark phase and a filter keeping only the light ",
      "phase (or the reverse), the values are empty, not 0. ",
      "For bouts it is the mean duration of all the sleep bouts of the fly that start in the period, each weighing the same, so it does not ",
      "depend on Bout binning (until version 3.6.0 it was the average of the bins). For other variables (P(Wake), activity...) it is the ",
      "average of the bins over the period."
    ),
    tags$h4("Sleep latency"),
    tags$p(
      "The Sleep latency box (Sleep analysis tab) shows, for every fly, the minutes from lights off (ZT12) to the start of the ",
      "first sleep bout of the night, averaged over all the nights recorded (ZT12, ZT36...). A bout already running at lights off ",
      "does not count, and nights without a bout starting between ZT12 and ZT24 are skipped (", tags$code("nights"),
      " in the download gives the number of nights averaged). Unfold ", tags$b("Latency"), " to use the latency to the longest ",
      "sleep bout of the night instead. Only the flies and nights shown in the sleep plot (with its filters) are used: a night ",
      "counts if the plot shows a bin in it or the bin just before lights off, and then the whole night of the recording is used, ",
      "whatever the filters on times, phases or values. Over (One value per fly) does not apply to it."
    )
  )
}

help_plots <- function() {
  tagList(
    tags$p(
      "The Sleep, Bout and Period tabs use esquisse: drag variables to the X, Y, fill, colour or facet boxes to build the plot. ",
      "The panel below the plot lets you change the labels, the appearance, filter the data and see the R code of the plot."
    ),
    tags$p(
      "Filters matter: the Period analysis uses the data of the Sleep analysis tab ", tags$i("after"), " its filters, ",
      "and the summaries use the data of the plot above them."
    ),
    tags$p(
      "To look at some days or at one phase only, filter by ", tags$code("day"), " (1 for ZT 0-24, 2 for ZT 24-48, and so on) ",
      "and ", tags$code("phase"), " (L for the light phases, ZT 0-12, 24-36...; D for the dark phases, ZT 12-24, 36-48...) ",
      "in the Data panel below the plot. The day filter lists the days in the data: keep the ones to show, ",
      "e.g. 2 and 3, or 1 and 4 (they do not need to be consecutive)."
    ),
    tags$p(
      "The other columns of whole numbers are lists of their values too, in increasing order: ", tags$code("n_inactive"),
      " and ", tags$code("n_active"), " (minutes used for P(Wake) and P(Doze) in each bin), ", tags$code("sd_shift_days"),
      " and the columns of the metadata with whole numbers only (e.g. ", tags$code("reference_hour"), "). ",
      "A long list scrolls and has two links: All, and None to then type the values to keep (the list searches as you type). ",
      "A column with 50 values or more (e.g. ", tags$code("n_inactive"), " with bins of 50 min or more) keeps a slider, ",
      "in steps of 1. Columns with decimals (", tags$code("start_sd"), ", ", tags$code("end_sd"), ", the measures) keep their slider. ",
      "In the plot builder these lists are categories (one colour per value); the summaries and the downloads use them as numbers."
    ),
    tags$p(
      tags$b("Data of a plot"), ": right-click a plot and choose ", tags$i("Download data (CSV)"), " to get what it shows, one row ",
      "per point or group, with the filters, time window and summary of the plot: the first plot of the Sleep and of the Bout ",
      "analysis tabs (with t on the X axis: per group and bin, t in hours as plotted and in seconds, the mean, sd, sem and number of ",
      "flies of the variable on Y, in the unit of its axis, and the metadata columns used as colour, fill, group, facet or filter), ",
      "One value per fly and Groups of both tabs, and Sleep latency (one row per fly: its id, the metadata columns used, and its own ",
      "value, in a column named after the variable). Groups and Sleep latency also have ", tags$i("Download group summary (CSV)"),
      ": one row per group (the X axis, or all the flies) with the number of flies and the mean, sd and sem of their values. ",
      "The file is named after the plot, the variable and the date. To get the menu of the browser instead (copy or ",
      "save the image), hold Shift while right-clicking."
    ),
    tags$p(tags$b("Premade"), " shows the sleep and SD interactions of every fly, without any configuration."),
    tags$h4("Snapshot viewer"),
    tags$p(
      "When flies are linked, a warning lists the recordings whose .db file has no snapshots (no table IMG_SNAPSHOTS, or an empty one), ",
      "with the ethoscope, the date and the path of the file. Their flies can be linked and loaded as usual. "
    ),
    tags$p(
      "During the experiment the ethoscope saves a picture of the arena every few minutes. The snapshot viewer shows ",
      "them for each recording of the loaded flies, to check the tracking, the tubes or the sleep deprivation."
    ),
    help_table(list(
      list("Recording", "One of the .db files of the loaded dataset. The table shows how many snapshots it has and when they were taken."),
      list("Snapshots to extract", "Long recordings are grouped in 10 minute blocks. All snapshots selects everything; SD only selects the snapshots taken during the SD (with one block before and after)."),
      list("Extract and show", "Extracts the selected snapshots with their date and time, and shows them. Use the slider (or its play button) to go through them. Snapshots already extracted are reused."),
      list("Make .mp4 video", "Downloads a video of the selected snapshots at the chosen frames per second."),
      list("Show flies", paste(
        "Off by default. Draws a circle around each fly tracked at the time of the snapshot, coloured by whether the fly is asleep",
        "then (a legend under the snapshot): sky blue asleep, orange awake, grey and dashed unknown (no loaded fly in that ROI, or",
        "the time of the snapshot outside its data). Asleep is the value of the loaded fly's scoring window that contains the time",
        "of the snapshot, as in Sleep (scored): same windows and window length (that of the SD scoring during the SD), and time",
        "aligned on the SD if the data is. The circle is drawn from",
        "the row of its ROI whose time is exactly that of the snapshot (the snapshot is a tracked frame; in the recordings checked",
        "almost every ROI has one). An ROI without such a row gets no circle. The position is x and y of the .db file, pixels",
        "from the corner of the ROI (x + ROI x, y + ROI y in the frame). The .db file is only read; the positions found are kept",
        "in the cache folder of the snapshots. Snapshots taken every minute or less often: the positions of all the extracted",
        "snapshots are looked up at once, in the background; more frequent snapshots: only that of the snapshot shown."
      )),
      list("Show metadata on hover", paste(
        "Off by default; works with Show flies on. Hover anywhere in an ROI (its rectangle is outlined in gold): a panel right",
        "under the snapshot shows its ROI, whether its fly is asleep (yes or no, with the scoring window; or why it is unknown),",
        "the position of the fly (in the frame, and in the ROI as in the data; \"not tracked at this time\" for an ROI without a",
        "circle) and the time of the snapshot, then the metadata of the loaded fly of that ROI (all its columns: id, region_id,",
        "genotype...). An ROI whose fly is not loaded says \"not loaded\". With no ROI hovered the panel says \"Hover a fly to",
        "see its metadata\"; it keeps its height, so the page does not move."
      ))
    )),
    tags$h4("Raw tab"),
    tags$p("Shows the position of one fly in the tube (x along the tube, y across), at full resolution, next to its sleep and the SD interactions. Use it to check whether the scoring makes sense."),
    help_table(list(
      list("Fly", "The fly to show."),
      list("Time range", paste(
        "Hours since ZT0 to load; only these hours of the fly are read from its .db file. Loading days of raw data takes long: start",
        "with a short range. If the data was loaded with a time window (Load tab), the slider goes from its From to its To (7 days from",
        "From if To is empty), and the note under it gives the window: the Raw tab reads only the hours of the range inside the window,",
        "after the alignment on the SD if any, as the Load tab. A point at exactly the end of the range is left out.")),
      list("Keep 1 point every", "Show 1 of every n positions, to keep the plot fast."),
      list("SD only", "Show only the data recorded while the SD was running. Ticked when you choose a fly whose ethoscope has an SD schedule, unticked otherwise."),
      list("Show the snapshot when hovering the plots", "Shows, next to the mouse, the snapshot taken closest to the time under it, with the ROI of the fly outlined in yellow. Choose to see the whole snapshot or only the ROI of the fly.")
    ))
  )
}

help_period <- function() {
  tagList(
    tags$p("The Period analysis tab looks for daily (circadian) rhythms in the data shown in the Sleep analysis tab."),
    tags$h4("Periodogram"),
    tags$p("For each fly, how strongly the signal repeats with each period. A fly with a 24 h rhythm has a peak at 24 h."),
    help_table(list(
      list("Signal", "Variable to analyse, usually asleep."),
      list("Algorithm", "Chi-square (Sokolove-Bushell, the most common), autocorrelation or Lomb-Scargle (tolerates missing data)."),
      list("Period range", "Range of periods (hours) to test."),
      list("Significance level (alpha)", "A period is significant when its power is above the threshold for this alpha. signif_power is power minus that threshold: above 0 means significant. The highest peaks are marked in the peak column.")
    )),
    tags$h4("Spectrogram"),
    tags$p(
      "A continuous wavelet transform: the power of each period (y axis) over time (x axis). ",
      "It shows whether the rhythm changes during the experiment, e.g. after a treatment. ",
      "Right-click it and choose ", tags$i("Download data (CSV)"), " for what the tiles show: for each time and period, ",
      "the mean of the power over the flies (the value of the tile), its sd and sem, and the number of flies. The same on the Periodogram gives its rows: the ",
      "signif_power of each fly at each period."
    ),
    tags$h4("Run and Stop"),
    tags$p(
      "Run computes the periodogram or spectrogram of the flies shown in Sleep analysis; with many flies or days it can take ",
      "minutes. Stop ends it at once: the result of the previous run, if any, stays on screen. A run is also stopped when ",
      "you close or reload the page."
    )
  )
}

help_other <- function() {
  tagList(
    tags$h4("Download datasets"),
    tags$p("The Download datasets tab describes every file, with an example of its first rows; the menu of the same name in the top bar has the same files."),
    help_table(list(
      list("Ethoscope .db files", "The raw recordings of the loaded flies, in a .zip."),
      list("Sleep (scored)", paste(
        "One row per fly and window: asleep and, for ethoscope data, moving (as scored), max_velocity (the largest distance",
        "between two consecutive frames of the window, as a fraction of the width of the region of interest, divided by the",
        "Velocity correction coefficient: moving is max_velocity above 1. Despite its name it is not a velocity and has no",
        "unit; the name is kept for compatibility with the rest of rethomics), sum_distance (the distance moved in the",
        "window, as a fraction of the width of the region of interest: the sum of the distances between consecutive frames;",
        "called sum_velocity in 3.14.0, and renamed when a session saved then is opened) and midline_crosses (the number of",
        "times the fly crossed the middle of its tube in the window). A crossing counts only when the fly goes past a band",
        "around the middle, the Midline margin d of the Scoring parameters (0.02 of the ROI width by default, about 7 pixels",
        "or 1.3 mm, half a fly): its side is known only when x < 0.5 - d or x > 0.5 + d, and in the band it keeps the last",
        "side known, so tracking jitter around the middle and going into the band and back do not count. The crossing is",
        "counted in the window where the fly reaches the far edge of the band, once, also when it started in the window",
        "before; a crossing reached in a frame masked after an interaction (the sleep depriver moved the tube) is not",
        "counted. With d = 0 every change of side counts, as beam_crosses of sleepr. max_distance, sum_distance, n_points",
        "and midline_crosses are there only when Compute movement columns (Load tab) is on. The card of the Download",
        "datasets tab says exactly how they are computed."
      )),
      list("Sleep (binned)", paste(
        "The bins of the Sleep analysis plot, with its filters: the plotted variable first, then the interval (default / sd),",
        "then asleep, sleep_minutes (minutes asleep in the bin), P(Wake) and P(Doze) with the minutes they are computed on",
        "(n_inactive, n_active), interactions, moving, activity, max_velocity, is_interpolated (windows without data,",
        "filled in) and sd_on, those in the data. For ethoscope data loaded with Compute movement columns on, also the totals of the",
        "bin: sum_distance (distance moved, in ROI widths), n_points (frames) and midline_crosses (crossings), and",
        "max_distance (the largest step between two frames in the bin, in ROI widths). These four keep their name and are",
        "summed (max_distance: the largest) whatever the summary function chosen, which applies to the other variables",
        "(asleep, moving, max_velocity...); windows without frames are left out, and a bin with none of them is empty."
      )),
      list("Sleep (binned, average of flies)", paste(
        "The average of the flies in each bin of the file above, for the plotted variable: the mean (every fly weighs the same),",
        "n_flies (flies with data in the bin), sd and sem. One row per bin and group: the metadata columns, day or phase used in the",
        "plot as color, fill, group, facet... Without any, the average of all flies. Then the same for moving (fraction of the windows),",
        "P(Wake), P(Doze) and interactions (mean number per window), each with its own number of flies (_n), _sd and _sem: flies without P(Wake)",
        "or P(Doze) in a bin are left out of its mean."
      )),
      list("Sleep bouts (binned)", "The data of the Bout analysis plot, with its filters: the mean duration of the sleep bouts that start in each bin."),
      list("Sleep bouts (one row per bout)", "The same sleep bouts before binning: when each one starts (t) and its duration, in seconds."),
      list("Sleep summary", paste(
        "One row per fly and day, with the minutes asleep in the light phase (sleep_minutes_L, ZT 0-12), in the dark phase (sleep_minutes_D, ZT 12-24)",
        "and their sum (sleep_minutes). Day 1 is ZT 0-24. Empty: no data in that phase. data_minutes_L and data_minutes_D are the minutes of data in each",
        "phase (720 if complete). Add up the days of a fly to get its total."
      )),
      list("Sleep summary, as plotted", "One row per fly: the bars at the bottom of the Sleep analysis tab."),
      list("Sleep bouts summary", paste(
        "One row per fly, in minutes: the mean duration of its sleep bouts (the bars at the bottom of the Bout analysis tab), its longest (max)",
        "and its shortest (min) one. Every bout weighs the same, whatever the bins."
      )),
      list("Raw data", "The raw data of the fly last plotted in the Raw tab."),
      list("Periodogram / Spectrogram", "The results of the Period analysis tab.")
    )),
    tags$p("Each file has the fly (id; the groups in the average of flies), the time (t, in seconds since ZT0) for time series, and the value, with a name saying what it is, e.g. fraction_of_time_asleep or sleep_per_day_minutes."),
    tags$p(
      "Since 3.11.0 the columns in minutes end in _minutes, not _min, which could be read as minimum (min_ at the start of a name,",
      "e.g. min_bout_duration_minutes or min_asleep with the Summary function min, is the minimum). Only the names changed, not the values.",
      "Scripts that read the old names must use the new ones:"
    ),
    tags$table(
      class = "fsl-help-table",
      tags$thead(tags$tr(tags$th("Old name"), tags$th("New name"), tags$th("Files"))),
      tags$tbody(lapply(seq_len(nrow(RENAMED_COLUMNS)), function(i) {
        tags$tr(tags$td(tags$code(RENAMED_COLUMNS$old[i])), tags$td(tags$code(RENAMED_COLUMNS$new[i])), tags$td(RENAMED_COLUMNS$files[i]))
      }))
    ),
    tags$h4("Sessions"),
    tags$p(
      "The Sessions menu (top bar) saves the loaded dataset on the server under the name you type, and opens ",
      "a saved one, which is much faster than loading from the database again. Shared sessions are visible to every user; ",
      "signed-in users can also save sessions only for themselves (they can delete those). ",
      "The reload button (top right) links the metadata of the last source of data again (downloading the recordings that ",
      "changed, e.g. one that is still running) and loads the same selection of flies: the metadata file uploaded, the ",
      "selection of my metadata library, or the flies of the session opened last, whichever came last. Its tooltip says which. ",
      "A session is reloaded with the scoring parameters of the top bar and the nights to keep of the Load tab."
    ),
    tags$h4("Accounts"),
    tags$p(
      "An account is optional: everything works without one. From the Account menu (top bar) anybody can create an account ",
      "with a username and a password; signed in, you can keep sessions and metadata library selections of your own. ",
      "The browser stays signed in for 60 days, or until you sign out. The connection to FSLRetho is not encrypted, ",
      "so use a password you don't use anywhere else. Ask the administrator of the server to remove an account or reset a password."
    ),
    tags$h4("Metadata library"),
    tags$p(
      "Users given access by the administrator see a My metadata library box in the Load tab, with the metadata sheets kept ",
      "on the server (one .csv per sheet). Select all / Deselect all ticks every sheet or none. The sheets ticked are combined into one table of flies: rows without an ethoscope ",
      "recording are left out, and so are copies of a fly found in another sheet. Filter by any column (e.g. genotype, sex) and by ",
      "the date the recordings started, then Link & load these flies. At first the dates are the last day found in any sheet of the ",
      "library and the two days before it; the dates you choose are kept when you tick other sheets. A column that is not in every sheet gets NONE for ",
      "the flies of the other sheets. Save selection keeps the sheets and filters to use them again; a session saved from ",
      "a selection keeps it too, so opening the session brings the selection back, and Link & load includes the flies added ",
      "to the sheets since."
    ),
    tags$h4("Errors and logs"),
    tags$p(
      "When something goes wrong the app says what it was doing, and gives an error id (e.g. E-104233-9f2c) when the ",
      "message cannot be shown; a plot that cannot be drawn says so in its place, with its error id. Give that id to the ",
      "administrator. Administrators (the users with access to the metadata library, unless the configuration lists ",
      "others under admins) see a Logs button in the top bar: the end of the log of the server, with a filter (e.g. the ",
      "error id), errors only, refresh and a download of the whole log. Other users do not see it."
    ),
    tags$h4("Other tabs"),
    tags$p(tags$b("Reproducibility script"), " gives an R script that repeats the analysis outside the app. ",
           tags$b("About"), " lists the versions of R and of every package the app uses.")
  )
}

helpPageUI <- function(id) {
  navlistPanel(
    widths = c(2, 10), well = FALSE,
    tabPanel("How the app works", help_workflow()),
    tabPanel("Metadata", help_metadata()),
    tabPanel("Scoring parameters", help_scoring()),
    tabPanel("Binning and bouts", help_binning()),
    tabPanel("Plots and raw data", help_plots()),
    tabPanel("Period analysis", help_period()),
    tabPanel("Downloads, sessions and accounts", help_other())
  )
}
