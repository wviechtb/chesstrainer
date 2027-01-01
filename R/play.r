play <- function(lang="en", online, ...) {

   if (!interactive())
      return(.text("interactive"))

   if (!is.element(lang, c("en","de")))
      stop("Argument 'lang' must be either 'en' or 'de'.", call.=FALSE)

   assign("lang", lang, envir=.chesstrainer)

   # set warn=1 for easier debugging

   owarn <- options()$warn
   options(warn=1)
   on.exit(options(warn=owarn))

   iswin  <- isTRUE(identical(tolower(.Platform$OS.type), "windows"))
   isrgui <- isTRUE(identical(tolower(.Platform$GUI), "rgui"))

   assign("iswin",  iswin,  envir=.chesstrainer)
   assign("isrgui", isrgui, envir=.chesstrainer)

   if (missing(online)) {
      isonline <- isTRUE(curl::has_internet())
   } else {
      isonline <- online
   }

   # get arguments passed via ... and assign values either from ... or the defaults

   ddd <- list(...)

   defaults <- list(player="", seqdir="", seqdirpos=1L, mode="add", startdelay=0, welcome=TRUE, advanced=FALSE, flush=FALSE, selmode="score_random", timed=FALSE, timepermove=5, searchshow="searchterms",
                    expval=2, target=0, multiplier=0.8, adjustwrong=40, adjusthint=20, showeval=TRUE, evalsteps=5, movestoshow=5, entriesperpage=12,
                    showcoords=TRUE, showtransp=TRUE, showmatdiff=TRUE, showbestnumber=FALSE, san=TRUE, piecesymbols=1, wait=TRUE, delay=0.5, idletime=120, mintime=60, sleepadj=0, volume=50,
                    showgraph=FALSE, repmistake=FALSE, zenmode=FALSE, compseq=TRUE,
                    cex=1, cex.top=1.4, cex.bot=0.7, cex.eval=0.5, cex.coords=0.85, cex.matdiff=1.1, cex.plots=1.0, cex.glyphs=1.6, cex.lichess=0.8,
                    sfpath="", depth1=12, depth2=20, depth3=8, sflim=NA, multipv1=1, multipv2=1, threads=1, hash=256, hintdepth=10, monthssfcache=12, usesfcache=TRUE,
                    difffun=1, difflen=15, diffmin=5,
                    mar=c(5.5, 5.5, 5.5, 5.5), mar2=c(11, 11, 9, 9),
                    lichessdb="lichess", speeds="blitz,rapid,classical", ratings="1200,1400,1600,1800", liout=1, lisort=1, barlen=50, invertbar=FALSE,
                    token="", uselicache=TRUE, showlibar=TRUE, monthslicache=12, minfreq=0, minperc=0,
                    contanalysis=FALSE, contliquery=FALSE,
                    pagesavesearch=1, pagebookmarks=1, pageseqdir=1,
                    switch1=ifelse(iswin && isrgui, "bringToTop(-1)",        "invisible()"),
                    switch2=ifelse(iswin && isrgui, "bringToTop(dev.cur())", "invisible()"),
                    quitanim=TRUE, inhibit=FALSE, raster=TRUE) # these are not saved as part of the settings

   quitanim <- inhibit <- raster <- NULL # to avoid the 'no visible binding for global variable ...' warnings from R CMD check

   for (element in names(defaults)) {
      if (is.null(ddd[[element]])) {
         val <- defaults[[element]]
      } else {
         val <- ddd[[element]]
      }
      assign(element, val)
   }

   # ensure that argument values passed via ... are sensible and expand elements as needed

   seqdirpos <- as.integer(round(seqdirpos))
   if (!is.element(mode, c("add","test","play","analysis")))
      mode <- "add"
   startdelay <- max(0, startdelay)
   timepermove <- max(1, timepermove)
   expval <- max(0, expval)
   target <- min(100, max(0, target))
   target <- round(target)
   multiplier <- min(1, max(0, multiplier))
   adjustwrong <- min(100, max(0, adjustwrong))
   adjustwrong <- round(adjustwrong)
   adjusthint <- min(100, max(0, adjusthint))
   adjusthint <- round(adjusthint)
   if (length(showeval) == 1L)
      showeval <- c(add=showeval, test=showeval, play=showeval, analysis=showeval)
   evalsteps <- max(2, evalsteps)
   evalsteps <- round(evalsteps)
   movestoshow <- max(0, movestoshow)
   movestoshow <- round(movestoshow)
   entriesperpage <- max(4, entriesperpage)
   entriesperpage <- round(entriesperpage)
   piecesymbols <- min(3, max(1, piecesymbols))
   piecesymbols <- round(piecesymbols)
   delay <- max(0, delay)
   idletime <- max(1, idletime)
   mintime <- max(1, mintime)
   sleepadj <- max(0, sleepadj)
   volume <- min(100, max(0, volume))
   volume <- round(volume)
   cex <- max(0.1, cex)
   cex.top <- max(0.1, cex.top)
   cex.bot <- max(0.1, cex.bot)
   cex.eval <- max(0.1, cex.eval)
   cex.coords <- max(0.1, cex.coords)
   cex.matdiff <- max(0.1, cex.matdiff)
   cex.plots <- max(0.1, cex.plots)
   cex.glyphs <- max(0.1, cex.glyphs)
   cex.lichess <- max(0.1, cex.lichess)
   if (is.null(sfpath) || length(sfpath) == 0)
      sfpath <- ""
   depth1 <- max(1, depth1)
   depth2 <- max(1, depth2)
   depth3 <- max(1, depth3)
   depth1 <- round(depth1)
   depth2 <- round(depth2)
   depth3 <- round(depth3)
   sflim <- max(0, round(sflim))
   if (!is.na(sflim) && (sflim > 20 && sflim < 1320))
      sflim <- NA
   sflim <- min(3190, sflim)
   sflim <- round(sflim/10) * 10
   multipv1 <- max(1, multipv1)
   multipv2 <- max(1, multipv2)
   multipv1 <- round(multipv1)
   multipv2 <- round(multipv2)
   threads <- max(1, threads)
   threads <- round(threads)
   hash.opts <- round(2^(6:11))
   hash <- hash.opts[which.min(abs(hash - hash.opts))]
   hintdepth <- max(2, hintdepth)
   hintdepth <- round(hintdepth)
   monthssfcache <- max(1, monthssfcache)
   difflen <- max(2, difflen)
   difflen <- round(difflen)
   diffmin <- max(2, diffmin)
   diffmin <- round(diffmin)
   if (length(mar) == 1L)
      mar <- rep(mar,4)
   mar <- pmax(mar,1)
   if (length(mar2) == 1L)
      mar2 <- rep(mar2,4)
   mar2 <- pmax(mar2,1)
   barlen <- min(100, max(10, barlen))
   barlen <- round(barlen)
   if (is.null(token))
      token <- ""
   if (!is.element(lichessdb, c("lichess","masters","broadcasts")))
      lichessdb <- "lichess"
   monthslicache <- max(1, monthslicache)
   minfreq <- min(100, max(0, minfreq))
   minperc <- max(0, minperc)

   verbose <- isTRUE(ddd$verbose)

   cols.all <- c("col.bg", "col.fg", "col.square.l", "col.square.d", "col.square.be",
                 "col.top", "col.bot", "col.help", "col.border",
                 "col.hint", "col.best1", "col.best2", "col.wrong", "col.rect", "col.annot",
                 "col.side.w", "col.side.b", "col.side.d", "col.time.fast", "col.time.slow")

   # create config directory and read/save settings and colors

   configdir <- tools::R_user_dir(package="chesstrainer", which="config")

   if (!dir.exists(configdir)) {
      cat(style_bold(.text("createconfigdir")))
      cat(configdir, "\n")
      success <- dir.create(configdir, recursive=TRUE)
      if (!success)
         stop(.text("dircreateerror"), call.=FALSE)
      settings <- list(lang=lang, player=player, seqdir=seqdir, seqdirpos=seqdirpos, startdelay=startdelay, welcome=welcome, advanced=advanced, flush=flush, selmode=selmode, timed=timed, timepermove=timepermove, searchshow=searchshow,
                       expval=expval, target=target, multiplier=multiplier, adjustwrong=adjustwrong, adjusthint=adjusthint, showeval=showeval, evalsteps=evalsteps, movestoshow=movestoshow, entriesperpage=entriesperpage,
                       showcoords=showcoords, showtransp=showtransp, showmatdiff=showmatdiff, showbestnumber=showbestnumber, san=san, piecesymbols=piecesymbols, wait=wait, delay=delay, idletime=idletime, mintime=mintime, sleepadj=sleepadj, volume=volume,
                       showgraph=showgraph, repmistake=repmistake, zenmode=zenmode, compseq=compseq,
                       cex=cex, cex.top=cex.top, cex.bot=cex.bot, cex.eval=cex.eval, cex.coords=cex.coords, cex.matdiff=cex.matdiff, cex.plots=cex.plots, cex.glyphs=cex.glyphs, cex.lichess=cex.lichess,
                       sfpath=sfpath, depth1=depth1, depth2=depth2, depth3=depth3, sflim=sflim, multipv1=multipv1, multipv2=multipv2, threads=threads, hash=hash, hintdepth=hintdepth, monthssfcache=monthssfcache, usesfcache=usesfcache,
                       difffun=difffun, difflen=difflen, diffmin=diffmin,
                       mar=mar, mar2=mar2,
                       lichessdb=lichessdb, speeds=speeds, ratings=ratings, liout=liout, lisort=lisort, barlen=barlen, invertbar=invertbar, token=token, uselicache=uselicache, showlibar=showlibar, monthslicache=monthslicache, minfreq=minfreq, minperc=minperc,
                       contanalysis=contanalysis, contliquery=contliquery,
                       pagesavesearch=pagesavesearch, pagebookmarks=pagebookmarks, pageseqdir=pageseqdir,
                       switch1=switch1, switch2=switch2)
      saveRDS(settings, file=file.path(configdir, "settings.rds"))
      cols <- sapply(cols.all, function(x) .get(x))
      saveRDS(cols, file=file.path(configdir, "colors.rds"))
   } else {
      if (file.exists(file.path(configdir, "settings.rds"))) {
         # apply settings, but only for those that are not set via play()
         settings <- readRDS(file.path(configdir, "settings.rds"))
         mc <- as.list(match.call())
         if (is.null(mc[["lang"]]))
            lang <- settings[["lang"]]
         assign("lang", lang, envir=.chesstrainer)
         cat(style_bold(.text("loadsettings")))
         cat(file.path(configdir, "settings.rds"), "\n")
         for (element in names(settings)) {
            if (is.null(mc[[element]])) {
               val <- settings[[element]]
               if (is.null(val))
                  val <- defaults[[element]] # but get default value in case the element is not yet part of the settings
               assign(element, val)
            }
         }
      }
      sfpath <- suppressWarnings(normalizePath(sfpath))
      settings <- list(lang=lang, player=player, seqdir=seqdir, seqdirpos=seqdirpos, startdelay=startdelay, welcome=welcome, advanced=advanced, flush=flush, selmode=selmode, timed=timed, timepermove=timepermove, searchshow=searchshow,
                       expval=expval, target=target, multiplier=multiplier, adjustwrong=adjustwrong, adjusthint=adjusthint, showeval=showeval, evalsteps=evalsteps, movestoshow=movestoshow, entriesperpage=entriesperpage,
                       showcoords=showcoords, showtransp=showtransp, showmatdiff=showmatdiff, showbestnumber=TRUE, san=san, piecesymbols=piecesymbols, wait=wait, delay=delay, idletime=idletime, mintime=mintime, sleepadj=sleepadj, volume=volume,
                       showgraph=showgraph, repmistake=repmistake, zenmode=zenmode, compseq=compseq,
                       cex=cex, cex.top=cex.top, cex.bot=cex.bot, cex.eval=cex.eval, cex.coords=cex.coords, cex.matdiff=cex.matdiff, cex.plots=cex.plots, cex.glyphs=cex.glyphs, cex.lichess=cex.lichess,
                       sfpath=sfpath, depth1=depth1, depth2=depth2, depth3=depth3, sflim=sflim, multipv1=multipv1, multipv2=multipv2, threads=threads, hash=hash, hintdepth=hintdepth, monthssfcache=monthssfcache, usesfcache=usesfcache,
                       difffun=difffun, difflen=difflen, diffmin=diffmin,
                       mar=mar, mar2=mar2,
                       lichessdb=lichessdb, speeds=speeds, ratings=ratings, liout=liout, lisort=lisort, barlen=barlen, invertbar=invertbar, token=token, uselicache=uselicache, showlibar=showlibar, monthslicache=monthslicache, minfreq=minfreq, minperc=minperc,
                       contanalysis=contanalysis, contliquery=contliquery,
                       pagesavesearch=pagesavesearch, pagebookmarks=pagebookmarks, pageseqdir=pageseqdir,
                       switch1=switch1, switch2=switch2, firstrun=settings$firstrun)
      saveRDS(settings, file=file.path(configdir, "settings.rds"))
      if (file.exists(file.path(configdir, "colors.rds"))) {
         cat(style_bold(.text("loadcolors")))
         cat(file.path(configdir, "colors.rds"), "\n")
         cols <- readRDS(file.path(configdir, "colors.rds"))
         for (j in 1:length(cols.all)) {
            assign(cols.all[j], cols[cols.all[j]], envir=.chesstrainer)
         }
      } else {
         cat(style_bold(.text("createcolors")))
         cat(file.path(configdir, "colors.rds"), "\n")
         cols <- sapply(cols.all, function(x) .get(x))
         saveRDS(cols, file=file.path(configdir, "colors.rds"))
      }
   }

   # set contliquery=FALSE if there is no saved token

   if (contliquery && (is.null(token) || token == "")) {
      contliquery <- FALSE
      settings$contliquery <- contliquery
      saveRDS(settings, file=file.path(configdir, "settings.rds"))
   }

   # set contliquery=FALSE when offline (but don't save settings)

   if (contliquery && !isonline)
      contliquery <- FALSE

   # copy shortcuts.txt file to config dir if it doesn't exist; then load it

   if (!file.exists(file.path(configdir, "shortcuts.txt"))) {
      cat(style_bold(.text("copyshortcuts")))
      cat(file.path(configdir, "shortcuts.txt"), "\n")
      file.copy(system.file("misc", "shortcuts.txt", package="chesstrainer"), configdir)
   } else {
      cat(style_bold(.text("loadshortcuts")))
      cat(file.path(configdir, "shortcuts.txt"), "\n")
   }

   shortcuts <- read.table(file.path(configdir, "shortcuts.txt"), header=FALSE, col.names=c("key", "purpose"), allowEscapes=TRUE)

   # make sure that switch1/switch2 only make use of bringToTop() under Windows when using RGui

   if (iswin && !isrgui && grepl(switch1, "bringToTop", fixed=TRUE))
      switch1 <- "invisible()"
   if (iswin && !isrgui && grepl(switch2, "bringToTop", fixed=TRUE))
      switch2 <- "invisible()"

   # parse switch1/switch2 text

   switch1 <- parse(text=switch1)
   switch2 <- parse(text=switch2)

   # assign variables to .chesstrainer environment as needed

   assign("lang", lang, envir=.chesstrainer)
   assign("mode", mode, envir=.chesstrainer)
   assign("cex", cex, envir=.chesstrainer)
   assign("cex.top", cex.top, envir=.chesstrainer)
   assign("cex.bot", cex.bot, envir=.chesstrainer)
   assign("cex.eval", cex.eval, envir=.chesstrainer)
   assign("cex.coords", cex.coords, envir=.chesstrainer)
   assign("cex.matdiff", cex.matdiff, envir=.chesstrainer)
   assign("cex.plots", cex.plots, envir=.chesstrainer)
   assign("cex.glyphs", cex.glyphs, envir=.chesstrainer)
   assign("cex.lichess", cex.lichess, envir=.chesstrainer)
   assign("volume", volume, envir=.chesstrainer)
   assign("mar", mar, envir=.chesstrainer)
   assign("mar2", mar2, envir=.chesstrainer)
   assign("showcoords", showcoords, envir=.chesstrainer)
   assign("showmatdiff", showmatdiff, envir=.chesstrainer)
   assign("showbestnumber", showbestnumber, envir=.chesstrainer)
   assign("san", san, envir=.chesstrainer)
   assign("piecesymbols", piecesymbols, envir=.chesstrainer)
   assign("timed", timed, envir=.chesstrainer)
   assign("zenmode", zenmode, envir=.chesstrainer)
   assign("verbose", verbose, envir=.chesstrainer)
   assign("inhibit", inhibit, envir=.chesstrainer)
   assign("flush", flush, envir=.chesstrainer)
   assign("raster", raster, envir=.chesstrainer)
   assign("sleepadj", sleepadj, envir=.chesstrainer)
   assign("switch1", switch1, envir=.chesstrainer)
   assign("switch2", switch2, envir=.chesstrainer)
   assign("usesfcache", usesfcache, envir=.chesstrainer)
   assign("uselicache", uselicache, envir=.chesstrainer)
   assign("liout", liout, envir=.chesstrainer)
   assign("showlibar", showlibar, envir=.chesstrainer)
   assign("lastapirequest", proc.time()[[3]], envir=.chesstrainer)
   assign("evalsteps", evalsteps, envir=.chesstrainer)
   assign("entriesperpage", entriesperpage, envir=.chesstrainer)
   assign("searchshow", searchshow, envir=.chesstrainer)
   assign("shortcuts", shortcuts, envir=.chesstrainer)
   assign("contliquery", contliquery, envir=.chesstrainer)

   # create cache directories

   cachedir <- tools::R_user_dir(package="chesstrainer", which="cache")

   if (!dir.exists(cachedir)) {
      cat(style_bold(.text("createcachedir")))
      cat(cachedir, "\n")
      success <- dir.create(cachedir, recursive=TRUE)
      if (!success)
         stop(.text("dircreateerror"), call.=FALSE)
   }

   if (!dir.exists(file.path(cachedir, "lichess")))
      dir.create(file.path(cachedir, "lichess"), recursive=TRUE)
   if (!dir.exists(file.path(cachedir, "masters")))
      dir.create(file.path(cachedir, "masters"), recursive=TRUE)
   if (!dir.exists(file.path(cachedir, "broadcasts")))
      dir.create(file.path(cachedir, "broadcasts"), recursive=TRUE)
   if (!dir.exists(file.path(cachedir, "stockfish")))
      dir.create(file.path(cachedir, "stockfish"), recursive=TRUE)

   assign("cachedir", cachedir, envir=.chesstrainer)

   # clean up the Lichess caches based on monthslicache and the Stockfish cache based on monthssfcache

   .cleancache(file.path(cachedir, "lichess"), monthslicache)
   .cleancache(file.path(cachedir, "masters"), monthslicache)
   .cleancache(file.path(cachedir, "broadcasts"), monthslicache)
   .cleancache(file.path(cachedir, "stockfish"), monthssfcache)

   # if seqdir is not an empty string, remove any directories from seqdir that do not exist

   if (!identical(seqdir, "")) {

      direxists <- dir.exists(seqdir)

      if (any(!direxists)) {
         seqdir <- seqdir[direxists]
         if (length(seqdir) == 0L)
            seqdir <- ""
         seqdirpos <- 1L
         settings$seqdir <- seqdir
         settings$seqdirpos <- seqdirpos
         saveRDS(settings, file=file.path(configdir, "settings.rds"))
      }

      if (seqdirpos < 1L || seqdirpos > length(seqdir)) {
         seqdirpos <- 1L
         settings$seqdirpos <- 1L
         saveRDS(settings, file=file.path(configdir, "settings.rds"))
      }

   }

   # if seqdir is an empty string, create the default sequence directory and (prompt to) copy the example sequences to the directory

   if (identical(seqdir, "")) {

      seqdir <- file.path(tools::R_user_dir(package="chesstrainer", which="data"), "sequences")
      seqdir <- normalizePath(seqdir, winslash="/", mustWork=FALSE)

      if (!dir.exists(seqdir)) {
         cat(style_bold(.text("createseqdir")))
         cat(seqdir, "\n")
         success <- dir.create(seqdir, recursive=TRUE)
         if (!success)
            stop(.text("dircreateerror"), call.=FALSE)
         copyseqs <- readline(prompt=style_bold(.text("copyseqs")))
         if (identical(copyseqs, "") || .confirm(copyseqs))
            file.copy(list.files(system.file("sequences", package="chesstrainer"), full.names=TRUE, pattern="\\.rds$"), seqdir)
      }
      seqdirpos <- 1L
      settings$seqdir <- seqdir
      settings$seqdirpos <- seqdirpos
      saveRDS(settings, file=file.path(configdir, "settings.rds"))

   }

   # create sessions directory if it doesn't already exist

   sessionsdir <- file.path(tools::R_user_dir(package="chesstrainer", which="data"), "sessions")
   sessionsdir <- normalizePath(sessionsdir, winslash="/", mustWork=FALSE)

   if (!dir.exists(sessionsdir)) {
      cat(style_bold(.text("createsessionsdir")))
      cat(sessionsdir, "\n")
      dir.create(sessionsdir, recursive=TRUE)
   }

   if (is.null(settings$firstrun)) {

      # on first run under Windows, set sleepadj to 0.3

      if (iswin) {
         if (is.null(sleepadj) || identical(sleepadj, 0)) {
            sleepadj <- 0.3
            settings$sleepadj <- sleepadj
            assign("sleepadj", sleepadj, envir=.chesstrainer)
         }
      }

      settings$firstrun <- FALSE
      saveRDS(settings, file=file.path(configdir, "settings.rds"))

   }

   # under Windows, set mpg123dir and sfdir to their defaults if the corresponding paths exist

   mpg123dir <- file.path(tools::R_user_dir(package="chesstrainer", which="data"), "mpg123")

   if (iswin && dir.exists(mpg123dir))
      Sys.setenv(PATH = paste(mpg123dir, Sys.getenv("PATH"), sep = ";"))

   sfdir <- file.path(tools::R_user_dir(package="chesstrainer", which="data"), "stockfish")

   if (iswin && dir.exists(sfdir)) {
      tmp <- list.files(file.path(sfdir), pattern=".exe$", full.names=TRUE)
      if (length(tmp) != 0) {
         sfpath <- tmp[1]
         sfpath <- normalizePath(sfpath)
         settings$sfpath <- sfpath
         saveRDS(settings, file=file.path(configdir, "settings.rds"))
      }
   }

   cat(style_bold(.text("useseqdir")))
   cat(seqdir[seqdirpos], "\n")

   # load selmode from .selmode file in sequence directory (if it exist; otherwise create it)

   selmode <- .loadselmode(seqdir, seqdirpos, selmode)

   # start Stockfish

   tmp <- .sf.start(sfpath=sfpath, threads=threads, hash=hash)
   sfproc <- tmp$sfproc
   sfrun  <- tmp$sfrun

   if (sfrun) {
      sfproc$write_input("uci\n")
      .sf.ready(sfproc)
   }

   # get starting position matrix 'pos'

   start.pos <- .get("pos")

   # some defaults

   runwelcome   <- TRUE
   selected     <- NULL
   seqno        <- 1L
   filename     <- ""
   lastseq      <- ""
   bestmove     <- list("")
   replast      <- FALSE
   nextseq      <- FALSE
   oldmode      <- ifelse(mode == "play", "add", mode)
   .difffun     <- eval(parse(text=paste0(".difffun", difffun)))
   updateall    <- FALSE
   savpos       <- NULL
   upsidedown   <- FALSE
   listseqs     <- FALSE
   isstart      <- TRUE
   searchterm   <- ""
   searchtermfull <- ""

   # for selmode 'random', need to initalize the state for the random number generator and store it

   if (!exists(".Random.seed", envir=.GlobalEnv, inherits=FALSE))
      runif(1)

   assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)

   # session variables

   session.seqsplayed <- 0L
   session.mean.scores <- list(NULL)
   session.length <- 1L
   session.date.start <- Sys.time()
   session.time.start <- proc.time()[[3]]

   # save par() if a device is already open

   if (dev.cur() != 1L) {
      opar <- par(no.readonly=TRUE)
      on.exit(par(opar), add=TRUE)
   }

   # read in the opening database

   openings <- read.delim(system.file("openings", "all.tsv", package="chesstrainer"))

   # create the getGraphicsEvent() functions

   mousedown <- function(buttons, x, y) {
      xuser <- grconvertX(x, from="ndc", to="user")
      yuser <- grconvertY(y, from="ndc", to="user")
      #cat("x =", xuser, " y =", yuser, "\n")
      if (xuser >= 0 && xuser <= 3 && yuser >= 0.40 && yuser <= 0.50)
         return(shortcuts$key[shortcuts$purpose=="switchmode"])
      if (mode == "add" && xuser >= 0 && xuser <= 2 && yuser >= 0.25 && yuser <= 0.35)
         return(shortcuts$key[shortcuts$purpose=="show"])
      if (mode == "add" && length(seqdir) > 1L && xuser >= 0 && xuser <= 3 && yuser >= -0.20 && yuser <= -0.10)
         return(shortcuts$key[shortcuts$purpose=="seqdirsettings"])
      if (mode == "test" && xuser >= 0 && xuser <= 3 && yuser >= 0.25 && yuser <= 0.35)
         return(shortcuts$key[shortcuts$purpose=="selmode"])
      if (mode == "test" && xuser >= 0 && xuser <= 3 && yuser >= -0.05 && yuser <= 0.05)
         return(shortcuts$key[shortcuts$purpose=="selplayer"])
      if (mode == "test" && xuser >= 9 && xuser <= 10 && yuser >= -0.05 && yuser <= 0.05)
         return(shortcuts$key[shortcuts$purpose=="setscore"])
      if (mode == "test" && xuser >= 9 && xuser <= 10 && yuser >= 0.40 && yuser <= 0.50)
         return(shortcuts$key[shortcuts$purpose=="progressgraph"])
      if (mode == "test" && xuser >= 9 && xuser <= 10 && yuser >= 0.10 && yuser <= 0.20)
         return(shortcuts$key[shortcuts$purpose=="difffun"])
      squares <- .calcsquare(x, y, plt)
      pos.x <- squares[1L]
      pos.y <- squares[2L]
      if (pos.x < 1 || pos.x > 8 || pos.y < 1 || pos.y > 8)
         return(NULL)
      click.num <<- ifelse(click.num == 0, 1, click.num)
      square.sel <- ifelse(flip, pos[9-pos.x,9-pos.y], pos[pos.x,pos.y]) # get the value of the clicked square
      piece.color <- tolower(substr(square.sel, 1L, 1L)) # get the color of the piece on the clicked square (either w, b, or "" if the clicked square is empty)
      empty.square <- piece.color == ""
      button <<- buttons[1]
      if (click.num == 1) {
         # if this is the first click
         click1.x <<- pos.x
         click1.y <<- pos.y
         click2.x <<- pos.x
         click2.y <<- pos.y
         if (identical(buttons[1], 0L)) { # if the click is made with the left mouse button
            if (givehint1) {
               .rmrect(hintx1, hinty1, flip=flip)
               givehint1 <<- FALSE
            }
            if (givehint2) {
               .rmrect(hintx2, hinty2, flip=flip)
               givehint2 <<- FALSE
            }
            if (!empty.square && piece.color == sidetoplay) { # then check that the square is not empty and has a piece of the correct color
               dev.hold()
               .addrect(pos.x, pos.y, col=.get("col.rect")) # if so, highlight the corresponding square (this is the starting square)
               .drawglyph(glyph)
               dev.flush()
               return(NULL) # note: if the mouse button is released right away, then mouseup() increases click.num to 2
            } else {
               # otherwise exit start over
               remove.annotations <<- TRUE
               return(0)
            }
         }
      } else {
         # if we are here, then (click1.x, click1.y) is the selected square, is not empty, and has a piece of the correct color
         click2.x <<- pos.x
         click2.y <<- pos.y
         if (identical(buttons[1], 0L)) {
            # if the second click was with the left mouse button
            if (empty.square || piece.color != sidetoplay) { # if the second clicked square is empty or has a piece of the opposite color
               .rmrect(click1.x, click1.y, flip=flip) # remove the highlight from the starting square
               .rmrect(click2.x, click2.y, flip=flip) # remove the highlight from the target square
               return(1) # exit and then try to move the selected piece to this square
            }
            if (isTRUE(click1.x == click2.x) && isTRUE(click1.y == click2.y)) { # if the second clicked square is the same as (click1.x, click1.y)
               return(NULL)
            }
            if (piece.color == sidetoplay) { # if another piece of the same color is clicked
               dev.hold()
               .rmrect(click1.x, click1.y, flip=flip) # remove the highlight from the original square
               .addrect(pos.x, pos.y, col=.get("col.rect")) # highlight the new square
               .drawglyph(glyph)
               dev.flush()
               click1.x <<- pos.x
               click1.y <<- pos.y
               new.piece <<- TRUE
               return(NULL)
            }
         } else {
            # if the second click was with the right mouse button (could either be the same as the starting square or a different one)
            .rmrect(click1.x, click1.y, flip=flip) # remove the highlight from the starting square
            .rmrect(click2.x, click2.y, flip=flip) # remove the highlight from the target square
            return(1) # exit and either draw/remove a circle or draw an arrow from the starting to the target square
         }
      }
   }

   mousemove <- function(buttons, x, y) {
      if (click.num == 0) # need this in case we start over but the mouse button is still pressed and dragged, so nothing happens
         return(NULL)
      squares <- .calcsquare(x, y, plt)
      pos.x <- squares[1L]
      pos.y <- squares[2L]
      if (pos.x < 1 || pos.x > 8 || pos.y < 1 || pos.y > 8)
         return(NULL)
      new.square <- isTRUE(pos.x != click2.x) || isTRUE(pos.y != click2.y)
      if (new.square) {
         switched.square <<- TRUE
         if (identical(buttons[1], 0L) || click.num == 2) {
            if (isTRUE(pos.x == click1.x) && isTRUE(pos.y == click1.y)) {
               ###.drawsquare(click2.x, click2.y, flip=flip, col=ifelse(.is.even(click2.x+click2.y), .get("col.square.d"), .get("col.square.l")))
               ###.drawpiece(click2.x, click2.y, pos[click2.x,click2.y])
               # if the new square is the starting square, remove the highlight from the previous square
               dev.hold()
               .rmrect(click2.x, click2.y, flip=flip)
               .drawglyph(glyph)
               dev.flush()
            } else {
               # if the new square is not the starting square, then highlight the new square and remove the highlight from the previous square but only if the previous square was not the starting square
               dev.hold()
               .addrect(pos.x, pos.y, col=.get("col.rect"))
               ###if (flip) {
               ###   .drawpiece(pos.x, pos.y, pos[9-click1.x,9-click1.y])
               ###} else {
               ###   .drawpiece(pos.x, pos.y, pos[click1.x,click1.y])
               ###}
               if (isTRUE(click1.x != click2.x) || isTRUE(click1.y != click2.y)) {
                  ###.drawsquare(click2.x, click2.y, flip=flip, col=ifelse(.is.even(click2.x+click2.y), .get("col.square.d"), .get("col.square.l")))
                  ###.drawpiece(click2.x, click2.y, pos[click2.x,click2.y])
                  .rmrect(click2.x, click2.y, flip=flip)
               }
               .drawglyph(glyph)
               dev.flush()
            }
         }
      }
      click2.x <<- pos.x
      click2.y <<- pos.y
      return(NULL)
   }

   mouseup <- function(buttons, x, y) {
      if (click.num == 0) # need this in case we start over but the mouse button is still pressed and then released, so nothing happens
         return(NULL)
      buttons <- button
      #button <<- buttons # under Windows, the mouseup handler does *not* return the button
      if (click.num == 1) {
         if (isTRUE(click1.x != click2.x) || isTRUE(click1.y != click2.y)) {
            # if we are here, then a starting square was clicked, the button was held, the mouse was moved to another square, and the button was released
            if (identical(buttons, 0L)) { # if the dragging was done with the left mouse button
               .rmrect(click1.x, click1.y, flip=flip) # remove the highlight from the starting square
               .rmrect(click2.x, click2.y, flip=flip) # remove the highlight from the target square
            }
            return(1) # exit and try to make the corresponding move or draw the corresponding arrow; this also covers dragging a piece over another piece of the same color (an illegal move)
         } else {
            if (switched.square) {
               # if we are here, then a starting square was clicked, the button was held, the mouse moved to another square and then back to the starting square, and the button was released
               .rmrect(click1.x, click1.y, flip=flip) # remove the highlight from the starting square
               return(0) # exit and start over
            } else {
               # if we are here, then a starting square was clicked and the mouse button was released on the same square without moving the mouse in-between to a different square;
               if (identical(buttons, 0L)) {
                  click.num <<- 2
                  return(NULL)
               } else {
                  return(1) # if the square was clicked with the right mouse button, then exit and draw a circle on the square or remove it if there already is a circle
               }
            }
         }
      } else {
         if (isTRUE(click1.x == click2.x) && isTRUE(click1.y == click2.y)) {
            if (new.piece) {
               # here another piece of the same color was clicked
               new.piece <<- FALSE
               return(NULL)
            } else {
               # if we are here, then the second click was on the same square as the starting square with the left mouse button
               # (cannot have been with the right mouse button, since then we would have already exited via mousedown())
               .rmrect(click1.x, click1.y, flip=flip) # remove the highlight from the starting square
               return(0) # exit and start over
            }
         } else {
            # if we are here, then the second left mouse button *release* was on a different square than the starting square
            # (if the second *clicked* square is empty or has a piece of the opposite color, then we already exited via mousedown())
            square.sel <- ifelse(flip, pos[9-click2.x,9-click2.y], pos[click2.x,click2.y]) # get the value of the square on which the mouse button was released
            piece.color <- tolower(substr(square.sel, 1L, 1L)) # get the color of the piece on this square (either w, b, or "")
            empty.square <- piece.color == ""
            .rmrect(click1.x, click1.y, flip=flip)
            .rmrect(click2.x, click2.y, flip=flip)
            if (empty.square || piece.color != sidetoplay) {
               return(1) # exit and then try to move the selected piece to this square
            } else {
               # here the piece is dragged onto another piece of the same color
               return(0) # exit and start over
            }
         }
      }
   }

   # define keys

   keys <- c(shortcuts$key[shortcuts$purpose=="quit"], # q and ctrl-q to quit
             shortcuts$key[shortcuts$purpose=="escape"], # escape to update the board
             shortcuts$key[shortcuts$purpose=="switchmode"], shortcuts$key[shortcuts$purpose=="selmode"], shortcuts$key[shortcuts$purpose=="difffun"], # space, m, d
             shortcuts$key[shortcuts$purpose=="playmode"], # \
             shortcuts$key[shortcuts$purpose=="next"], shortcuts$key[shortcuts$purpose=="next1"], shortcuts$key[shortcuts$purpose=="nextres"], # n, ctrl-n, N
             shortcuts$key[shortcuts$purpose=="selplayer"], shortcuts$key[shortcuts$purpose=="rmplayer"], # p, "ctrl-r",
             shortcuts$key[shortcuts$purpose=="openfenli"], # o
             shortcuts$key[shortcuts$purpose=="progressgraph"], shortcuts$key[shortcuts$purpose=="evalgraph"], # g
             shortcuts$key[shortcuts$purpose=="givehint"], shortcuts$key[shortcuts$purpose=="bestmovefast"], shortcuts$key[shortcuts$purpose=="bestmovedeep"], shortcuts$key[shortcuts$purpose=="bestmoveli"], # h, H, L
             shortcuts$key[shortcuts$purpose=="contanalysis"], shortcuts$key[shortcuts$purpose=="liquery"], shortcuts$key[shortcuts$purpose=="contliquery"], # y, i, Y
             shortcuts$key[shortcuts$purpose=="usesfcache"], shortcuts$key[shortcuts$purpose=="uselicache"], # ctrl-h, ctrl-i
             shortcuts$key[shortcuts$purpose=="takebackscoreincr"], # t
             shortcuts$key[shortcuts$purpose=="jumptobegin"], # 1, up arrow
             shortcuts$key[shortcuts$purpose=="takebackmove"], shortcuts$key[shortcuts$purpose=="gobackmove"], # t, left arrow
             shortcuts$key[shortcuts$purpose=="nextmove"], # right arrow
             shortcuts$key[shortcuts$purpose=="jumptoend"], shortcuts$key[shortcuts$purpose=="jumpto14"], shortcuts$key[shortcuts$purpose=="jumpto24"], shortcuts$key[shortcuts$purpose=="jumpto34"], # down arrow, 2, 3, 4, 5
             shortcuts$key[shortcuts$purpose=="makestartpos"], shortcuts$key[shortcuts$purpose=="storeasmainvar"], shortcuts$key[shortcuts$purpose=="jumptomainvar"], # 0, 9
             shortcuts$key[shortcuts$purpose=="recalcevals"], shortcuts$key[shortcuts$purpose=="recalcallevals"], # u, U
             shortcuts$key[shortcuts$purpose=="upsidedown"], # ctrl-u
             shortcuts$key[shortcuts$purpose=="jumptoseqno"], # j
             shortcuts$key[shortcuts$purpose=="importpgn"], # P
             shortcuts$key[shortcuts$purpose=="replast"], # r
             shortcuts$key[shortcuts$purpose=="setscore"], # %
             shortcuts$key[shortcuts$purpose=="triggermistake"], # M
             shortcuts$key[shortcuts$purpose=="endseqnext"], # B
             shortcuts$key[shortcuts$purpose=="addnewseq"], shortcuts$key[shortcuts$purpose=="addnewseqatpos"], # a, A
             shortcuts$key[shortcuts$purpose=="flip"], # f
             shortcuts$key[shortcuts$purpose=="show"], shortcuts$key[shortcuts$purpose=="showcomp"], # z, Z
             shortcuts$key[shortcuts$purpose=="comment"], # c
             shortcuts$key[shortcuts$purpose=="glyph!"], shortcuts$key[shortcuts$purpose=="glyph@"], shortcuts$key[shortcuts$purpose=="glyph#"], shortcuts$key[shortcuts$purpose=="glyph$"], # ! @ # $
             shortcuts$key[shortcuts$purpose=="editcomments"], shortcuts$key[shortcuts$purpose=="editmoves"], shortcuts$key[shortcuts$purpose=="editendmoves"], # e, E, ctrl-e
             shortcuts$key[shortcuts$purpose=="addendmove"], shortcuts$key[shortcuts$purpose=="testend"], # ctrl-a, ctrl-t
             shortcuts$key[shortcuts$purpose=="saveseq"], # s
             shortcuts$key[shortcuts$purpose=="boardeditor"], # b
             shortcuts$key[shortcuts$purpose=="expval"], # ^, 6
             shortcuts$key[shortcuts$purpose=="wait"], # W
             shortcuts$key[shortcuts$purpose=="delay-"], shortcuts$key[shortcuts$purpose=="delay+"], # - =
             shortcuts$key[shortcuts$purpose=="volume-"], shortcuts$key[shortcuts$purpose=="volume+"], # _ +
             shortcuts$key[shortcuts$purpose=="margin-"], shortcuts$key[shortcuts$purpose=="margin+"], # ctrl--, ctrl-=
             shortcuts$key[shortcuts$purpose=="language"], # ctrl-l
             shortcuts$key[shortcuts$purpose=="verbose"], # ctrl-v
             shortcuts$key[shortcuts$purpose=="showsfbar"], shortcuts$key[shortcuts$purpose=="showlibar"], # v, V
             shortcuts$key[shortcuts$purpose=="flush"], # F
             shortcuts$key[shortcuts$purpose=="listseqs"], # l
             shortcuts$key[shortcuts$purpose=="addbookmark"], shortcuts$key[shortcuts$purpose=="bookmarks"], # <, >
             shortcuts$key[shortcuts$purpose=="copyfen"], shortcuts$key[shortcuts$purpose=="copyseqname"], shortcuts$key[shortcuts$purpose=="delseq"], # ctrl-f, ctrl-c, ctrl-d
             shortcuts$key[shortcuts$purpose=="saveselsearch"], # ,
             shortcuts$key[shortcuts$purpose=="searchseqs"], shortcuts$key[shortcuts$purpose=="selectlast"], shortcuts$key[shortcuts$purpose=="searchseqsshow"], # / . |
             shortcuts$key[shortcuts$purpose=="selectall"], # * 8
             shortcuts$key[shortcuts$purpose=="findmoves"], shortcuts$key[shortcuts$purpose=="findpos"], shortcuts$key[shortcuts$purpose=="findposshow"], shortcuts$key[shortcuts$purpose=="findposfreq"], shortcuts$key[shortcuts$purpose=="findend"], shortcuts$key[shortcuts$purpose=="findpiecepos"], # ? ' ] [ ; :
             shortcuts$key[shortcuts$purpose=="showhelp"], shortcuts$key[shortcuts$purpose=="leaderboard"], shortcuts$key[shortcuts$purpose=="showsettings"], # F1, F2, F3
             shortcuts$key[shortcuts$purpose=="vizsettings"], shortcuts$key[shortcuts$purpose=="mainsettings"], shortcuts$key[shortcuts$purpose=="miscsettings"], # F4, F5, F6
             shortcuts$key[shortcuts$purpose=="sfsettings"], shortcuts$key[shortcuts$purpose=="lisettings"], shortcuts$key[shortcuts$purpose=="seqdirsettings"], # F7, F8, F9
             shortcuts$key[shortcuts$purpose=="distributions"], shortcuts$key[shortcuts$purpose=="sessioninfo"], shortcuts$key[shortcuts$purpose=="historygraph"], # F10 (or ctrl-1), F11 (or ctrl-2), F12 (or ctrl-3)
             shortcuts$key[shortcuts$purpose=="advanced"], # ctrl-9
             shortcuts$key[shortcuts$purpose=="printmoves"], shortcuts$key[shortcuts$purpose=="printpos"], shortcuts$key[shortcuts$purpose=="printsub"], # ctrl-[, ctrl-], ctrl-\
             shortcuts$key[shortcuts$purpose=="edithistory"], # ctrl-0
             shortcuts$key[shortcuts$purpose=="chkmovesalltsv"], shortcuts$key[shortcuts$purpose=="genseqs"] # ctrl-o, ctrl-g
             )

   keys <- unique(keys)

   run.all <- TRUE

   while (run.all) {

      ###### [a] ######

      pos <- start.pos

      # some defaults for a particular round / sequence

      i          <- 1L # move counter
      seqname    <- ""
      seqnum     <- NA_integer_
      score      <- 100
      rounds     <- 0L
      age        <- NA
      difficulty <- NA
      totalmoves <- 0
      show       <- TRUE
      showcomp   <- TRUE
      comment    <- ""
      evalval    <- NA_real_
      starteval  <- 0.2
      if (!(mode == "play" && contliquery)) {
         flip <- FALSE
         sidetoplay <- "w"
      } else {
         # when in play (Lichess) mode, stick to prior flip setting when starting a new round and set sidetoplay correctly
         sidetoplay <- sidetoplaystart
      }
      unflip        <- FALSE
      scoreadd      <- 0
      sideindicator <- NA
      opening       <- ""
      givehint1     <- FALSE
      givehint2     <- FALSE
      mistake       <- FALSE
      timetotal     <- 0
      movesplayed   <- 0
      movestoplay   <- 1
      drawcircles   <- TRUE
      drawarrows    <- TRUE
      showstartcom  <- TRUE
      showpgntags   <- TRUE
      matetype      <- "none"
      threefold     <- FALSE
      fifty         <- FALSE
      savgame       <- NULL
      transposi     <- 10000L
      issavedsearch <- FALSE
      assign("lasteval", NULL, envir=.chesstrainer)
      assign("checkpos", c(NA,NA), envir=.chesstrainer)
      assign("mattdiff", 0, envir=.chesstrainer)
      assign("x2y2", c(NA,NA), envir=.chesstrainer)
      assign("depth", NULL, envir=.chesstrainer)
      assign("iscloud", FALSE, envir=.chesstrainer)
      assign("texttop", "", envir=.chesstrainer)

      circles <- matrix(nrow=0, ncol=2) # to store circles
      arrows  <- matrix(nrow=0, ncol=4) # to store arrows
      harrows <- matrix(nrow=0, ncol=4) # to store hint arrows
      glyph   <- ""                     # to store glyphs
      evalvals <- NULL

      # start new game for Stockfish

      .sf.newgame(sfproc, sfrun)

      # select a player if no player is currently selected

      if (player == "") {
         player <- .selectplayerconsole(player, seqdir[seqdirpos], mustselect=TRUE)
         settings$player <- player
         saveRDS(settings, file=file.path(configdir, "settings.rds"))
      }

      # load all sequences into 'dat.all'

      files.all <- list.files(seqdir[seqdirpos], pattern="\\.rds$")
      dat.all <- lapply(file.path(seqdir[seqdirpos], files.all), readRDS)

      # run integrity check on sequences (check that sub$moves has all columns and add SAN column to any sequences that are missing this)

      .checkseqs(dat.all, seqdir[seqdirpos], files.all)

      # copy of dat.all with short FENs

      dat.all.short <- lapply(dat.all, function(x) list(moves       = x$moves[1:4],
                                                        endmoves    = x$endmoves[1:4],
                                                        flip        = x$flip,
                                                        fen         = x$moves$fen,
                                                        fenshort    = if (nrow(x$moves) == 0L) character(0) else sapply(c(x$startfen, x$moves$fen), .fenpart, USE.NAMES=FALSE),
                                                        fenshortall = if (nrow(x$moves) == 0L) character(0) else sapply(c(x$startfen, x$moves$fen, x$endmoves$fen), .fenpart, USE.NAMES=FALSE),
                                                        fenshortend = if (nrow(x$moves) == 0L || is.null(x$endmoves)) character(0) else sapply(x$endmoves$fen, .fenpart, USE.NAMES=FALSE),
                                                        move        = x$moves$move,
                                                        san         = x$moves$san,
                                                        moveall     = if (is.null(x$endmoves)) x$moves$move else c(x$moves$move[-length(x$moves$move)], .collapse(x$endmoves$move)),
                                                        sanall      = if (is.null(x$endmoves)) x$moves$san else c(x$moves$san[-length(x$moves$san)], .collapse(x$endmoves$san)),
                                                        pos         = x$pos))

      k.all <- length(files.all)

      if (mode == "test" && k.all == 0L) {
         cat(.text("zeroseqsfound"))
         mode <- oldmode <- "add"
         assign("mode", mode, envir=.chesstrainer)
      }

      scores.all <- lapply(dat.all, function(x) .last(x$player[[player]]$score))
      scores.all[is.na(scores.all) | .is.null(scores.all)] <- 100
      scores.all <- unlist(scores.all)
      rounds.all <- lapply(dat.all, function(x) .last(x$player[[player]]$round))
      rounds.all[is.na(rounds.all) | .is.null(rounds.all)] <- 0L
      rounds.all <- unlist(rounds.all)
      date.all <- lapply(dat.all, function(x) .last(x$player[[player]]$date))
      date.all[is.na(date.all) | .is.null(date.all)] <- NA_real_
      date.all <- unlist(date.all)
      age.all <- as.numeric(Sys.time() - as.POSIXct(date.all), units="days")
      difficulty.all <- lapply(dat.all, function(x) .difffun(x$player[[player]]$score, difflen, diffmin, adjusthint, multiplier))
      difficulty.all[is.na(difficulty.all) | .is.null(difficulty.all)] <- NA_real_
      difficulty.all <- unlist(difficulty.all)

      # apply selection to sequences

      if (is.null(selected)) {
        files <- files.all
        dat <- dat.all
      } else {
        files <- files.all[files.all %in% selected]
        dat <- dat.all[files.all %in% selected]
      }

      k <- length(files)

      # if a single sequence is selected and it is deleted, then k will be 0;
      # in this case select all sequences and start over (but only if there is
      # at least one sequence, as otherwise this goes into an infinite loop)

      if (k.all > 0L && k == 0L) {
         cat(.text("zeroseqsfound"))
         cat(.text("allseqselected"))
         selected <- NULL
         next
      }

      # if all selected sequences have no moves, then select all sequences and start over

      if (k.all > 0L && all(sapply(dat, function(x) nrow(x$moves) == 0L && is.null(x$testend)))) {
         cat(.text("seqsnomoves"))
         cat(.text("allseqselected"))
         selected <- NULL
         next
      }

      scores.selected <- lapply(dat, function(x) .last(x$player[[player]]$score))
      scores.selected[is.na(scores.selected) | .is.null(scores.selected)] <- 100
      scores.selected <- unlist(scores.selected)
      rounds.selected <- lapply(dat, function(x) .last(x$player[[player]]$round))
      rounds.selected[is.na(rounds.selected) | .is.null(rounds.selected)] <- 0L
      rounds.selected <- unlist(rounds.selected)
      date.selected <- lapply(dat, function(x) .last(x$player[[player]]$date))
      date.selected[is.na(date.selected) | .is.null(date.selected)] <- NA_real_
      date.selected <- unlist(date.selected)
      age.selected <- as.numeric(Sys.time() - as.POSIXct(date.selected), units="days")
      difficulty.selected <- lapply(dat, function(x) .difffun(x$player[[player]]$score, difflen, diffmin, adjusthint, multiplier))
      difficulty.selected[is.na(difficulty.selected) | .is.null(difficulty.selected)] <- NA_real_
      difficulty.selected <- unlist(difficulty.selected)
      length.selected <- sapply(dat, function(x) sum(!x$moves$show))
      moves.selected <- sapply(dat, function(x) paste0(x$moves$move, collapse=", "))
      moves.selected <- gsub("[NBRKQ+#%=]", "", moves.selected)
      moves.selected <- gsub("x", "-", moves.selected)
      flip.selected <- sapply(dat, function(x) x$flip)
      moves.selected <- paste0(ifelse(flip.selected, "2 ", "1 "), moves.selected) # to also sort below by whether one plays with white/black

      if (selmode == "score_random") {
         probvals.selected <- scores.selected^expval
         if (any(is.infinite(probvals.selected))) {
            probvals.selected <- rep(0, k)
            probvals.selected[which(is.infinite(probvals.selected))[1]] <- 100
         } else {
            probvals.selected <- 100 * probvals.selected / sum(probvals.selected)
         }
      }

      if (selmode == "score_highest") {
         probvals.selected <- rep(0, k)
         probvals.selected[which(scores.selected == max(scores.selected))[1]] <- 100
      }

      if (selmode == "rounds_random") {
         probvals.selected <- (max(rounds.selected) + 1 - rounds.selected) / (max(rounds.selected) + 1)
         probvals.selected <- probvals.selected^expval
         if (any(is.infinite(probvals.selected))) {
            probvals.selected <- rep(0, k)
            probvals.selected[which(is.infinite(probvals.selected))[1]] <- 100
         } else {
            probvals.selected <- 100 * probvals.selected / sum(probvals.selected)
         }
      }

      if (selmode == "rounds_lowest") {
         probvals.selected <- rep(0, k)
         probvals.selected[which(rounds.selected == min(rounds.selected))[1]] <- 100
      }

      if (selmode == "age_random") {
         probvals.selected <- age.selected / max(age.selected, na.rm=TRUE)
         probvals.selected[is.na(probvals.selected)] <- 1 # if NA, set prob to 1
         probvals.selected <- probvals.selected^expval
         if (any(is.infinite(probvals.selected))) {
            probvals.selected <- rep(0, k)
            probvals.selected[which(is.infinite(probvals.selected))[1]] <- 100
         } else {
            probvals.selected <- 100 * probvals.selected / sum(probvals.selected)
         }
      }

      if (selmode == "age_oldest") {
         probvals.selected <- rep(0, k)
         if (anyNA(age.selected)) {
            probvals.selected[which(is.na(age.selected))[1]] <- 100
         } else {
            probvals.selected[which(age.selected == max(age.selected))[1]] <- 100
         }
      }

      if (selmode == "diff_random") {
         probvals.selected <- difficulty.selected / max(difficulty.selected, na.rm=TRUE)
         probvals.selected[is.na(probvals.selected)] <- 0 # if NA, set prob to 0
         probvals.selected <- probvals.selected^expval
         if (any(is.infinite(probvals.selected))) {
            probvals.selected <- rep(0, k)
            probvals.selected[which(is.infinite(probvals.selected))[1]] <- 100
         } else {
            probvals.selected <- 100 * probvals.selected / sum(probvals.selected)
         }
      }

      if (selmode == "diff_highest") {
         tmp <- difficulty.selected
         tmp[is.na(tmp)] <- 0
         probvals.selected <- rep(0, k)
         probvals.selected[which(tmp == max(tmp))[1]] <- 100
      }

      if (selmode %in% c("sequential","sequential_len","sequential_mov","sequential_ran") && k >= 1L && !replast) {
         probvals.selected <- rep(0, k)
         if (selmode == "sequential")
            probvals.selected[seqno] <- 100
         if (selmode == "sequential_len")
            probvals.selected[order(length.selected)[seqno]] <- 100
         if (selmode == "sequential_mov")
            probvals.selected[order(moves.selected)[seqno]] <- 100
         if (selmode == "sequential_ran")
            probvals.selected[.sample(k)[seqno]] <- 100
      }

      if (mode %in% c("add","play")) {

         # set up the data frame for a new sequence

         sub <- list(flip = flip, moves = data.frame(x1=numeric(), y1=numeric(), x2=numeric(), y2=numeric(), show=logical(), move=character(), san=character(), eval=numeric(),
                                                     comment=character(), circles=character(), arrows=character(), glyph=character(), nextseq=character(), fen=character()))

         if (mode == "play" && contliquery && !is.null(savpos)) {
            pos <- savpos
            sub$pos <- pos
         }

      }

      if (mode == "test") {

         # select a sequence

         if ((replast || nextseq) && filename != "") {

            sel <- grep(filename, files)

            if (replast)
               replast <- FALSE
            if (nextseq)
               nextseq <- FALSE

         } else {

            if (all(is.na(probvals.selected))) {
               sel <- sample(k, 1L)
            } else {
               sel <- sample(seq_len(k), 1L, prob=probvals.selected)
            }

         }

         if (is.null(sel) || is.na(sel) || length(sel) == 0L || sel == 0) # just in case
            sel <- 1

         sub <- dat[[sel]]
         seqname <- files[sel]
         seqnum  <- which(seqname == files.all)
         filename <- sub("\\.rds$", "", seqname)

         score <- .last(sub$player[[player]]$score)
         if (is.null(score) || is.na(score))
            score <- 100

         rounds <- .last(sub$player[[player]]$round)
         if (is.null(rounds) || is.na(rounds))
            rounds <- 0L

         age <- .last(sub$player[[player]]$date)
         if (is.null(age))
            age <- NA
         age <- as.numeric(Sys.time() - as.POSIXct(age), units="days")

         difficulty <- .difffun(sub$player[[player]]$score, difflen, diffmin, adjusthint, multiplier)
         if (is.null(difficulty) || is.na(difficulty))
            difficulty <- NA

         totalmoves <- nrow(sub$moves)
         flip <- sub$flip

         if (!is.null(sub$pos)) {

            # if the sequence doesn't start at the initial position, get the position

            pos <- sub$pos

            # determine sidetoplay based on the first piece moved

            if (nrow(sub$moves) > 0L) {
               if (flip) {
                  piece <- pos[9-sub$moves$x1[1], 9-sub$moves$y1[1]]
               } else {
                  piece <- pos[sub$moves$x1[1], sub$moves$y1[1]]
               }
               sidetoplay <- ifelse(startsWith(piece, "W"), "w", "b")
            }

         }

         # compute number of moves to be made by the player (needed for the timed mode)

         movestoplay <- sum(!sub$moves$show)

      }

      fen <- .genfen(pos, flip, sidetoplay, sidetoplay, i)
      res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
      evalval  <- res.sf$eval[1:multipv1]
      bestmove <- res.sf$bestmove[1:multipv1]
      #bestmove[.is.null(bestmove)] <- ""
      matetype <- res.sf$matetype
      sfproc   <- res.sf$sfproc
      sfrun    <- res.sf$sfrun
      if (.is.start.pos(pos)) {
         starteval <- 0.2
      } else {
         starteval <- evalval[1]
      }

      .touchsfcachefile(fen)
      .touchlicachefile(fen, lichessdb, speeds, ratings)

      if (!is.null(sub$pos)) {
         if (is.null(attr(pos,"starteval"))) {
            if (!is.na(starteval))
               attr(sub$pos, "starteval") <- starteval
         } else {
            starteval <- attr(sub$pos, "starteval")
         }
      }

      sidetoplaystart <- sidetoplay

      # in test mode, if upsidedown is TRUE, then automatically flip the board

      if (mode == "test" && upsidedown) {
         flip <- !flip
         list2env(.doflip(sub, pos, flip), envir=environment())
         unflip <- TRUE
      }

      # when starting up, set up the plotting device

      if (isstart) {
         dev.new(bg=.get("col.bg"), canvas=.get("col.bg"), cex=cex, title="Chesstrainer")
         if (.get("inhibit")) {
            Sys.sleep(0.2)
            dev.control(displaylist="inhibit")
         }
         Sys.sleep(startdelay)
      }

      isstart <- FALSE

      # draw the board and the text at the bottom

      dev.hold()
      .drawboard(pos, flip=flip)
      .drawcheck(pos, flip=flip)
      .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
      .drawevalbar(starteval, i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
      dev.flush()

      # check for getGraphicsEvent() capabilities of the current plotting device

      if (any(!is.element(c("MouseDown", "MouseMove", "MouseUp", "Keybd"), dev.capabilities()$events))) {
         dev.off()
         stop(.text("testdevice"), call.=FALSE)
      }

      # open Lichess window if liout is 2 and it is not already open

      if (liout == 2 && length(dev.list()) == 1L) {
         .drawliwin()
         dev.set(which=2L)
         eval(expr=switch2)
      }

      .clearliwin(dev.after=2L)

      if (listseqs) {
         .listseqs(mode, k, files, files.all, selected, scores.selected, age.selected, rounds.selected, difficulty.selected, probvals.selected, seqname)
         listseqs <- FALSE
      }

      # show welcome screen (only once per session and only if welcome is TRUE)

      if (welcome && runwelcome) {
         oldlang <- lang
         welcome <- .showwelcome()
         lang <- .get("lang")
         if (oldlang != lang) {
            settings$lang <- lang # in case lang was switched in welcome screen
            saveRDS(settings, file=file.path(configdir, "settings.rds"))
            .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
         }
         dev.hold()
         .redrawpos(pos, flip=flip)
         dev.flush()
         if (!welcome) {
            settings$welcome <- FALSE
            saveRDS(settings, file=file.path(configdir, "settings.rds"))
         }
         runwelcome <- FALSE
      }

      run.rnd <- TRUE

      while (run.rnd) {

         .newround <- function(seqno1=FALSE) { # calling this below jumps back to [a]
            bestmove <<- list("")
            run.rnd <<- FALSE
            input <<- FALSE
            if (seqno1) {
               seqno <<- 1L
               lastseq <<- ""
               replast <<- FALSE
               nextseq <<- FALSE
            }
            return()
         }

         ###### [b] ######

         if (mode == "test" && i <= max(1L,nrow(sub$moves)) && !updateall) { # need the max() for sequences that are just a start comment

            # show the start comment if there is one at move 1 (and showstartcom is TRUE)

            if (i == 1L && showstartcom && !is.null(sub$commentstart)) {
               .startcomment(sub$commentstart) # waits for click
               dev.hold()
               .redrawpos(pos, flip=flip)
               #.redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
               dev.flush()
               .drawevalbar(starteval, i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
            }

            if (nrow(sub$moves) == 0L && !is.null(sub$commendstart)) { # for sequences that are just a start comment
               .texttop("")
               run.rnd <- FALSE
               seqno <- ifelse(seqno == k, 1L, seqno + 1L)
               next
            }

            if (i == 1L && showpgntags && !is.null(sub$tags)) { # show PGN tags
               pgntags <- character(0)
               tag.white <- sub$tags$value[sub$tags$tag == "White"]
               tag.black <- sub$tags$value[sub$tags$tag == "Black"]
               if (length(tag.white) != 0L && length(tag.black) != 0L) {
                  if (grepl(",", tag.white, fixed=TRUE)) {
                     tag.white <- strsplit(tag.white, ",", fixed=TRUE)[[1]]
                     tag.white <- trimws(tag.white)
                     tag.white <- paste(tag.white[2], tag.white[1])
                  }
                  if (grepl(",", tag.black, fixed=TRUE)) {
                     tag.black <- strsplit(tag.black, ",", fixed=TRUE)[[1]]
                     tag.black <- trimws(tag.black)
                     tag.black <- paste(tag.black[2], tag.black[1])
                  }
                  pgntags <- paste0(tag.white, " \U00002013 ", tag.black)
               }
               tag.event <- sub$tags$value[sub$tags$tag == "Event"]
               tag.site <- sub$tags$value[sub$tags$tag == "Site"]
               tag.date <- sub$tags$value[sub$tags$tag == "Date"]
               if (length(tag.date) != 0L) {
                  if (tag.date == "??") {
                     tag.date <- character(0)
                  } else {
                     tag.date <- try(as.Date(tag.date, tryFormats=c("%Y.%m.%d", "%Y-%m-%d", "%Y/%m/%d", "%Y")))
                     if (inherits(tag.date, "try-error")) {
                        tag.date <- character(0)
                     } else {
                        tag.date <- format(tag.date, "%Y")
                     }
                  }
               }
               if (length(tag.event) != 0L || length(tag.site) != 0L || length(tag.date) != 0L) {
                  pgntags <- paste0(pgntags, "\n(")
                  if (length(tag.event) != 0L) {
                     pgntags <- paste0(pgntags, tag.event)
                     if (length(tag.site) != 0L || length(tag.date) != 0L)
                        pgntags <- paste0(pgntags, ", ")
                  }
                  if (length(tag.site) != 0L) {
                     tag.site <- strsplit(tag.site, ",", fixed=TRUE)[[1]][1]
                     pgntags <- paste0(pgntags, tag.site)
                     if (length(tag.date) != 0L)
                        pgntags <- paste0(pgntags, ", ")
                  }
                  if (length(tag.date) != 0L)
                     pgntags <- paste0(pgntags, tag.date)
                  pgntags <- paste0(pgntags, ")")
               }
               tag.comment <- sub$tags$value[sub$tags$tag == "Comment"]
               if (length(tag.comment) != 0L)
                  pgntags <- paste0(pgntags, "\n", tag.comment)
               .texttop(pgntags)
               if (sub$moves$show[i])
                  .waitforclick()
            }

            if (!identical(sub$moves$comment[i], "")) {
               .texttop(sub$moves$comment[i])
               if (isTRUE(show[i+1L]))
                  Sys.sleep(delay)
            }

            if (drawcircles) {
               circles <- .parseannot(sub$moves$circles[i], cols=2)
               .drawcircles(circles)
            }

            if (drawarrows) {
               arrows <- .parseannot(sub$moves$arrows[i], cols=4)
               .drawarrows(arrows)
            }

            # play shown moves

            while (isTRUE(sub$moves$show[i])) {
               if (nrow(circles) >= 1L || nrow(arrows) >= 1L) {
                  .waitforclick()
               } else {
                  Sys.sleep(delay)
               }
               .rmannot(pos, circles=circles, arrows=arrows, glyph=glyph, flip=flip)
               pos <- .updateboard(pos, move=sub$moves[i,1:6], flip=flip, autoprom=TRUE)
               .drawevalbar(sub$moves$eval[i], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               i <- i + 1L
               sidetoplay <- ifelse(sidetoplay == "w", "b", "w")
               if (identical(sub$moves$comment[i], "") && !identical(sub$moves$comment[i-1L], "")) {
                  .texttop(sub$moves$comment[i-1L])
               } else {
                  .texttop(sub$moves$comment[i])
               }
               .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
               glyph <- sub$moves$glyph[i-1L]
               .drawglyph(glyph)
               if (.isglyph(glyph) && isTRUE(sub$moves$show[i]))
                  Sys.sleep(delay)
               circles <- .parseannot(sub$moves$circles[i], cols=2)
               arrows  <- .parseannot(sub$moves$arrows[i], cols=4)
               if (nrow(circles) >= 1L || nrow(arrows) >= 1L)
                  .drawannot(circles=circles, arrows=arrows)
               opening <- .findopening(sub$moves[seq_len(i-1L),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening=opening, openings=openings, posnull=is.null(sub$pos))
               fen <- .genfen(pos, flip, sidetoplay, sidetoplay, i)
               .touchsfcachefile(fen)
               .touchlicachefile(fen, lichessdb, speeds, ratings)
            }

            if (iswin)
               Sys.sleep(delay/2)

            show <- FALSE
            #.textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)

         }

         if (mode == "test" && timed) {
            .drawtimer(movestoplay, movesplayed, timetotal, timepermove)
         } else {
            sideindicator <- .drawsideindicator(sidetoplay, flip=flip, clear=!identical(sideindicator, sidetoplay))
         }

         if (mode %in% c("add","analysis") && contanalysis && drawarrows && identical(matetype, "none")) {
            tmp <- .showbestmove(pos, flip, sidetoplay, sidetoplaystart, i, circles, arrows, harrows, glyph, bestmove, evalval, hintdepth, sfproc, sfrun, depth1, multipv1)
            harrows  <- tmp$harrows
            evalvals <- tmp$evalvals
         }

         .drawdepth(showeval[[mode]])

         if (mode %in% c("add","analysis") && contliquery && identical(matetype, "none"))
            .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)

         input <- TRUE
         islastmove <- FALSE

         if (mode == "test" && i > nrow(sub$moves)) {
            button <- 0L
            islastmove <- TRUE
            input <- FALSE
         }

         while (input) {

            ###### [c] ######

            ##################################################################

            if (mode == "play") {

               sideindicator <- .drawsideindicator(sidetoplay, flip=flip)

               # if Stockfish is not running anymore, then it must have crashed, so switch to analysis mode

               if (!contliquery && !sfrun) {
                  mode <- "analysis"
                  assign("mode", mode, envir=.chesstrainer)
                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
                  .drawevalbar(clear=TRUE)
                  next
               }

               if ((flip && sidetoplay == "w") || (!flip && sidetoplay == "b")) {

                  # in play mode, if it is the computer to move, make the move now

                  # note: bestmove comes from [d]

                  if (contliquery && !nzchar(bestmove[[1]][1])) {
                     # but if we started a new round with contliquery, then bestmove is ""
                     res.li <- .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
                     bestmove <- res.li$selmove
                  }

                  if (!nzchar(bestmove[[1]][1])) {
                     if (identical(matetype, "none") && !threefold && !fifty)
                        .texttop(ifelse(contliquery, .text("nomoveli"), .text("nomovesf")))
                     mode <- "analysis"
                     assign("mode", mode, envir=.chesstrainer)
                     .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
                     .drawevalbar(evalval[1], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
                     next
                  }

                  tmp <- .parsemove(bestmove[[1]][1], pos=pos, flip=flip, evalval=NA, i=i, sidetoplay=sidetoplay, rename=FALSE, returnline=0, hintdepth=1, san=FALSE)
                  moveuci <- .lan2uci(tmp$txt, sidetoplay=sidetoplay)
                  movesan <- .parsemove(moveuci, pos=pos, flip=flip, evalval=NA, i=i, sidetoplay=sidetoplay, rename=FALSE, returnline=2, hintdepth=1, san=TRUE)
                  sub$moves <- rbind(sub$moves, data.frame(x1=tmp$x1, y1=tmp$y1, x2=tmp$x2, y2=tmp$y2, show=TRUE, move=tmp$txt, san=movesan, eval=NA_real_, comment="", circles="", arrows="", glyph="", nextseq="", fen=""))
                  pos <- .updateboard(pos, move=sub$moves[i,1:6], flip=flip, autoprom=TRUE)

                  i <- i + 1L
                  sidetoplay <- ifelse(sidetoplay == "w", "b", "w")

                  .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)

                  if (contliquery)
                     .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc, showout=FALSE)

                  # get the evaluation for the move made by the computer (based on depth1, not depth3) and the best move that can be made by the player

                  fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
                  res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
                  evalval  <- res.sf$eval[1:multipv1]
                  bestmove <- res.sf$bestmove[1:multipv1]
                  #bestmove[.is.null(bestmove)] <- ""
                  matetype <- res.sf$matetype
                  sfproc   <- res.sf$sfproc
                  sfrun    <- res.sf$sfrun

                  sub$moves$eval[i-1L] <- evalval[1] # replace eval with the actual evaluation
                  sub$moves$fen[i-1L] <- fen # and add the correct FEN for the current position after the move

                  .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
                  sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
                  opening <- .findopening(sub$moves[seq_len(i-1L),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening=opening, openings=openings, posnull=is.null(sub$pos))

                  if (identical(matetype, "mate")) {
                     sub$moves$move[i-1L] <- sub("+", "#", sub$moves$move[i-1L], fixed=TRUE)
                     sub$moves$san[i-1L] <- sub("+", "#", sub$moves$san[i-1L], fixed=TRUE)
                  }

                  if (!identical(matetype, "none")) {
                     if (matetype == "stalemate") {
                        evalval <- 0
                        sub$moves$move[i-1L] <- paste0(sub$moves$move[i-1L], "%")
                        sub$moves$san[i-1L] <- paste0(sub$moves$san[i-1L], "%")
                     }
                     .texttop(.text(matetype))
                     mode <- "analysis"
                     assign("mode", mode, envir=.chesstrainer)
                  }

                  threefold <- any(table(sapply(sub$moves$fen, .fenpart, parts=1:4)) == 3L)

                  if (threefold) {
                     .texttop(.text("threefold"))
                     sub$moves$move[i-1L] <- paste0(sub$moves$move[i-1L], "%")
                     sub$moves$san[i-1L] <- paste0(sub$moves$san[i-1L], "%")
                     evalval <- 0
                     mode <- "analysis"
                     assign("mode", mode, envir=.chesstrainer)
                  }

                  fifty <- identical(strsplit(fen, " ", fixed=TRUE)[[1]][5], "100")

                  if (fifty) {
                     .texttop(.text("fifty"))
                     sub$moves$move[i-1L] <- paste0(sub$moves$move[i-1L], "%")
                     sub$moves$san[i-1L] <- paste0(sub$moves$san[i-1L], "%")
                     evalval <- 0
                     mode <- "analysis"
                     assign("mode", mode, envir=.chesstrainer)
                  }

                  if (mode == "analysis") {
                     playsound(system.file("sounds", "complete.ogg", package="chesstrainer"))
                     .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
                     .drawevalbar(evalval[1], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
                     next
                  }

               }

            }

            ##################################################################

            click1.x <- NULL
            click1.y <- NULL
            click2.x <- NULL
            click2.y <- NULL
            empty.square <- FALSE
            switched.square <- FALSE
            new.piece <- FALSE
            button <- 0L
            click.num <- 0
            remove.annotations <- FALSE

            plt <- par("plt")

            timestart <- proc.time()[[3]]

            if (updateall) { # see [u]
               click <- shortcuts$key[shortcuts$purpose=="recalcevals"][1]
            } else {
               click <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onMouseDown=mousedown, onMouseMove=mousemove, onMouseUp=mouseup, onKeybd=.keyfun)
            }

            #if (iswin)
            #   Sys.sleep(0.1)

            idle.time <- proc.time()[[3]] - timestart

            if (idle.time > idletime)
               session.time.start <- session.time.start + idle.time

            if (remove.annotations) {

               if (nrow(circles) >= 1L || nrow(arrows) >= 1L || nrow(harrows) >= 1L) {
                  .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), flip=flip)
                  circles <- matrix(nrow=0, ncol=2)
                  arrows  <- matrix(nrow=0, ncol=4)
                  harrows <- matrix(nrow=0, ncol=4)
                  evalvals <- NULL
               }

            }

            if (.isglyph(glyph)) {
               dev.hold()
               .drawglyph(glyph) # redraw glyph in case it was overdrawn
               dev.flush()
            }

            if (is.numeric(click) && isTRUE(click == 0))
               next

            if (is.character(click)) {
               if (is.element(click, keys)) {
                  .rmrect(click1.x, click1.y, flip=flip)
                  .rmrect(click2.x, click2.y, flip=flip)
               } else {
                  next
               }
            }

            ##################################################################

            ### general keys

            # ctrl-9 to toggle advanced mode on/off

            if (.iskey(click, "advanced")) {
               advanced <- !advanced
               .texttop(.text("advanced", advanced), sleep=0.75)
               settings$advanced <- advanced
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            if (advanced && .iskey(click, "printmoves")) {
               cat("--------------------------------------------\n\n")
               if (seqname != "")
                  cat("Sequence name:", seqname, "\n\n")
               print(sub$moves)
               cat("\n")
               cat("--------------------------------------------\n")
               next
            }

            if (advanced && .iskey(click, "printpos")) {
               print(pos)
               next
            }

            if (advanced && .iskey(click, "printsub")) {
               cat("--------------------------------------------\n\n")
               print(sub)
               cat("--------------------------------------------\n")
               next
            }

            # q (or ctrl-q) to quit the trainer

            if (.iskey(click, "quit")) {
               session.date.end <- Sys.time()
               session.time.end <- proc.time()[[3]]
               session.playtime <- round(session.time.end - session.time.start)
               if (session.playtime > mintime) { # only save session if it was longer than <mintime> seconds
                  dates <- data.frame(date.start=session.date.start, date.end=session.date.end, playtime=session.playtime, seqsplayed=sum(session.seqsplayed))
                  player.file <- file.path(tools::R_user_dir(package="chesstrainer", which="data"), "sessions", paste0(player, ".rds"))
                  if (file.exists(player.file)) {
                     old.dates <- readRDS(player.file)
                     dates <- rbind(old.dates, dates)
                  }
                  saveRDS(dates, file=player.file)
               }
               run.all <- FALSE
               .newround()
               .sf.stop(sfproc, sfrun)
               cat(.text("quit"))
               if (quitanim)
                  .quit()
               dev.off()
               if (liout == 2 && !is.null(dev.list()))
                  dev.off()
               next
            }

            # Escape to update the board

            if (.iskey(click, "escape")) {
               dev.hold()
               .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
               .drawglyph(glyph)
               .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               .drawlibar(.get("lasttotals"), flip=flip)
               dev.flush()
               circles <- matrix(nrow=0, ncol=2)
               arrows  <- matrix(nrow=0, ncol=4)
               harrows <- matrix(nrow=0, ncol=4)
               evalvals <- NULL
               next
            }

            # <space> to select the mode (add versus test) (starts a new round)

            if (.iskey(click, "switchmode")) {
               if (mode %in% c("play","analysis")) {
                  mode <- oldmode
                  assign("mode", mode, envir=.chesstrainer)
               } else {
                  mode <- ifelse(mode == "add", "test", "add")
                  assign("mode", mode, envir=.chesstrainer)
                  oldmode <- mode
                  savpos <- NULL
               }
               .newround()
               next
            }

            # m to choose a sequence selection mode

            if (.iskey(click, "selmode")) {
               selmodeold <- selmode
               selmode <- .selmode(selmode)
               if (selmodeold != selmode) {
                  settings$selmode <- selmode
                  saveRDS(settings, file=file.path(configdir, "settings.rds"))
                  write.table(data.frame(selmode), file=file.path(seqdir[seqdirpos], ".selmode"), col.names=FALSE, row.names=FALSE, quote=FALSE)
                  .newround(seqno1=TRUE)
               } else {
                  dev.hold()
                  .redrawpos(pos, flip=flip)
                  .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
                  dev.flush()
               }
               next
            }

            # d to choose a difficulty calculation method

            if (.iskey(click, "difffun")) {
               difffunold <- difffun
               difflenold <- difflen
               diffminold <- diffmin
               tmp <- .diffset(difffun, difflen, diffmin)
               difffun <- tmp$difffun
               difflen <- tmp$difflen
               diffmin <- tmp$diffmin
               if (difffunold != difffun || difflenold != difflen || diffminold != diffmin) {
                  .difffun <- eval(parse(text=paste0(".difffun", difffun)))
                  difficulty.all <- lapply(dat.all, function(x) .difffun(x$player[[player]]$score, difflen, diffmin, adjusthint, multiplier))
                  difficulty.all[is.na(difficulty.all) | .is.null(difficulty.all)] <- NA_real_
                  difficulty.all <- unlist(difficulty.all)
                  difficulty.selected <- lapply(dat, function(x) .difffun(x$player[[player]]$score, difflen, diffmin, adjusthint, multiplier))
                  difficulty.selected[is.na(difficulty.selected) | .is.null(difficulty.selected)] <- NA_real_
                  difficulty.selected <- unlist(difficulty.selected)
                  difficulty <- .difffun(sub$player[[player]]$score, difflen, diffmin, adjusthint, multiplier)
                  if (is.null(difficulty) || is.na(difficulty))
                     difficulty <- NA
                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
                  settings$difffun <- difffun
                  settings$difflen <- difflen
                  settings$diffmin <- diffmin
                  saveRDS(settings, file=file.path(configdir, "settings.rds"))
               }
               dev.hold()
               .redrawpos(pos, flip=flip)
               .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
               dev.flush()
               next
            }

            # \ to switch into play mode or to analysis mode from play mode

            if (.iskey(click, "playmode")) {
               if (!contliquery && !sfrun) {
                  .texttop(.text("noplaymodewoutsf"), sleep=1.5)
                  next
               }
               sub$moves <- sub$moves[seq_len(i-1L),,drop=FALSE]
               if (mode == "play") {
                  show <- FALSE
                  mode <- "analysis"
                  assign("mode", mode, envir=.chesstrainer)
                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
                  .drawevalbar(evalval[1], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
                  next
               }
               mode <- "play"
               assign("mode", mode, envir=.chesstrainer)
               .flush()
               if (timed)
                  .drawtimer(clear=TRUE)
               show <- FALSE
               fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
               compmove <- (flip && sidetoplay == "w") || (!flip && sidetoplay == "b")
               if (compmove) {
                  res.sf <- .sf.eval(sfproc=sfproc, sfrun=ifelse(contliquery, FALSE, sfrun), depth=depth3, multipv=multipv1, sflim=sflim, fen=fen, compmove=TRUE)
                  evalval  <- res.sf$eval
                  bestmove <- res.sf$bestmove # [d]
               } else {
                  res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
                  evalval  <- res.sf$eval[1:multipv1]
                  bestmove <- res.sf$bestmove[1:multipv1] # [d]
                  #bestmove[.is.null(bestmove)] <- ""
               }
               matetype <- res.sf$matetype
               sfproc   <- res.sf$sfproc
               sfrun    <- ifelse(contliquery, sfrun, res.sf$sfrun)
               if (compmove && (contliquery || !is.na(sflim) || depth1 > depth3)) {
                  res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
                  evalval  <- res.sf$eval[1:multipv1]
                  matetype <- res.sf$matetype
                  sfproc   <- res.sf$sfproc
                  sfrun    <- res.sf$sfrun
               }
               if (compmove && contliquery) {
                  res.li <- .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
                  bestmove <- res.li$selmove # [d]
               }
               .texttop("")
               .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
               .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), glyph=glyph, flip=flip)
               circles <- matrix(nrow=0, ncol=2)
               arrows  <- matrix(nrow=0, ncol=4)
               harrows <- matrix(nrow=0, ncol=4)
               glyph <- ""
               .drawevalbar(evalval[1], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               next
            }

            # n, ctrl-n, or N to start a new sequence / round

            if (.iskey(click, c("next", "next1", "nextres"))) {
               .texttop(.text("startnewround"), sleep=1, showlast=FALSE)
               if (mode %in% c("play","analysis")) { # from play/analysis mode, jump back to oldmode if not in contliquery mode
                  if (contliquery) {
                     mode <- "play"
                     assign("mode", mode, envir=.chesstrainer)
                  } else {
                     mode <- oldmode
                     assign("mode", mode, envir=.chesstrainer)
                  }
               }
               if (mode == "test" && selmode %in% c("sequential","sequential_len","sequential_mov","sequential_ran","age_oldest")) {
                  if (.iskey(click, "next1")) { # ctrl-n force seqno + 1 in sequential modes
                     seqno <- ifelse(seqno == k, 1L, seqno + 1L)
                  } else {
                     seqno <- .incrseqno(seqno, k, selmode, seqname, lastseq, nextseq, filename, files)
                  }
                  if (seqno == 1L && k > 1L) {
                     assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                     playsound(system.file("sounds", "finished.ogg", package="chesstrainer"))
                     .texttop(.text("finishedround"), sleep=2, showlast=FALSE)
                  }
               }
               if (.iskey(click, "nextres")) { # N also resets savpos, flip, and sidetoplay
                  savpos <- NULL
                  flip <- FALSE
                  sidetoplay <- "w"
               }
               .newround()
               next
            }

            # p to select a player (starts a new round if a new player is selected)

            if (.iskey(click, "selplayer")) {
               oldplayer <- player
               player <- .selectplayer(player, seqdir[seqdirpos])
               if (player != oldplayer) {
                  settings$player <- player
                  saveRDS(settings, file=file.path(configdir, "settings.rds"))
                  session.date.end <- Sys.time()
                  session.time.end <- proc.time()[[3]]
                  session.playtime <- round(session.time.end - session.time.start)
                  if (session.playtime > mintime) { # only save session if it was longer than <mintime> seconds
                     dates <- data.frame(date.start=session.date.start, date.end=session.date.end, playtime=session.playtime, seqsplayed=sum(session.seqsplayed))
                     player.file <- file.path(tools::R_user_dir(package="chesstrainer", which="data"), "sessions", paste0(oldplayer, ".rds"))
                     if (file.exists(player.file)) {
                        old.dates <- readRDS(player.file)
                        dates <- rbind(old.dates, dates)
                     }
                     saveRDS(dates, file=player.file)
                  }
                  session.seqsplayed <- 0L
                  session.mean.scores <- list(NULL)
                  session.length <- 1L
                  session.date.start <- Sys.time()
                  session.time.start <- proc.time()[[3]]
                  .newround(seqno1=TRUE)
               } else {
                  dev.hold()
                  .redrawpos(pos, flip=flip)
                  .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
                  dev.flush()
               }
               next
            }

            # ctrl-r to remove the current player (starts a new round)

            if (.iskey(click, "rmplayer")) {
               .texttop(.text("rlydelplayer", player), assign=FALSE)
               answer <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onKeybd=.keyfun)
               answer <- .confirm(answer)
               if (answer) {
                  .texttop(.text("rlyrlydelplayer", player), assign=FALSE)
                  answer <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onKeybd=.keyfun)
                  answer <- .confirm(answer)
               }
               if (answer) {
                  .texttop(.text("delplayer", player), assign=FALSE)
                  .removeplayer(player, seqdir[seqdirpos])
                  player <- .selectplayer(player, seqdir[seqdirpos], mustselect=TRUE)
                  session.seqsplayed <- 0L
                  session.mean.scores <- list(NULL)
                  session.length <- 1L
                  session.date.start <- Sys.time()
                  session.time.start <- proc.time()[[3]]
                  .newround(seqno1=TRUE)
               } else {
                  .texttop(onlylast=TRUE)
               }
               next
            }

            # g to show the progress graph (in test mode)

            if (mode == "test" && .iskey(click, "progressgraph")) {
               if (is.null(sub$player[[player]]$score))
                  next
               tmp <- .progressgraph(sub$player[[player]])
               if (!identical(mar2, tmp$mar2)) {
                  mar2 <- tmp$mar2
                  settings$mar2 <- mar2
                  saveRDS(settings, file=file.path(configdir, "settings.rds"))
               }
               dev.hold()
               .redrawpos(pos, flip=flip)
               .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
               dev.flush()
               next
            }

            # g to show the evaluation graph (in add/play/analysis mode)

            if (mode %in% c("add","play","analysis") && .iskey(click, "evalgraph")) {
               if (anyNA(sub$moves$eval) || i == 1) {
                  .texttop(.text("noevalgraph"), sleep=1.5)
                  next
               }
               tmp <- .evalgraph(sub$moves, i=i, flip=flip)
               if (!identical(mar2, tmp$mar2)) {
                  mar2 <- tmp$mar2
                  settings$mar2 <- mar2
                  saveRDS(settings, file=file.path(configdir, "settings.rds"))
               }
               dev.hold()
               .redrawpos(pos, flip=flip)
               .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
               dev.flush()
               next
            }

            # 1 or up arrow to go to the beginning of the first player move / beginning of the game

            if (.iskey(click, "jumptobegin")) {
               if (i == 1)
                  next
               dev.hold()
               .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), glyph=glyph, flip=flip, hold=FALSE)
               circles <- matrix(nrow=0, ncol=2)
               arrows  <- matrix(nrow=0, ncol=4)
               harrows <- matrix(nrow=0, ncol=4)
               glyph   <- ""
               opening <- ""
               evalvals <- NULL
               .rmcheck(pos, flip=flip)
               posold <- pos
               if (is.null(sub$pos)) {
                  pos <- start.pos
               } else {
                  pos <- sub$pos
                  starteval <- attr(pos,"starteval")
               }
               neweval <- starteval
               sidetoplay <- sidetoplaystart
               comment <- ""
               if (mode %in% c("add","test")) {
                  # find the first move that must be made by the player
                  firstmove <- which(!sub$moves$show[seq_len(i-1L)])
                  if (length(firstmove) > 0L && min(firstmove) > 1L) {
                     # if there is such a move, go back one more move
                     for (i in seq_len(min(firstmove)-1)) {
                        pos <- .updateboard(pos, move=sub$moves[i,1:6], flip=flip, autoprom=TRUE, draw=FALSE)
                        sidetoplay <- ifelse(sidetoplay == "w", "b", "w")
                        opening <- .findopening(sub$moves[seq_len(i),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening=opening, openings=openings, posnull=is.null(sub$pos), draw=FALSE)
                     }
                     neweval <- sub$moves$eval[i]
                     i <- i + 1L
                  } else {
                     i <- 1L
                  }
               } else {
                  i <- 1L
               }
               .redrawpos(pos, posold, flip=flip)
               if (mode %in% c("add","test")) {
                  .texttop(sub$moves$comment[i])
                  circles <- .parseannot(sub$moves$circles[i], cols=2)
                  arrows  <- .parseannot(sub$moves$arrows[i], cols=4)
                  glyph   <- sub$moves$glyph[i-1L]
                  .drawannot(circles=circles, arrows=arrows, glyph=glyph)
               } else {
                  .texttop("")
               }
               if (mode == "play") {
                  mode <- "analysis"
                  assign("mode", mode, envir=.chesstrainer)
                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
               }
               .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
               .textbot(opening=opening, onlyeco=TRUE)
               sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
               dev.flush()
               playsound(system.file("sounds", "move.ogg", package="chesstrainer"))
               .drawevalbar(neweval, i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               if (mode %in% c("add","analysis")) {
                  fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
                  res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
                  evalval  <- res.sf$eval[1:multipv1]
                  bestmove <- res.sf$bestmove[1:multipv1]
                  #bestmove[.is.null(bestmove)] <- ""
                  matetype <- res.sf$matetype
                  sfproc   <- res.sf$sfproc
                  sfrun    <- res.sf$sfrun
                  if (contanalysis && identical(matetype, "none")) {
                     tmp <- .showbestmove(pos, flip, sidetoplay, sidetoplaystart, i, circles, arrows, harrows, glyph, bestmove, evalval, hintdepth, sfproc, sfrun, depth1, multipv1)
                     harrows  <- tmp$harrows
                     evalvals <- tmp$evalvals
                  }
                  .drawdepth(showeval[[mode]])
                  if (contliquery && identical(matetype, "none"))
                     .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
               }
               next
            }

            # t to take back a score increase (in test mode)

            if (mode == "test" && .iskey(click, "takebackscoreincr")) {
               if (scoreadd > 0) {
                  score <- score - scoreadd
                  .texttop(.text("setscoreback", score), sleep=1)
                  .textbot(score=score, onlyscore=TRUE)
                  scoreadd <- 0
               } else {
                  if (score == 100) {
                     .texttop(.text("setscoreback100"), sleep=1)
                  }
               }
               mistake <- FALSE
               next
            }

            # t to take back a move (two moves in play mode) (in add/play/analysis mode)
            # left arrow to go back one move (in play mode goes into analysis mode)

            if (.iskey(click, c("takebackmove","gobackmove"))) {
               if (i == 1)
                  next
               dev.hold()
               .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), glyph=glyph, flip=flip, hold=FALSE)
               circles <- matrix(nrow=0, ncol=2)
               arrows  <- matrix(nrow=0, ncol=4)
               harrows <- matrix(nrow=0, ncol=4)
               glyph   <- ""
               opening <- ""
               evalvals <- NULL
               .rmcheck(pos, flip=flip)
               posold <- pos
               if (is.null(sub$pos)) {
                  pos <- start.pos
               } else {
                  pos <- sub$pos
                  starteval <- attr(pos,"starteval")
               }
               neweval <- starteval
               sidetoplay <- sidetoplaystart
               comment <- ""
               if (i == 2L || (mode == "play" && .iskey(click, "takebackmove") && i == 3L)) {
                  # when a single move has been played, go back to the starting position
                  i <- 1L
               } else {
                  if (mode == "play" && .iskey(click, "takebackmove")) {
                     # in play mode, t takes back the computer move and the player move
                     i <- i - 2L
                     sub$moves <- sub$moves[seq_len(i-1L),,drop=FALSE] # also remove the two moves that were played from sub$moves
                  } else {
                     i <- i - 1L
                  }
                  neweval <- sub$moves$eval[i-1L]
                  for (i in seq_len(i-1L)) {
                     pos <- .updateboard(pos, move=sub$moves[i,1:6], flip=flip, autoprom=TRUE, draw=FALSE)
                     sidetoplay <- ifelse(sidetoplay == "w", "b", "w")
                     opening <- .findopening(sub$moves[seq_len(i),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening=opening, openings=openings, posnull=is.null(sub$pos), draw=FALSE)
                  }
                  i <- i + 1L
               }
               .redrawpos(pos, posold, flip=flip)
               if (mode %in% c("add","test") && .iskey(click, "gobackmove")) {
                  .texttop(sub$moves$comment[i])
                  circles <- .parseannot(sub$moves$circles[i], cols=2)
                  arrows  <- .parseannot(sub$moves$arrows[i], cols=4)
                  glyph   <- sub$moves$glyph[i-1L]
                  .drawannot(circles=circles, arrows=arrows, glyph=glyph)
               } else {
                  .texttop("")
               }
               if (mode == "play" && .iskey(click, "gobackmove")) {
                  mode <- "analysis"
                  assign("mode", mode, envir=.chesstrainer)
                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
               }
               .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
               if (mode == "test" && timed) {
                  .drawtimer(movestoplay, movesplayed, timetotal, timepermove)
               } else {
                  sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
               }
               .textbot(opening=opening, onlyeco=TRUE)
               dev.flush()
               playsound(system.file("sounds", "move.ogg", package="chesstrainer"))
               .drawevalbar(neweval, i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               if (mode == "add" && .iskey(click, "takebackmove")) {
                  sub$moves <- sub$moves[seq_len(i-1L),,drop=FALSE] # t in add mode removes all further moves
                  sub$endmoves <- NULL # and remove endmoves
                  if (isTRUE(sub$testend))
                     sub$testend <- NULL
               }
               if (mode %in% c("add","play","analysis")) {
                  fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
                  res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
                  evalval  <- res.sf$eval[1:multipv1]
                  bestmove <- res.sf$bestmove[1:multipv1]
                  #bestmove[.is.null(bestmove)] <- ""
                  matetype <- res.sf$matetype
                  sfproc   <- res.sf$sfproc
                  sfrun    <- res.sf$sfrun
                  if (mode %in% c("add","analysis") && contanalysis && identical(matetype, "none")) {
                     tmp <- .showbestmove(pos, flip, sidetoplay, sidetoplaystart, i, circles, arrows, harrows, glyph, bestmove, evalval, hintdepth, sfproc, sfrun, depth1, multipv1)
                     harrows  <- tmp$harrows
                     evalvals <- tmp$evalvals
                  }
                  .drawdepth(showeval[[mode]])
                  if (contliquery && identical(matetype, "none"))
                     .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc, showout=mode!="play")
               }
               next
            }

            # right arrow to play the next/best move

            if (.iskey(click, "nextmove")) {
               if (nrow(sub$moves) == 0L)
                  next
               if (i > nrow(sub$moves)) {
                  # if we are at the end of the sequence, then play the best move according to Stockfish
                  if (mode == "test" || !nzchar(bestmove[[1]][1])) {
                     # but not in test mode and have to skip this if the best move is not available
                     .texttop(.text("waslastmove"), sleep=0.75)
                     next
                  }
                  circlesvar <- ""
                  arrowsvar  <- ""
                  if (nrow(circles) >= 1L || nrow(arrows) >= 1L || nrow(harrows) >= 1L || .isglyph(glyph)) {
                     .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), glyph=glyph, flip=flip)
                     if (nrow(circles) >= 1L)
                        circlesvar <- paste0(apply(circles, 1, function(x) paste0("(",x[1],",",x[2],")")), collapse=";")
                     if (nrow(arrows) >= 1L)
                        arrowsvar <- paste0(apply(arrows, 1, function(x) paste0("(",x[1],",",x[2],",",x[3],",",x[4],")")), collapse=";")
                     circles <- matrix(nrow=0, ncol=2)
                     arrows  <- matrix(nrow=0, ncol=4)
                     harrows <- matrix(nrow=0, ncol=4)
                     glyph   <- ""
                     evalvals <- NULL
                  }
                  tmp <- .parsemove(bestmove[[1]][1], pos=pos, flip=flip, evalval=NA, i=i, sidetoplay=sidetoplay, rename=FALSE, returnline=0, hintdepth=1, san=FALSE)
                  moveuci <- .lan2uci(tmp$txt, sidetoplay=sidetoplay)
                  movesan <- .parsemove(moveuci, pos=pos, flip=flip, evalval=NA, i=i, sidetoplay=sidetoplay, rename=FALSE, returnline=2, hintdepth=1, san=TRUE)
                  pos <- .updateboard(pos, move=data.frame(x1=tmp$x1, y1=tmp$y1, x2=tmp$x2, y2=tmp$y2, show=TRUE, move=tmp$txt), flip=flip, autoprom=TRUE)
                  .texttop("")
                  i <- i + 1L
                  sidetoplay <- ifelse(sidetoplay == "w", "b", "w")
                  .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
                  fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
                  if (mode %in% c("add","analysis")) {
                     res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
                     evalval  <- res.sf$eval[1:multipv1]
                     bestmove <- res.sf$bestmove[1:multipv1]
                     #bestmove[.is.null(bestmove)] <- ""
                  } else {
                     res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth3, multipv=multipv1, sflim=sflim, fen=fen, compmove=TRUE)
                     evalval  <- res.sf$eval
                     bestmove <- res.sf$bestmove
                  }
                  matetype <- res.sf$matetype
                  sfproc   <- res.sf$sfproc
                  sfrun    <- res.sf$sfrun
                  if (mode == "play" && (!is.na(sflim) || depth1 > depth3)) {
                     res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
                     evalval  <- res.sf$eval[1:multipv1]
                     matetype <- res.sf$matetype
                     sfproc   <- res.sf$sfproc
                     sfrun    <- res.sf$sfrun
                  }
                  if (mode == "add") {
                     if (flip) {
                        showval <- ifelse(sidetoplay == "b", TRUE, show)
                     } else {
                        showval <- ifelse(sidetoplay == "w", TRUE, show)
                     }
                     if (!showcomp)
                        showval <- FALSE
                  } else {
                     if (flip) {
                        showval <- sidetoplay == "b"
                     } else {
                        showval <- sidetoplay == "w"
                     }
                  }
                  sub$moves <- sub$moves[seq_len(i-2L),]
                  sub$moves <- rbind(sub$moves, data.frame(x1=tmp$x1, y1=tmp$y1, x2=tmp$x2, y2=tmp$y2, show=showval, move=tmp$txt, san=movesan, eval=evalval[1], comment="", circles=circlesvar, arrows=arrowsvar, glyph="", nextseq="", fen=fen))
                  comment <- ""
                  sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
                  opening <- .findopening(sub$moves[seq_len(i-1L),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening=opening, openings=openings, posnull=is.null(sub$pos))
                  if (identical(matetype, "mate")) {
                     sub$moves$move[i-1L] <- sub("+", "#", sub$moves$move[i-1L], fixed=TRUE)
                     sub$moves$san[i-1L] <- sub("+", "#", sub$moves$san[i-1L], fixed=TRUE)
                  }
                  if (!identical(matetype, "none")) {
                     if (matetype == "stalemate") {
                        evalval <- 0
                        sub$moves$move[i-1L] <- paste0(sub$moves$move[i-1L], "%")
                        sub$moves$san[i-1L] <- paste0(sub$moves$san[i-1L], "%")
                     }
                     .texttop(.text(matetype))
                  }
                  threefold <- any(table(sapply(sub$moves$fen, .fenpart, parts=1:4)) == 3L)
                  if (threefold) {
                     .texttop(.text("threefold"))
                     sub$moves$move[i-1L] <- paste0(sub$moves$move[i-1L], "%")
                     sub$moves$san[i-1L] <- paste0(sub$moves$san[i-1L], "%")
                     evalval <- 0
                  }
                  fifty <- identical(strsplit(fen, " ", fixed=TRUE)[[1]][5], "100")
                  if (fifty) {
                     .texttop(.text("fifty"))
                     sub$moves$move[i-1L] <- paste0(sub$moves$move[i-1L], "%")
                     sub$moves$san[i-1L] <- paste0(sub$moves$san[i-1L], "%")
                     evalval <- 0
                  }
                  .drawevalbar(evalval[1], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
                  if (contanalysis && identical(matetype, "none")) {
                     tmp <- .showbestmove(pos, flip, sidetoplay, sidetoplaystart, i, circles, arrows, harrows, glyph, bestmove, evalval, hintdepth, sfproc, sfrun, depth1, multipv1)
                     harrows  <- tmp$harrows
                     evalvals <- tmp$evalvals
                  }
                  .drawdepth(showeval[[mode]])
                  if (contliquery && identical(matetype, "none"))
                     .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
                  next
               }
               comment <- ""
               .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), glyph=glyph, flip=flip)
               circles <- matrix(nrow=0, ncol=2)
               arrows  <- matrix(nrow=0, ncol=4)
               harrows <- matrix(nrow=0, ncol=4)
               glyph   <- ""
               evalvals <- NULL
               pos <- .updateboard(pos, move=sub$moves[i,1:6], flip=flip, autoprom=TRUE)
               .drawevalbar(sub$moves$eval[i], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               sidetoplay <- ifelse(sidetoplay == "w", "b", "w")
               if (mode == "test" && timed) {
                  .drawtimer(movestoplay, movesplayed, timetotal, timepermove)
               } else {
                  sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
               }
               i <- i + 1L
               glyph <- sub$moves$glyph[i-1L]
               opening <- .findopening(sub$moves[seq_len(i-1L),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening=opening, openings=openings, posnull=is.null(sub$pos))
               if (i > nrow(sub$moves)) {
                  .texttop(sub$commentend)
                  circles <- .parseannot(sub$symbolend$circles, cols=2)
                  arrows  <- .parseannot(sub$symbolend$arrows, cols=4)
               } else {
                  .texttop(sub$moves$comment[i])
                  circles <- .parseannot(sub$moves$circles[i], cols=2)
                  arrows  <- .parseannot(sub$moves$arrows[i], cols=4)
               }
               .drawannot(circles=circles, arrows=arrows, glyph=glyph)
               .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
               if (mode %in% c("add","analysis")) {
                  fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
                  res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
                  evalval  <- res.sf$eval[1:multipv1]
                  bestmove <- res.sf$bestmove[1:multipv1]
                  #bestmove[.is.null(bestmove)] <- ""
                  matetype <- res.sf$matetype
                  sfproc   <- res.sf$sfproc
                  sfrun    <- res.sf$sfrun
                  if (contanalysis && identical(matetype, "none")) {
                     tmp <- .showbestmove(pos, flip, sidetoplay, sidetoplaystart, i, circles, arrows, harrows, glyph, bestmove, evalval, hintdepth, sfproc, sfrun, depth1, multipv1)
                     harrows  <- tmp$harrows
                     evalvals <- tmp$evalvals
                  }
                  .drawdepth(showeval[[mode]])
                  if (contliquery && identical(matetype, "none"))
                     .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
               }
               next
            }

            # 2 or down arrow to go to the end of the sequence/game (3, 4, and 5 to jump to 1/4, 2/4, and 3/4 of the moves)

            if (.iskey(click, c("jumptoend", "jumpto14", "jumpto24", "jumpto34"))) {
               if (nrow(sub$moves) == 0L)
                  next
               if (.iskey(click, "jumptoend") && i > nrow(sub$moves)) {
                  .texttop(.text("waslastmove"), sleep=0.75)
                  next
               }
               if (.iskey(click, "jumptoend"))
                  movnumber <- max(1, nrow(sub$moves))
               if (.iskey(click, "jumpto14"))
                  movnumber <- max(1, round(nrow(sub$moves) * 1/4))
               if (.iskey(click, "jumpto24"))
                  movnumber <- max(1, round(nrow(sub$moves) * 2/4))
               if (.iskey(click, "jumpto34"))
                  movnumber <- max(1, round(nrow(sub$moves) * 3/4))
               if (movnumber == i-1L)
                  next
               dev.hold()
               .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), glyph=glyph, flip=flip, hold=FALSE)
               circles <- matrix(nrow=0, ncol=2)
               arrows  <- matrix(nrow=0, ncol=4)
               harrows <- matrix(nrow=0, ncol=4)
               glyph   <- ""
               evalvals <- NULL
               .rmcheck(pos, flip=flip)
               comment <- ""
               opening <- ""
               posold <- pos
               if (is.null(sub$pos)) {
                  pos <- start.pos
               } else {
                  pos <- sub$pos
                  starteval <- attr(pos,"starteval")
               }
               sidetoplay <- sidetoplaystart
               i <- 1L
               while (i <= movnumber) {
                  pos <- .updateboard(pos, move=sub$moves[i,1:6], flip=flip, autoprom=TRUE, draw=FALSE)
                  sidetoplay <- ifelse(sidetoplay == "w", "b", "w")
                  i <- i + 1L
                  opening <- .findopening(sub$moves[seq_len(i-1L),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening=opening, openings=openings, posnull=is.null(sub$pos), draw=FALSE)
               }
               .redrawpos(pos, posold, flip=flip)
               if (mode == "test" && timed) {
                  .drawtimer(movestoplay, movesplayed, timetotal, timepermove)
               } else {
                  sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
               }
               .textbot(opening=opening, onlyeco=TRUE)
               if (mode %in% c("add","test")) {
                  if (i > nrow(sub$moves)) {
                     .texttop(sub$commentend)
                     if (!is.null(sub$symbolend)) {
                        circles <- .parseannot(sub$symbolend$circles, cols=2)
                        arrows  <- .parseannot(sub$symbolend$arrows, cols=4)
                        .drawannot(circles=circles, arrows=arrows)
                     }
                  } else {
                     .texttop(sub$moves$comment[i])
                     circles <- .parseannot(sub$moves$circles[i], cols=2)
                     arrows  <- .parseannot(sub$moves$arrows[i], cols=4)
                     .drawannot(circles=circles, arrows=arrows)
                  }
                  glyph <- sub$moves$glyph[i-1L]
                  .drawglyph(glyph)
               }
               if (mode == "play") {
                  mode <- "analysis"
                  assign("mode", mode, envir=.chesstrainer)
                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
               }
               .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
               dev.flush()
               playsound(system.file("sounds", "move.ogg", package="chesstrainer"))
               .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               if (mode %in% c("add","analysis")) {
                  fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
                  res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
                  evalval  <- res.sf$eval[1:multipv1]
                  bestmove <- res.sf$bestmove[1:multipv1]
                  #bestmove[.is.null(bestmove)] <- ""
                  matetype <- res.sf$matetype
                  sfproc   <- res.sf$sfproc
                  sfrun    <- res.sf$sfrun
                  if (contanalysis && identical(matetype, "none")) {
                     tmp <- .showbestmove(pos, flip, sidetoplay, sidetoplaystart, i, circles, arrows, harrows, glyph, bestmove, evalval, hintdepth, sfproc, sfrun, depth1, multipv1)
                     harrows  <- tmp$harrows
                     evalvals <- tmp$evalvals
                  }
                  .drawdepth(showeval[[mode]])
                  if (contliquery && identical(matetype, "none"))
                     .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
               }
               next
            }

            # 0 to store the current game as the main variation (in play/analysis mode)

            if (mode %in% c("play","analysis") && .iskey(click, "storeasmainvar")) {
               .texttop(.text("storegame"), sleep=1)
               savgame <- sub$moves
               next
            }

            # 9 to jump to the main variation

            if (mode %in% c("play","analysis") && .iskey(click, "jumptomainvar") && !is.null(savgame)) {
               .texttop(.text("retstoregame"), sleep=1)
               dev.hold()
               .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), glyph=glyph, flip=flip, hold=FALSE)
               circles <- matrix(nrow=0, ncol=2)
               arrows  <- matrix(nrow=0, ncol=4)
               harrows <- matrix(nrow=0, ncol=4)
               glyph   <- ""
               opening <- ""
               evalvals <- NULL
               .rmcheck(pos, flip=flip)
               posold <- pos
               sub$moves <- savgame
               if (is.null(sub$pos)) {
                  pos <- start.pos
               } else {
                  pos <- sub$pos
                  starteval <- attr(pos,"starteval")
               }
               sidetoplay <- sidetoplaystart
               i <- 1L
               while (i <= nrow(sub$moves)) {
                  pos <- .updateboard(pos, move=sub$moves[i,1:6], flip=flip, autoprom=TRUE, draw=FALSE)
                  sidetoplay <- ifelse(sidetoplay == "w", "b", "w")
                  i <- i + 1L
                  opening <- .findopening(sub$moves[seq_len(i-1L),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening=opening, openings=openings, posnull=is.null(sub$pos), draw=FALSE)
               }
               .redrawpos(pos, posold, flip=flip)
               .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
               sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
               .textbot(opening=opening, onlyeco=TRUE)
               dev.flush()
               playsound(system.file("sounds", "move.ogg", package="chesstrainer"))
               .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
               res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
               evalval  <- res.sf$eval[1:multipv1]
               bestmove <- res.sf$bestmove[1:multipv1]
               #bestmove[.is.null(bestmove)] <- ""
               matetype <- res.sf$matetype
               sfproc   <- res.sf$sfproc
               sfrun    <- res.sf$sfrun
               if (mode %in% c("add","analysis") && contanalysis && identical(matetype, "none")) {
                  tmp <- .showbestmove(pos, flip, sidetoplay, sidetoplaystart, i, circles, arrows, harrows, glyph, bestmove, evalval, hintdepth, sfproc, sfrun, depth1, multipv1)
                  harrows  <- tmp$harrows
                  evalvals <- tmp$evalvals
               }
               .drawdepth(showeval[[mode]])
               if (contliquery && identical(matetype, "none"))
                  .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc, showout=mode!="play")
               next
            }

            # u to recalculate the evaluations for the current sequence/game

            if (.iskey(click, "recalcevals")) {

               if (is.null(sfproc) || !sfrun) {

                  .texttop(.text("evalupdatenosf"), sleep=1.5)
                  next

               } else {

                  if (mode == "test" && unflip) {
                     flip <- !flip
                     unflip <- FALSE
                     list2env(.doflip(sub, pos, flip), envir=environment())
                  }

                  if (mode == "play") {
                     mode <- "analysis"
                     assign("mode", mode, envir=.chesstrainer)
                  }

                  if (!updateall) {
                     .sf.setoptions(sfproc, threads=1, hash)
                     eval(expr=switch1)
                  }

                  if (nrow(sub$moves) >= 1L) {

                     if (is.null(sub$pos)) {
                        pos <- start.pos
                     } else {
                        pos <- sub$pos
                     }

                     if (!updateall) {
                        .drawboard(pos, flip=flip)
                        .drawcheck(pos, flip=flip)
                     }

                     .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
                     circles <- matrix(nrow=0, ncol=2)
                     arrows  <- matrix(nrow=0, ncol=4)
                     glyph   <- ""
                     sidetoplay <- sidetoplaystart

                     .flush()
                     cat(style_bold(.text("evalupdateold")))
                     print(sub$moves[1:8])
                     cat(.text("evalupdatestart"))

                     if (!is.null(sub$pos)) {
                        fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i=1L)
                        res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth2, fen=fen, progbar=TRUE)
                        evalval  <- res.sf$eval[1]
                        bestmove <- res.sf$bestmove[1]
                        matetype <- res.sf$matetype
                        sfproc   <- res.sf$sfproc
                        sfrun    <- res.sf$sfrun
                        starteval <- evalval[1]
                        attr(sub$pos, "starteval") <- starteval
                     }

                     for (i in 1:nrow(sub$moves)) {
                        pos <- .updateboard(pos, move=sub$moves[i,1:6], flip=flip, autoprom=TRUE)
                        .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
                        sidetoplay <- ifelse(sidetoplay == "w", "b", "w")
                        sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
                        fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i+1L)
                        res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth2, fen=fen, progbar=TRUE)
                        evalval  <- res.sf$eval[1]
                        bestmove <- res.sf$bestmove[1]
                        matetype <- res.sf$matetype
                        sfproc   <- res.sf$sfproc
                        sfrun    <- res.sf$sfrun
                        sub$moves$eval[i] <- evalval[1]
                        sub$moves$fen[i] <- fen
                        .drawevalbar(sub$moves$eval[i], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
                     }
                     i <- i + 1L
                     .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
                     sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
                     cat(style_bold(.text("evalupdatenew")))
                     print(sub$moves[1:8])
                     cat("\n")
                     if (mode == "test")
                        saveRDS(sub, file=file.path(seqdir[seqdirpos], seqname))
                     playsound(system.file("sounds", "complete.ogg", package="chesstrainer"))

                  }

                  if (updateall) { # [u]
                     seqno <- seqno + 1L
                     if (seqno > k) {
                        seqno <- 1L
                        mode <- "add"
                        assign("mode", mode, envir=.chesstrainer)
                        selmode <- selmodeold
                        wait <- waitold
                        assign("volume", volumeold, envir=.chesstrainer)
                        updateall <- FALSE
                        .sf.setoptions(sfproc, threads=threads, hash)
                     }
                     .newround()
                  } else {
                     .sf.setoptions(sfproc, threads=threads, hash)
                     eval(expr=switch2)
                  }
                  next

               }

            }

            # U to update all (selected) sequences ([u])

            if (mode == "test" && .iskey(click, "recalcallevals")) {
               if (is.null(sfproc) || !sfrun) {
                  .texttop(.text("evalupdatenosf"), sleep=1.5)
                  next
               } else {
                  .texttop(.text("rlyevalupdateall"), assign=FALSE)
                  answer <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onKeybd=.keyfun)
                  answer <- .confirm(answer)
                  if (answer) {
                     selmodeold <- selmode
                     waitold <- wait
                     volumeold <- volume
                     selmode <- "sequential_mov"
                     wait <- FALSE
                     seqno <- 1L
                     assign("volume", 0, envir=.chesstrainer)
                     updateall <- TRUE
                     .sf.setoptions(sfproc, threads=1, hash)
                  } else {
                     .texttop(onlylast=TRUE)
                  }
               }
               .newround()
               next
            }

            # ctrl-u to toggle upsidedown

            if (advanced && .iskey(click, "upsidedown")) {
               upsidedown <- !upsidedown
               .texttop(.text("upsidedown", upsidedown), sleep=1.5)
               .newround()
               next
            }

            # j to manually jump to a seqno value when playing sequences sequentially

            if (.iskey(click, "jumptoseqno")) {
               if (selmode %in% c("sequential","sequential_len","sequential_mov","sequential_ran")) {
                  seqnoold <- seqno
                  seqno <- .setseqno(seqno, k)
                  if (seqnoold != seqno) {
                     .newround()
                  } else {
                     dev.hold()
                     .redrawpos(pos, flip=flip)
                     .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
                     dev.flush()
                  }
               } else {
                  .texttop(.text("jumponlymodes"), sleep=2)
               }
               next
            }

            # P to import (TODO: export) a game in PGN format

            if (mode == "add" && .iskey(click, "importpgn")) {
               eval(expr=switch1)
               pgn <- ""
               resp <- readline(prompt=style_bold(.text("pgnmenu")))
               if (startsWith(resp, "1") || is.element(resp, c("i","I","c","C","k","K"))) {
                  if (startsWith(resp, "1"))
                     pgn <- resp
                  if (identical(resp, "c") || identical(resp, "C") || identical(resp, "k") || identical(resp, "K"))
                     try(pgn <- clipr::read_clip())
                  if (identical(resp, "i") || identical(resp, "I")) {
                     pgnfile <- ""
                     if (.Platform$OS.type == "windows") {
                        try(pgnfile <- choose.files(caption=.text("pgnfileshort"), multi=FALSE), silent=TRUE)
                     } else {
                        pgnfile <- readline(prompt=style_bold(.text("pgnfile")))
                     }
                     if (!identical(pgnfile, "")) {
                        if (file.exists(pgnfile)) {
                           try(pgn <- readLines(pgnfile))
                        } else {
                           .texttop(.text("filenotfound"), sleep=1)
                           .newround()
                        }
                     }
                  }
                  if (!identical(pgn, "")) {
                     flip <- FALSE
                     sidetoplay <- "w"
                     pos <- start.pos
                     .redrawpos(pos, flip=flip)
                     starteval <- 0.2
                     tmp <- try(.pgn2seq(pgn, sfproc=sfproc, sfrun=sfrun, depth=depth1, multipv=multipv1, showeval=showeval, openings=openings, lichessdb=lichessdb, speeds=speeds, ratings=ratings), silent=TRUE)
                     if (inherits(tmp, "try-error") || is.null(tmp)) {
                        .texttop(.text("couldnotimport"), sleep=1)
                        .newround()
                     } else {
                        sub <- tmp$sub
                        pos <- tmp$pos
                        sidetoplay <- tmp$sidetoplay
                        i <- tmp$i
                     }
                  }
               }
               eval(expr=switch2)
               next
            }

            ################################################################

            ### keys specific to the test mode

            # r to repeat the last played sequence (only in test mode)

            if (mode == "test" && .iskey(click, "replast")) {
               if (lastseq == "") {
                  .texttop(.text("nolastseq"), sleep=1)
                  next
               }
               .texttop(.text("replast"), sleep=0.75, showlast=FALSE)
               replast <- TRUE
               seqno <- .incrseqno(seqno, k, selmode, seqname, lastseq, nextseq=FALSE, filename, files, replast=TRUE)
               #if (selmode == "sequential_ran") {
               #   filename <- files[.sample(k)[seqno]]
               #} else {
               #   filename <- files[seqno]
               #}
               if (selmode == "sequential") {
                  filename <- files[seqno]
               } else {
                  filename <- lastseq
               }
               .newround()
               next
            }

            # % to edit the score for the current sequence (only in test mode)

            if (mode == "test" && .iskey(click, "setscore")) {
               score <- .setscore(score)
               dev.hold()
               .redrawpos(pos, flip=flip)
               .textbot(score=score, onlyscore=TRUE)
               .drawannot(circles=circles, arrows=arrows, glyph=glyph)
               dev.flush()
               next
            }

            # M to trigger a mistake (only in test mode)

            if (mode == "test" && .iskey(click, "triggermistake")) {
               mistake <- TRUE
               scoreadd <- min(adjustwrong, 100-score)
               score <- score + scoreadd
               .textbot(score=score, onlyscore=TRUE)
               playsound(system.file("sounds", "error.ogg", package="chesstrainer"))
               next
            }

            # B to end the sequence and go to the next one (only in test mode and when upsidedown is TRUE)

            if (mode == "test" && upsidedown && .iskey(click, "endseqnext")) {
               playsound(system.file("sounds", "complete.ogg", package="chesstrainer"))
               if (is.null(sub$commentend)) {
                  if (mistake) {
                     .texttop(.text("keeppracticing"))
                  } else {
                     .texttop(.text("welldone"))
                  }
               } else {
                  .texttop(sub$commentend)
               }
               if (!is.null(sub$symbolend)) {
                  circles <- .parseannot(sub$symbolend$circles, cols=2)
                  arrows  <- .parseannot(sub$symbolend$arrows, cols=4)
                  .drawannot(circles=circles, arrows=arrows)
               }
               if (!wait && (!is.null(sub$commentend) || !is.null(sub$symbolend)))
                  .waitforclick()
               lastseq <- seqname
               if (mistake && repmistake) {
                  replast <- TRUE
                  filename <- seqname
               }
               if (!mistake)
                  score <- max(1, round(score * multiplier))
               rounds <- rounds + 1L
               tmp <- data.frame(date=as.numeric(Sys.time()), round=rounds, score=score)
               if (is.null(sub$player[[player]])) {
                  sub$player[[player]] <- tmp
               } else {
                  sub$player[[player]] <- rbind(sub$player[[player]], tmp)
               }
               difficulty <- .difffun(sub$player[[player]]$score, difflen, diffmin, adjusthint, multiplier)
               .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age=0, difficulty, i+1L, totalmoves, selmode, k, seqno)
               session.seqsplayed[session.length] <- session.seqsplayed[session.length] + 1L
               session.mean.scores[[session.length]] <- c(session.mean.scores[[session.length]], mean(scores.all, na.rm=TRUE))
               if (!showeval[[mode]])
                  .drawevalbar(sub$moves$eval[i], i=i, starteval=starteval, flip=flip, showeval=TRUE)
               if (selmode %in% c("sequential","sequential_len","sequential_mov","sequential_ran","age_oldest") && !replast) {
                  seqno <- .incrseqno(seqno, k, selmode, seqname, lastseq, nextseq, filename, files)
                  if (seqno == 1L && k > 1L) {
                     assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                     playsound(system.file("sounds", "finished.ogg", package="chesstrainer"))
                     .texttop(.text("finishedround"), sleep=2, showlast=FALSE)
                  }
               }
               if (unflip)
                  list2env(.doflip(sub, pos, !flip), envir=environment())
               saveRDS(sub, file=file.path(seqdir[seqdirpos], seqname))
               Sys.sleep(2*delay)
               .newround()
               next
            }

            ################################################################

            ### adding / editing sequences

            # a to copy the current sequence to add new moves as a new sequence
            # A does the same but starts at the position when A is pressed

            if (.iskey(click, c("addnewseq", "addnewseqatpos"))) {

               if (unflip) {
                  flip <- !flip
                  unflip <- FALSE
                  list2env(.doflip(sub, pos, flip), envir=environment())
                  dev.hold()
                  .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
                  dev.flush()
               }

               k1A <- FALSE

               if (mode == "add") {
                  if (k == 1) {
                     sel <- 1
                     sub <- dat[[sel]]
                     seqname <- files[sel]
                     seqnum <- which(seqname == files.all)
                     score <- 100
                     rounds <- 0L
                     totalmoves <- nrow(sub$moves)
                     flip <- sub$flip
                     if (.iskey(click, "addnewseqatpos"))
                        k1A <- TRUE
                     click <- shortcuts$key[shortcuts$purpose=="addnewseq"][1]
                  } else {
                     if (filename == "")
                        next
                     sel <- grep(filename, files.all)
                     if (length(sel) == 0L)
                        next
                     sub <- dat.all[[sel]]
                     seqname <- files.all[sel]
                     seqnum <- which(seqname == files.all)
                     score <- 100
                     rounds <- 0L
                     totalmoves <- nrow(sub$moves)
                     flip <- sub$flip
                     if (.iskey(click, "addnewseqatpos"))
                        k1A <- TRUE
                     click <- shortcuts$key[shortcuts$purpose=="addnewseq"][1]
                  }
               }

               if (mode %in% c("play","analysis")) # in play/analysis mode, always use A
                  click <- shortcuts$key[shortcuts$purpose=="addnewseqatpos"][1]

               mode <- oldmode <- "add"
               assign("mode", mode, envir=.chesstrainer)

               sub$player     <- NULL
               sub$commentend <- NULL # TODO: move commentend to last comment?
               sub$symbolend  <- NULL
               sub$endmoves   <- NULL
               sub$testend    <- NULL
               sub$tags       <- NULL

               .texttop("")

               if (.iskey(click, "addnewseqatpos")) {

                  # when 'A' is pressed at the start position sub$pos, then i is 1
                  # and sub$moves has 0 rows, so we need to skip the following step

                  if (nrow(sub$moves) > 0L)
                     sub$moves <- sub$moves[seq_len(i-1L),,drop=FALSE]

                  .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), flip=flip)
                  circles <- matrix(nrow=0, ncol=2)
                  arrows  <- matrix(nrow=0, ncol=4)
                  harrows <- matrix(nrow=0, ncol=4)
                  evalvals <- NULL

                  .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)

               } else {

                  if (is.null(sub$pos)) {
                     pos <- start.pos
                     sidetoplay <- "w"
                  } else {
                     pos <- sub$pos
                     starteval <- attr(pos,"starteval")
                     if (flip) {
                        piece <- pos[9-sub$moves$x1[1], 9-sub$moves$y1[1]]
                     } else {
                        piece <- pos[sub$moves$x1[1], sub$moves$y1[1]]
                     }
                     sidetoplay <- ifelse(startsWith(piece, "W"), "w", "b")
                  }

                  dev.hold()
                  .drawboard(pos, flip=flip)
                  .drawcheck(pos, flip=flip)
                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i=1L, totalmoves, selmode, k, seqno)
                  dev.flush()
                  circles <- matrix(nrow=0, ncol=2)
                  arrows  <- matrix(nrow=0, ncol=4)
                  harrows <- matrix(nrow=0, ncol=4)
                  evalvals <- NULL

                  if (!identical(sub$moves$comment[1], ""))
                     .texttop(sub$moves$comment[1])

                  Sys.sleep(delay)

                  sidetoplaystart <- sidetoplay

                  if (k1A) {
                     i <- 1L
                     show <- sub$moves$show[i]
                     glyph <- ""
                     assign("x2y2", c(NA,NA), envir=.chesstrainer)
                  } else {
                     for (i in 1:nrow(sub$moves)) {
                        pos <- .updateboard(pos, move=sub$moves[i,1:6], flip=flip, autoprom=TRUE)
                        if (identical(sub$moves$comment[i], "") && !identical(sub$moves$comment[i-1L], "")) {
                           .texttop(sub$moves$comment[i-1L])
                        } else {
                           .texttop(sub$moves$comment[i])
                        }
                        .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
                        .drawevalbar(sub$moves$eval[i], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
                        sidetoplay <- ifelse(sidetoplay == "w", "b", "w")
                        opening <- .findopening(sub$moves[seq_len(i),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening=opening, openings=openings, posnull=is.null(sub$pos))
                        Sys.sleep(delay)
                     }
                     i <- i + 1L
                     show <- FALSE
                     glyph <- sub$moves$glyph[i-1L]
                  }

               }

               .drawglyph(glyph)
               .textbot(show=show, showcomp=showcomp, i=i, totalmoves=totalmoves, onlyshow=TRUE, onlyi=TRUE)
               #opening <- .findopening(sub$moves[seq_len(i-1L),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening="", openings=openings, posnull=is.null(sub$pos))
               if (timed)
                  .drawtimer(clear=TRUE)
               sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
               fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
               res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
               evalval  <- res.sf$eval[1:multipv1]
               bestmove <- res.sf$bestmove[1:multipv1]
               #bestmove[.is.null(bestmove)] <- ""
               matetype <- res.sf$matetype
               sfproc   <- res.sf$sfproc
               sfrun    <- res.sf$sfrun
               if (contanalysis && identical(matetype, "none")) {
                  tmp <- .showbestmove(pos, flip, sidetoplay, sidetoplaystart, i, circles, arrows, harrows, glyph, bestmove, evalval, hintdepth, sfproc, sfrun, depth1, multipv1)
                  harrows  <- tmp$harrows
                  evalvals <- tmp$evalvals
               }
               .drawdepth(showeval[[mode]])
               if (contliquery && identical(matetype, "none"))
                  .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
               next

            }

            # 0 to make the current position the starting position (only in add mode)

            if (mode == "add" && .iskey(click, "makestartpos")) {
               if (!.is.start.pos(pos)) {
                  .texttop(.text("setposstart"), sleep=1)
                  if (i >= 2L && !is.na(sub$moves$eval[i-1L]))
                     starteval <- sub$moves$eval[i-1L]
                  i <- 1L
                  comment <- ""
                  sub$moves <- sub$moves[numeric(0),]
                  sub$pos <- pos
                  if (!is.na(starteval))
                     attr(sub$pos, "starteval") <- starteval
                  .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
                  sidetoplaystart <- sidetoplay
                  savpos <- pos
               }
               next
            }

            # f to flip the board

            if (.iskey(click, "flip")) {
               flip <- !flip
               circles <- matrix(nrow=0, ncol=2)
               arrows  <- matrix(nrow=0, ncol=4)
               harrows <- matrix(nrow=0, ncol=4)
               glyph   <- ""
               evalvals <- NULL
               list2env(.doflip(sub, pos, flip), envir=environment())
               if (mode == "test")
                  unflip <- !unflip
               dev.hold()
               .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
               dev.flush()
               .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               next
            }

            # z to switch show moves on/off (only in add mode)

            if (mode == "add" && .iskey(click, "show")) {
               show <- !show
               .texttop(.text("showmoves", show), sleep=0.75)
               .textbot(show, showcomp, onlyshow=TRUE)
               next
            }

            # Z to switch show computer moves on/off (only in add mode)

            if (mode == "add" && .iskey(click, "showcomp")) {
               showcomp <- !showcomp
               .texttop(.text("showmovescomp", showcomp), sleep=1)
               .textbot(show, showcomp, onlyshow=TRUE)
               next
            }

            # c to add a comment to the current move (only in add mode)

            if (mode == "add" && .iskey(click, "comment")) {
               eval(expr=switch1)
               comment <- readline(prompt=style_bold(.text("comment")))
               eval(expr=switch2)
               .texttop(comment)
               next
            }

            # !, @, #, and $ to add glyphs (exclamation marks, question marks, other)

            if (.iskey(click, c("glyph!", "glyph@", "glyph#", "glyph$"))) {
               if (i == 1 || identical(.get("x2y2"), c(NA,NA)))
                  next
               dev.hold()
               glyphs1 <- c("\U000025A1", "\U000025B3", "\U00002191", "\U00002191\U00002191")
               glyphs2 <- c("=", "\U00002A72", "\U000000B1", "\U0000002B\U00002212", "\U00002A71", "\U00002213", "\U00002212\U0000002B", "\U0000221E")
               matchglyph1 <- glyph == glyphs1
               matchglyph2 <- glyph == glyphs2
               if (.iskey(click, "glyph#")) {
                  if (any(matchglyph1)) {
                     matchglyph1 <- which(matchglyph1)
                     if (matchglyph1 == length(glyphs1)) {
                        .rmannot(pos, circles=circles, arrows=arrows, glyph=glyph, flip=flip, hold=FALSE)
                        glyph <- ""
                        .drawannot(circles=circles, arrows=arrows, glyph=glyph)
                     } else {
                        matchglyph1 <- matchglyph1 + 1
                        glyph <- glyphs1[matchglyph1]
                     }
                  } else {
                     glyph <- glyphs1[1]
                  }
               }
               if (.iskey(click, "glyph$")) {
                  if (any(matchglyph2)) {
                     matchglyph2 <- which(matchglyph2)
                     if (matchglyph2 == length(glyphs2)) {
                        .rmannot(pos, circles=circles, arrows=arrows, glyph=glyph, flip=flip, hold=FALSE)
                        glyph <- ""
                        .drawannot(circles=circles, arrows=arrows, glyph=glyph)
                     } else {
                        matchglyph2 <- matchglyph2 + 1
                        glyph <- glyphs2[matchglyph2]
                     }
                  } else {
                     glyph <- glyphs2[1]
                  }
               }
               if (.iskey(click, c("glyph!","glyph@"))) {
                  if (any(matchglyph1) || any(matchglyph2))
                     glyph <- ""
                  glyphchar <- ifelse(.iskey(click, "glyph!"), "!", "?")
                  if (nchar(glyph) == 0L) {
                     glyph <- glyphchar
                  } else if (nchar(glyph) == 1L) {
                     glyph <- paste0(glyph, glyphchar, collapse="")
                  } else {
                     .rmannot(pos, circles=circles, arrows=arrows, glyph=glyph, flip=flip, hold=FALSE)
                     glyph <- ""
                     .drawannot(circles=circles, arrows=arrows, glyph=glyph)
                  }
               }
               .drawglyph(glyph)
               dev.flush()
               sub$moves$glyph[i-1L] <- glyph
               if (!is.null(sub$endmoves))
                  sub$endmoves$glyph[nrow(sub$endmoves)] <- glyph
               next
            }

            # e to edit the comments using prompts

            if (.iskey(click, "editcomments")) {
               tmp <- sub
               eval(expr=switch1)
               sub <- .editseq(sub)
               eval(expr=switch2)
               if (mode == "test" && !identical(tmp, sub)) {
                  if (unflip)
                     list2env(.doflip(sub, pos, !flip), envir=environment())
                  saveRDS(sub, file=file.path(seqdir[seqdirpos], seqname))
                  if (unflip)
                     list2env(.doflip(sub, pos, flip), envir=environment())
               }
               .texttop(sub$moves$comment[i-1L])
               next
            }

            # E to edit sub$moves using edit()

            if (advanced && .iskey(click, "editmoves")) {
               tmp <- sub
               sub$moves <- edit(sub$moves)
               sub$moves$comment[is.na(sub$moves$comment)] <- ""
               sub$moves$circles[is.na(sub$moves$circles)] <- ""
               sub$moves$arrows[is.na(sub$moves$arrows)] <- ""
               sub$moves$glyph[is.na(sub$moves$glyph)] <- ""
               sub$moves$nextseq[is.na(sub$moves$nextseq)] <- ""
               if (mode == "test" && !identical(tmp, sub)) {
                  if (unflip)
                     list2env(.doflip(sub, pos, !flip), envir=environment())
                  saveRDS(sub, file=file.path(seqdir[seqdirpos], seqname))
                  if (unflip)
                     list2env(.doflip(sub, pos, flip), envir=environment())
               }
               next
            }

            # ctrl-e to edit sub$endmoves using prompts

            if (advanced && mode == "add" && .iskey(click, "editendmoves")) {
               if (is.null(sub$endmoves)) {
                  .texttop(.text("noendmoves"), sleep=1.5)
                  next
               }
               tmp <- sub
               eval(expr=switch1)
               sub$endmoves <- .editendmoves(sub$endmoves)
               eval(expr=switch2)
               if (mode == "test" && !identical(tmp, sub)) {
                  if (unflip)
                     list2env(.doflip(sub, pos, !flip), envir=environment())
                  saveRDS(sub, file=file.path(seqdir[seqdirpos], seqname))
                  if (unflip)
                     list2env(.doflip(sub, pos, flip), envir=environment())
               }
               next
            }

            # s to save the sequence (in add mode)

            if (mode == "add" && .iskey(click, "saveseq")) {
               if (all(sub$moves$show) && is.null(sub$testend)) {
                  .texttop(.text("allmovesshown"), sleep=1.5)
                  next
               }
               if (nrow(sub$moves) != (i-1L)) {
                  .texttop(.text("notatend"), sleep=1)
                  next
               }
               eval(expr=switch1)
               .texttop(.text("saveseq"), assign=FALSE)
               if (nrow(sub$moves) > 0L) {
                  seqident <- sapply(dat.all, function(x) identical(sub$moves[1:5], x$moves[1:5]) && identical(sub$pos, x$pos))
                  if (any(seqident))
                     cat(.text("seqexists", files.all[which(seqident)[1]]))
               }
               # if there are circles/arrows at the end of a sequence, save these to the sequence file (as symbolend)
               circlesvar <- ""
               arrowsvar  <- ""
               # add startfen to the sequence
               if (is.null(sub$pos)) {
                  startpos <- start.pos
               } else {
                  startpos <- sub$pos
               }
               sub$startfen <- .genfen(startpos, flip=flip, sidetoplay=sidetoplaystart, sidetoplaystart=sidetoplaystart, i=1)
               if (is.null(sub$commentend) && !identical(comment, ""))
                  sub$commentend <- comment
               if (nrow(circles) >= 1L)
                  circlesvar <- paste0(apply(circles, 1, function(x) paste0("(",x[1],",",x[2],")")), collapse=";")
               if (nrow(arrows) >= 1L)
                  arrowsvar <- paste0(apply(arrows, 1, function(x) paste0("(",x[1],",",x[2],",",x[3],",",x[4],")")), collapse=";")
               if (nrow(circles) >= 1L || nrow(arrows) >= 1L) {
                  symbolend <- data.frame(circles=circlesvar, arrows=arrowsvar)
                  sub$symbolend <- symbolend
               }
               filename <- readline(prompt=style_bold(.text("filename")))
               if (identical(filename, "")) {
                  eval(expr=switch2)
                  .texttop(onlylast=TRUE)
                  next
               }
               filename <- sub("\\.rds$", "", filename) # strip .rds from the end of the filename
               filenamefull <- file.path(seqdir[seqdirpos], paste0(filename, ".rds"))
               dosave <- TRUE
               if (file.exists(filenamefull)) {
                  dosave <- FALSE
                  overwrite <- readline(prompt=style_bold(.text("rlyoverwrite")))
                  if (.confirm(overwrite)) {
                     cat(.text("overwrite"))
                     dosave <- TRUE
                  }
               }
               if (dosave) {
                  if (!is.null(sub$endmoves) && nrow(sub$endmoves) == 1L) # if sub$endmoves has only a single entry, remove it since it is superfluous
                     sub$endmoves <- NULL
                  if (isFALSE(sub$testend)) # remove sub$testend if it is FALSE
                     sub$testend <- NULL
                  if (any(sub$moves$nextseq != "")) { # move any nextseq entries to the very last move
                     tmp <- .last(sub$moves$nextseq[sub$moves$nextseq != ""])
                     sub$moves$nextseq <- ""
                     sub$moves$nextseq[length(sub$moves$nextseq)] <- tmp
                  }
                  saveRDS(sub, file=filenamefull)
                  playsound(system.file("sounds", "complete.ogg", package="chesstrainer"))
                  .newround(seqno1=TRUE)
               }
               eval(expr=switch2)
               next
            }

            # b to start the board editor (in add, play, and analysis mode)

            if (mode %in% c("add","play","analysis") && .iskey(click, "boardeditor")) {
               out <- .boardeditor(pos, flip, sidetoplay)
               pos <- out$pos
               colnames(pos) <- LETTERS[1:8]
               rownames(pos) <- 1:8
               flip <- out$flip
               sidetoplay <- out$sidetoplay
               i <- 1L
               sideindicator <- NA
               showcomp <- TRUE
               # show is FALSE unless the next move is made by the opposite side
               if (flip) {
                  show <- sidetoplay == "w"
               } else {
                  show <- sidetoplay == "s"
               }
               sidetoplaystart <- sidetoplay
               comment <- ""
               opening <- ""
               evalval <- NA_real_
               circles <- matrix(nrow=0, ncol=2)
               arrows  <- matrix(nrow=0, ncol=4)
               harrows <- matrix(nrow=0, ncol=4)
               glyph   <- ""
               .texttop("")
               assign("x2y2", c(NA,NA), envir=.chesstrainer)
               evalvals <- NULL
               sub$moves <- sub$moves[numeric(0),]
               sub$flip <- flip
               dev.hold()
               .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
               dev.flush()
               if (!.is.start.pos(pos))
                  sub$pos <- pos
               fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
               res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
               evalval  <- res.sf$eval[1:multipv1]
               bestmove <- res.sf$bestmove[1:multipv1]
               #bestmove[.is.null(bestmove)] <- ""
               matetype <- res.sf$matetype
               sfproc   <- res.sf$sfproc
               sfrun    <- res.sf$sfrun
               if (!is.na(evalval[1]))
                  starteval <- evalval[1]
               if (!.is.start.pos(pos) && !is.na(evalval[1]))
                  attr(sub$pos, "starteval") <- starteval
               .drawevalbar(starteval, i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               if (mode %in% c("add","analysis") && contanalysis && identical(matetype, "none")) {
                  tmp <- .showbestmove(pos, flip, sidetoplay, sidetoplaystart, i, circles, arrows, harrows, glyph, bestmove, evalval, hintdepth, sfproc, sfrun, depth1, multipv1)
                  harrows  <- tmp$harrows
                  evalvals <- tmp$evalvals
               }
               .drawdepth(showeval[[mode]])
               if (contliquery && identical(matetype, "none"))
                  .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
               if (verbose)
                  print(pos)
               next
            }

            # ctrl-a to add an end move

            if (advanced && mode == "add" && .iskey(click, "addendmove")) {
               if (i == 1 || flip && sidetoplay == "b" || !flip && sidetoplay == "w")
                  next
               if (is.null(sub$endmoves)) {
                  .texttop(.text("addnewendmove"), sleep=0.75)
                  sub$endmoves <- sub$moves[i-1L,,drop=FALSE] # if not null, then the move is added at [e]
               } else {
                  .texttop(.text("addnewendmove"), sleep=0.25)
               }
               dev.hold()
               .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), glyph=glyph, flip=flip, hold=FALSE)
               circles <- matrix(nrow=0, ncol=2)
               arrows  <- matrix(nrow=0, ncol=4)
               harrows <- matrix(nrow=0, ncol=4)
               glyph   <- ""
               opening <- ""
               evalvals <- NULL
               .rmcheck(pos, flip=flip)
               posold <- pos
               if (is.null(sub$pos)) {
                  pos <- start.pos
               } else {
                  pos <- sub$pos
                  starteval <- attr(pos,"starteval")
               }
               neweval <- starteval
               sidetoplay <- sidetoplaystart
               comment <- sub$moves$comment[i-1L]
               if (i == 2L) {
                  i <- 1L
               } else {
                  i <- i - 1L
                  neweval <- sub$moves$eval[i-1L]
                  for (i in seq_len(i-1L)) {
                     pos <- .updateboard(pos, move=sub$moves[i,1:6], flip=flip, autoprom=TRUE, draw=FALSE)
                     sidetoplay <- ifelse(sidetoplay == "w", "b", "w")
                     opening <- .findopening(sub$moves[seq_len(i),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening=opening, openings=openings, posnull=is.null(sub$pos), draw=FALSE)
                  }
                  i <- i + 1L
               }
               .redrawpos(pos, posold, flip=flip)
               .texttop(sub$moves$comment[i])
               circles <- .parseannot(sub$moves$circles[i], cols=2)
               arrows  <- .parseannot(sub$moves$arrows[i], cols=4)
               glyph   <- sub$moves$glyph[i-1L]
               .drawannot(circles=circles, arrows=arrows, glyph=glyph)
               .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
               sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
               .textbot(opening=opening, onlyeco=TRUE)
               dev.flush()
               playsound(system.file("sounds", "move.ogg", package="chesstrainer"))
               .drawevalbar(neweval, i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
               res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
               evalval  <- res.sf$eval[1:multipv1]
               bestmove <- res.sf$bestmove[1:multipv1]
               #bestmove[.is.null(bestmove)] <- ""
               matetype <- res.sf$matetype
               sfproc   <- res.sf$sfproc
               sfrun    <- res.sf$sfrun
               if (contanalysis && identical(matetype, "none")) {
                  tmp <- .showbestmove(pos, flip, sidetoplay, sidetoplaystart, i, circles, arrows, harrows, glyph, bestmove, evalval, hintdepth, sfproc, sfrun, depth1, multipv1)
                  harrows  <- tmp$harrows
                  evalvals <- tmp$evalvals
               }
               .drawdepth(showeval[[mode]])
               if (contliquery && identical(matetype, "none"))
                  .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc, showout=mode!="play")
               next
            }

            # ctrl-t to run test at the end of the sequence

            if (advanced && mode == "add" && .iskey(click, "testend")) {
               if (is.null(sub$testend) || isFALSE(sub$testend)) {
                  sub$testend <- TRUE
                  .texttop(.text("testend", sub$testend), sleep=1)
                  eval(expr=switch1)
                  sub$commentend <- readline(prompt=style_bold(.text("testprompt")))
                  .texttop(sub$commentend)
                  eval(expr=switch2)
               } else {
                  .texttop(.text("testend", FALSE), sleep=1)
                  sub$commentend <- NULL
                  sub$testend <- NULL
               }
               next
            }

            ################################################################

            ### toggles and keys related to getting position evaluations and Lichess queries

            # H to do a deep evaluation (in add, play, and analysis mode) and show the best move(s)

            if (mode %in% c("add","play","analysis") && .iskey(click, "bestmovedeep")) {
               if (!sfrun) {
                  .texttop(.text("nomovewoutsf"), sleep=1.5)
                  next
               }
               fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
               res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth2, fen=fen, progbar=TRUE, playsound=TRUE, isdeep=TRUE, usecloud=FALSE,
                                  objfordeep=list(pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i,
                                                  circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hintdepth=hintdepth, multipv2=multipv2,
                                                  starteval=starteval, showeval=showeval[[mode]]))
               evalval  <- res.sf$eval[1:multipv2]
               bestmove <- res.sf$bestmove[1:multipv2]
               #bestmove[.is.null(bestmove)] <- ""
               matetype <- res.sf$matetype
               sfproc   <- res.sf$sfproc
               sfrun    <- res.sf$sfrun
               if (!is.null(res.sf$harrows))
                  harrows  <- res.sf$harrows
               if (i > 1) {
                  sub$moves$eval[i-1L] <- evalval[1]
               } else {
                  if (!is.null(sub$pos)) {
                     starteval <- evalval[1]
                     attr(sub$pos, "starteval") <- starteval
                  }
               }
               .drawevalbar(evalval[[1]], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               click <- shortcuts$key[shortcuts$purpose=="bestmovefast"][1]
            }

            # L to get the Lichess cloud evaluation of the current position and show the best move(s)

            if (mode %in% c("add","play","analysis") && .iskey(click, "bestmoveli")) {
               if (!isonline) {
                  .texttop(.text("nointqueryli"), sleep=2)
                  next
               }
               fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
               res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth2, fen=fen, progbar=TRUE, playsound=TRUE, isdeep=TRUE, usecloud=TRUE,
                                  objfordeep=list(pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i,
                                                  circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hintdepth=hintdepth, multipv2=multipv2,
                                                  starteval=starteval, showeval=showeval[[mode]]))
               evalval  <- res.sf$eval[1:multipv2]
               bestmove <- res.sf$bestmove[1:multipv2]
               bestmove[.is.null(bestmove)] <- "" # just in case there are fewer variations than multipv2
               matetype <- res.sf$matetype
               sfproc   <- res.sf$sfproc
               sfrun    <- res.sf$sfrun
               if (!is.null(res.sf$harrows))
                  harrows  <- res.sf$harrows
               if (i > 1) {
                  sub$moves$eval[i-1L] <- evalval[1]
               } else {
                  if (!is.null(sub$pos)) {
                     starteval <- evalval[1]
                     attr(sub$pos, "starteval") <- starteval
                  }
               }
               .drawevalbar(evalval[[1]], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               click <- shortcuts$key[shortcuts$purpose=="bestmovefast"][1]
            }

            # h to get a hint (in test mode)

            if (mode == "test" && .iskey(click, "givehint")) {
               if (!givehint1) {
                  hintx1 <- sub$moves$x1[i]
                  hinty1 <- sub$moves$y1[i]
                  .addrect(hintx1, hinty1, col=.get("col.hint"))
                  score <- min(100, score + adjusthint)
                  givehint1 <- TRUE
                  mistake <- TRUE
               } else {
                  if (!givehint2) {
                     hintx2 <- sub$moves$x2[i]
                     hinty2 <- sub$moves$y2[i]
                     .addrect(hintx2, hinty2, col=.get("col.hint"))
                     score <- min(100, score + adjusthint)
                     givehint2 <- TRUE
                  }
               }
               .textbot(score=score, onlyscore=TRUE)
               next
            }

            # h to show the best move(s) (in add/play/analysis mode)

            if (mode %in% c("add","play","analysis") && .iskey(click, "bestmovefast")) {
               tmp <- .showbestmove(pos, flip, sidetoplay, sidetoplaystart, i, circles, arrows, harrows, glyph, bestmove, evalval, hintdepth, sfproc, sfrun, depth1, multipv1)
               harrows  <- tmp$harrows
               evalvals <- tmp$evalvals
               .drawdepth(showeval[[mode]])
               # recalculate after showing the best move (not done at the moment)
               #res.sf   <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
               #evalval  <- res.sf$eval[1:multipv1]
               #bestmove <- res.sf$bestmove[1:multipv1]
               #bestmove[.is.null(bestmove)] <- ""
               #matetype <- res.sf$matetype
               #sfproc   <- res.sf$sfproc
               #sfrun    <- res.sf$sfrun
               next
            }

            # y to toggle continuous analysis on/off (only in add and analysis mode)

            if (mode %in% c("add","analysis") && .iskey(click, "contanalysis")) {
               if (!sfrun) {
                  .texttop(.text("nomovewoutsf"), sleep=1.5)
                  contanalysis <- FALSE
                  settings$contanalysis <- contanalysis
                  saveRDS(settings, file=file.path(configdir, "settings.rds"))
                  next
               }
               contanalysis <- !contanalysis
               .texttop(.text("contanalysis", contanalysis), sleep=1, showlast=FALSE)
               settings$contanalysis <- contanalysis
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               dev.hold()
               if (contanalysis) {
                  tmp <- .showbestmove(pos, flip, sidetoplay, sidetoplaystart, i, circles, arrows, harrows, glyph, bestmove, evalval, hintdepth, sfproc, sfrun, depth1, multipv1)
                  harrows  <- tmp$harrows
                  evalvals <- tmp$evalvals
                  .drawdepth(showeval[[mode]])
               } else {
                  .texttop("")
                  .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), glyph=glyph, flip=flip, hold=FALSE)
                  harrows <- matrix(nrow=0, ncol=4)
                  .drawannot(circles=circles, arrows=arrows, glyph=glyph)
               }
               dev.flush()
               next
            }

            # i to query the Lichess opening database for the current position

            if (.iskey(click, "liquery")) {
               .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
               next
            }

            # Y to toggle continuous querying of the Lichess opening database on/off

            if (.iskey(click, "contliquery")) {
               if (is.null(token) || token == "") {
                  .texttop(.text("needtoken"), sleep=2)
                  next
               }
               if (!isonline) {
                  .texttop(.text("nointqueryli"), sleep=2)
                  next
               }
               contliquery <- !contliquery
               assign("contliquery", contliquery, envir=.chesstrainer)
               .texttop(.text("contliquery", contliquery), sleep=1)
               settings$contliquery <- contliquery
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               if (mode == "play")
                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
               if (contliquery) {
                  .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc, showout=mode!="test", showlibar=mode!="test")
               } else {
                  .drawlibar(clear=TRUE)
               }
               next
            }

            # ctrl-h to toggle usesfcache

            if (.iskey(click, "usesfcache")) {
               usesfcache <- !usesfcache
               .texttop(.text("usesfcache", usesfcache), sleep=1.5)
               assign("usesfcache", usesfcache, envir=.chesstrainer)
               settings$usesfcache <- usesfcache
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            # ctrl-i to toggle uselicache

            if (.iskey(click, "uselicache")) {
               uselicache <- !uselicache
               .texttop(.text("uselicache", uselicache), sleep=1.5)
               assign("uselicache", uselicache, envir=.chesstrainer)
               settings$uselicache <- uselicache
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            ################################################################

            ### toggles and keys related to adjusting settings

            # ^ (or 6) to edit the exponent value

            if (.iskey(click, "expval")) {
               expvalold <- expval
               expval <- .setexpval(expval)
               dev.hold()
               .redrawpos(pos, flip=flip)
               .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
               dev.flush()
               if (expvalold != expval) {
                  settings$expval <- expval
                  saveRDS(settings, file=file.path(configdir, "settings.rds"))
                  .newround()
               }
               next
            }

            # W to switch wait on/off

            if (.iskey(click, "wait")) {
               wait <- !wait
               .texttop(.text("waitonoff", wait), sleep=0.75)
               settings$wait <- wait
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            # -/= to decrease/increase the time between moves

            if (.iskey(click, c("delay-", "delay+"))) {
               if (.iskey(click, "delay-")) {
                  delay <- max(0, delay - 0.05)
               } else {
                  delay <- min(2, delay + 0.05)
               }
               .texttop(.text("delaytime", .fmtx(delay, digits=2)), sleep=0.5)
               settings$delay <- delay
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            # _/+ to decrease/increase the sound volume

            if (.iskey(click, c("volume-", "volume+"))) {
               if (.iskey(click, "volume-")) {
                  volume <- round(max(0, volume - 25))
               } else {
                  volume <- round(min(100, volume + 25))
               }
               assign("volume", volume, envir=.chesstrainer)
               playsound(system.file("sounds", "move.ogg", package="chesstrainer"))
               .texttop(paste0(.text("volumeadj", volume), "%"), sleep=0.5)
               settings$volume <- volume
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            # ctrl--/ctrl-= to decrease/increase the margin width

            if (.iskey(click, c("margin-", "margin+"))) {
               if (.iskey(click, "margin-")) {
                  mar <- pmax(1, mar - 0.5)
               } else {
                  mar <- mar + 0.5
               }
               assign("mar", mar, envir=.chesstrainer)
               .texttop(.text("maradj", mar), sleep=0.75)
               dev.hold()
               .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
               .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
               assign("evalsteps", 2, envir=.chesstrainer)
               .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               .drawlibar(.get("lasttotals"), flip=flip)
               assign("evalsteps", .get("evalsteps"), envir=.chesstrainer)
               dev.flush()
               settings$mar <- mar
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            # ctrl-L to toggle the language

            if (.iskey(click, "language")) {
               if (lang == "de") {
                  lang <- "en"
               } else {
                  lang <- "de"
               }
               assign("lang", lang, envir=.chesstrainer)
               .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
               .texttop(.text("lang"), sleep=0.75)
               settings$lang <- lang
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            # v to toggle the evaluation bar on/off

            if (.iskey(click, "showsfbar")) {
               showeval[[mode]] <- !showeval[[mode]]
               .texttop(.text("eval", showeval[[mode]]), sleep=0.75)
               if (showeval[[mode]]) {
                  .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               } else {
                  .drawevalbar(clear=TRUE)
               }
               settings$showeval <- showeval
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            # V to toggle the Lichess bar on/off

            if (.iskey(click, "showlibar")) {
               showlibar <- !showlibar
               assign("showlibar", showlibar, envir=.chesstrainer)
               .texttop(.text("libar", showlibar), sleep=0.75)
               if (showlibar) {
                  if (contliquery)
                     .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
               } else {
                  .drawlibar(clear=TRUE)
               }
               settings$showlibar <- showlibar
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            # ctrl-v to toggle verbose mode on/off

            if (advanced && .iskey(click, "verbose")) {
               verbose <- !verbose
               if (verbose) {
                  eval(expr=switch1)
                  .printverbose(selected, seqno, filename, lastseq, upsidedown, flip, unflip, replast, nextseq, oldmode, i, seqname, seqnum, score, rounds, totalmoves, show, showcomp, comment, bestmove, starteval, evalval, scoreadd, sidetoplay, givehint1, givehint2, mistake, timetotal, movesplayed, movestoplay, drawcircles, drawarrows, showstartcom, pos)
                  eval(expr=switch2)
               }
               assign("verbose", verbose, envir=.chesstrainer)
               .texttop(.text("verbose", verbose), sleep=0.75)
               next
            }

            # F to toggle flush on/off

            if (advanced && .iskey(click, "flush")) {
               flush <- .get("flush")
               flush <- !flush
               .texttop(.text("flush", flush), sleep=0.75)
               settings$flush <- flush
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               assign("flush", flush, envir=.chesstrainer)
               next
            }

            ################################################################

            ### listing, selecting, deleting, and bookmarking sequences

            # l to list all (selected) sequences

            if (.iskey(click, "listseqs")) {
               eval(expr=switch1)
               .flush()
               .listseqs(mode, k, files, files.all, selected, scores.selected, age.selected, rounds.selected, difficulty.selected, probvals.selected, seqname)
               eval(expr=switch2)
               next
            }

            # < to bookmark a sequence (in add mode, last saved sequence; in test mode, current sequence)

            if (mode %in% c("add","test") && .iskey(click, "addbookmark")) {
               bookmark <- ""
               if (mode == "add") {
                  if (filename != "")
                     bookmark <- paste0(filename, ".rds")
               } else {
                  bookmark <- seqname
               }
               if (bookmark != "") {
                  if (file.exists(file.path(seqdir[seqdirpos], ".bookmarks"))) {
                     tmp <- try(read.table(file.path(seqdir[seqdirpos], ".bookmarks"), header=FALSE), silent=TRUE) # if .bookmarks is empty, get an error
                     if (inherits(tmp, "try-error")) {
                        bookmarks <- bookmark
                     } else {
                        bookmarks <- unique(c(bookmark, tmp[[1]])) # add bookmark at front and remove duplicates
                        bookmarks <- bookmarks[is.element(bookmarks, list.files(seqdir[seqdirpos], pattern="\\.rds$"))] # keep only existing bookmarks
                     }
                  } else {
                     bookmarks <- bookmark
                  }
                  write.table(data.frame(bookmarks), file=file.path(seqdir[seqdirpos], ".bookmarks"), col.names=FALSE, row.names=FALSE, quote=FALSE)
                  .texttop(.text("bookmarked", sub("\\.rds$", "", bookmark)), sleep=1.5)
               }
               next
            }

            # > to select / manage bookmarks

            if (.iskey(click, "bookmarks")) {
               tmp <- .bookmarks(seqdir, seqdirpos, pagebookmarks) # returns NA if bookmark screen was not draw
               bookmark <- tmp$bookmark
               if (isTRUE(bookmark != "")) { # only TRUE if bookmark is neither NA nor ""
                  proc.start <- proc.time()[[3]]
                  selected <- grepl(bookmark, files.all)
                  selected <- list.files(seqdir[seqdirpos], pattern="\\.rds$")[selected]
                  while (proc.time()[[3]] - proc.start <= 0.4)
                     Sys.sleep(0.05)
                  mode <- oldmode <- "add"
                  assign("mode", mode, envir=.chesstrainer)
                  .newround(seqno1=TRUE)
               } else {
                  if (isTRUE(bookmark == "")) {
                     dev.hold()
                     .redrawpos(pos, flip=flip)
                     .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
                     dev.flush()
                  }
                  # note: if 'bookmark' is NA, then we don't need to redraw, because nothing has been drawn by .bookmarks()
               }
               if (!identical(pagebookmarks, tmp$page)) {
                  pagebookmarks <- tmp$page
                  settings$pagebookmarks <- pagesavesearch
                  saveRDS(settings, file=file.path(configdir, "settings.rds"))
               }
               next
            }

            # ctrl-f to print and copy the FEN to the clipboard

            if (.iskey(click, "copyfen")) {
               eval(expr=switch1)
               fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
               cat(style_bold("FEN:"), fen, "\n")
               eval(expr=switch2)
               clipr::write_clip(fen, object_type="character")
               .texttop(.text("copyfen"), sleep=0.75)
               next
            }

            # ctrl-c to print and copy the sequence name to the clipboard

            if (.iskey(click, "copyseqname")) {

               tmp <- NULL

               if (seqname == "") {
                  if (length(selected) == 1L) {
                     # in case a single sequence is selected, copy the name of it
                     tmp <- selected
                     seqnum  <- which(selected == files.all)
                  } else {
                     # otherwise use 'filename'
                     if (filename != "") {
                        tmp <- filename
                        seqnum <- grep(filename, files.all)
                     }
                  }
               } else {
                  tmp <- seqname
                  seqnum  <- which(seqname == files.all)
               }

               if (!is.null(tmp)) {
                  eval(expr=switch1)
                  cat(seqnum, " ", tmp, "\n")
                  tmp <- sub("\\.rds$", "", tmp) # strip .rds from the end of the filename
                  clipr::write_clip(tmp, object_type="character")
                  eval(expr=switch2)
               }

               next

            }

            # ctrl-d to delete the current sequence (only in test mode)

            if (mode == "test" && .iskey(click, "delseq")) {
               .texttop(.text("rlydelseq"), assign=FALSE)
               answer <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onKeybd=.keyfun)
               answer <- .confirm(answer)
               if (answer) {
                  .texttop(.text("delseq"), sleep=1, showlast=FALSE)
                  file.remove(file.path(seqdir[seqdirpos], seqname))
                  .newround(seqno1=TRUE)
               } else {
                  .texttop(onlylast=TRUE)
               }
               next
            }

            # , to save/select searches

            if (.iskey(click, "saveselsearch")) {

               tmp <- .searchterms(seqdir, seqdirpos, cursearchterm=searchtermfull, pagesavesearch=pagesavesearch)

               if (is.null(tmp))
                  next

               if (!identical(searchshow, tmp$searchshow)) {
                  searchshow <- tmp$searchshow
                  assign("searchshow", searchshow, envir=.chesstrainer)
                  settings$searchshow <- searchshow
                  saveRDS(settings, file=file.path(configdir, "settings.rds"))
               }

               if (!identical(pagesavesearch, tmp$page)) {
                  pagesavesearch <- tmp$page
                  settings$pagesavesearch <- pagesavesearch
                  saveRDS(settings, file=file.path(configdir, "settings.rds"))
               }

               if (tmp$searchterm != "") {
                  proc.start <- proc.time()[[3]]
                  while (proc.time()[[3]] - proc.start <= 0.4)
                     Sys.sleep(0.05)
               }

               dev.hold()
               .redrawpos(pos, flip=flip)
               .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
               dev.flush()

               if (tmp$searchterm == "") {
                  next
               } else {
                  searchterm <- tmp$searchterm
                  click <- shortcuts$key[shortcuts$purpose=="searchseqs"][1]
                  issavedsearch <- TRUE
               }

            }

            # / to select one or more sequences, . to select the last saved sequence, | to search/show sequences based on their filename without selecting them

            if (.iskey(click, c("searchseqs","selectlast","searchseqsshow"))) {

               if (issavedsearch) {
                  doprompt <- FALSE
                  issavedsearch <- FALSE
               } else {
                  doprompt <- TRUE
               }

               oldsearchterm <- searchterm

               if (.iskey(click, "selectlast")) {
                  if (filename != "") {
                     searchterm <- filename
                     doprompt <- FALSE
                  } else {
                     next
                  }
               }

               eval(expr=switch1)

               if (doprompt) {
                  cat(style_bold(.text("seqsearch")))
                  searchterm <- readline(prompt="")
               }

               # save full searchterm for potential saving

               searchtermfull <- searchterm

               # empty prompt = do nothing

               if (identical(searchterm , "")) {
                  eval(expr=switch2)
                  searchterm <- oldsearchterm
                  next
               }

               # * = select all sequences

               if (identical(searchterm , "*") && !.iskey(click, "searchseqsshow")) {
                  cat(.text("allseqselected"))
                  assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                  selected <- NULL
                  mode <- oldmode <- "add"
                  assign("mode", mode, envir=.chesstrainer)
                  eval(expr=switch2)
                  .newround(seqno1=TRUE)
                  next
               }

               # FEN entered (use piece placement, active color, and castling availability for matching)

               if (grepl("^([rnbqkpRNBQKP1-8]+/){7}[rnbqkpRNBQKP1-8]+ [wb] (-|[KQkq]{1,4}) (-|[a-h][36]) \\d+ \\d+$", searchterm)) {
                  searchterm <- .fenpart(searchterm)
                  seqident <- lapply(dat.all.short, function(x) {
                     if (any(searchterm == x$fenshortall)) {
                        if (searchterm %in% x$fenshortend) {
                           return(rep("",movestoshow))
                        } else {
                           pos <- min(which(searchterm == x$fenshort))
                        }
                        if (san) {
                           nextmoves <- x$sanall[pos-1+c(1:max(1,movestoshow))]
                        } else {
                           nextmoves <- x$moveall[pos-1+c(1:max(1,movestoshow))]
                        }
                        nextmoves[is.na(nextmoves)] <- ""
                        return(nextmoves)
                     } else {
                        return()
                     }
                  })
                  notnull <- !sapply(seqident, is.null)
                  seqident <- seqident[notnull]
                  if (any(notnull)) {
                     .flush()
                     cat(.text("seqsmatchfen"))
                     tab <- data.frame(files.all[notnull])
                     if (movestoshow > 0) {
                        nextmoves <- do.call(rbind, seqident)
                        nextmoves <- .rename(nextmoves)
                        tab <- cbind(tab, nextmoves)
                        colnames(tab) <- c(.text("sequence"), seq(movestoshow))
                     } else {
                        colnames(tab) <- .text("sequence")
                     }
                     rownames(tab) <- which(notnull)
                     .printdf(tab, align=c("l",rep("r",movestoshow)))
                     selmatches <- readline(prompt=style_bold(.text("selmatches")))
                     if (identical(selmatches, "") || .confirm(selmatches)) {
                        cat(.text("selmatchesconfirm", sum(notnull)))
                        selected <- files.all[notnull]
                        mode <- oldmode <- "add"
                        assign("mode", mode, envir=.chesstrainer)
                        assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                        listseqs <- TRUE
                        .newround(seqno1=TRUE)
                     }
                  } else {
                     cat(.text("noseqsfound"))
                  }
                  eval(expr=switch2)
                  next
               }

               # C: ... (or c: or K: or k:) entered (search among the comments)

               if (grepl("^[CcKk]:\\s.*$", searchterm)) {
                  searchterm <- tolower(trimws(strsplit(searchterm, ":", fixed=TRUE)[[1]][2]))
                  seqident <- sapply(dat.all, function(x) any(grepl(searchterm, tolower(c(x$moves$comment, x$commentend, x$commentstart)), fixed=TRUE)))
                  if (any(seqident)) {
                     cat(.text("seqsmatchcomment"))
                     tab <- data.frame(Name=files.all[seqident])
                     tab$Name <- format(tab$Name, justify="left")
                     names(tab)[1] <- ""
                     rownames(tab) <- which(seqident)
                     print(tab, print.gap=2)
                     selmatches <- readline(prompt=style_bold(.text("selmatches")))
                     if (identical(selmatches, "") || .confirm(selmatches)) {
                        cat(.text("selmatchesconfirm", sum(seqident)))
                        selected <- files.all[seqident]
                        mode <- oldmode <- "add"
                        assign("mode", mode, envir=.chesstrainer)
                        assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                        listseqs <- TRUE
                        .newround(seqno1=TRUE)
                     }
                  } else {
                     cat(.text("noseqsfound"))
                  }
                  eval(expr=switch2)
                  next
               }

               # 'mistake/fehler >/</>=/<= value' entered

               tmp <- strcapture(.text("strcapmistake"), searchterm, data.frame(text=character(), sign=character(), days=numeric()))

               if (!is.na(tmp$days)) {
                  cat(.text("selseqmistake", list(tmp$sign, tmp$days)))
                  if (identical(tmp$sign, "="))
                      tmp$sign <- "=="
                  selected <- sapply(dat.all, function(x) {
                     x <- x$player[[player]]
                     if (is.null(x))
                        return(FALSE)
                     x <- rbind(c(date=0, round=0, score=100), x)
                     ismistake <- diff(x$score) >= 0 & x$score[-1] > 5 # TODO: is this right?
                     if (any(ismistake)) {
                        ismistake <- which(ismistake) + 1
                        daysago <- as.numeric(Sys.time() - as.POSIXct(x$date[ismistake]), units="days")
                        if (tmp$sign %in% c("<", "<=")) {
                           return(any(eval(parse(text = paste("daysago", tmp$sign, tmp$days)))))
                        } else {
                           return(all(eval(parse(text = paste("daysago", tmp$sign, tmp$days)))))
                        }
                     } else {
                        return(FALSE)
                     }
                  })
                  selected <- list.files(seqdir[seqdirpos], pattern="\\.rds$")[selected]
                  if (length(selected) == 0L) {
                     cat(.text("noseqsfound"))
                     selected <- NULL
                  } else {
                     cat(.text("numseqfound", length(selected)))
                     mode <- oldmode <- "add"
                     assign("mode", mode, envir=.chesstrainer)
                     assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                     listseqs <- TRUE
                     .newround(seqno1=TRUE)
                  }
                  eval(expr=switch2)
                  next
               }

               # 'number1 - number2' entered

               tmp <- strcapture("^([[:digit:]]+)\\s*-\\s*([[:digit:]]+)$", searchterm, data.frame(seq.lo=integer(), seq.hi=integer()))

               if (!is.na(tmp$seq.lo)) {
                  if (tmp$seq.lo < 1L || tmp$seq.lo > k.all || tmp$seq.hi < tmp$seq.lo || tmp$seq.hi > k.all) {
                     cat(.text("noseqsfound"))
                  } else {
                     cat(.text("selseq12", c(tmp$seq.lo, tmp$seq.hi)))
                     selected <- list.files(seqdir[seqdirpos], pattern="\\.rds$")[tmp$seq.lo:tmp$seq.hi]
                     mode <- oldmode <- "add"
                     assign("mode", mode, envir=.chesstrainer)
                     assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                     listseqs <- TRUE
                     .newround(seqno1=TRUE)
                  }
                  eval(expr=switch2)
                  next
               }

               # 'number' entered

               if (grepl("^[1-9][0-9]*$", searchterm)) {
                  tmp <- as.numeric(searchterm)
                  if (tmp < 1 || tmp > k.all) {
                     cat(.text("noseqfound"))
                  } else {
                     cat(.text("selseq", tmp))
                     selected <- list.files(seqdir[seqdirpos], pattern="\\.rds$")[tmp]
                     mode <- oldmode <- "add"
                     assign("mode", mode, envir=.chesstrainer)
                     assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                     listseqs <- TRUE
                     .newround(seqno1=TRUE)
                  }
                  eval(expr=switch2)
                  next
               }

               # 'score/punkte >/</>=/<= value' entered

               tmp <- strcapture(.text("strcapscore"), searchterm, data.frame(text=character(), sign=character(), cutoff=integer()))

               if (!is.na(tmp$cutoff)) {
                  cat(.text("selseqscore", list(tmp$sign, tmp$cutoff)))
                  if (identical(tmp$sign, "="))
                      tmp$sign <- "=="
                  selected <- eval(parse(text = paste("scores.all", tmp$sign, tmp$cutoff)))
                  selected <- list.files(seqdir[seqdirpos], pattern="\\.rds$")[selected]
                  if (length(selected) == 0L) {
                     cat(.text("noseqsfound"))
                     selected <- NULL
                  } else {
                     cat(.text("numseqfound", length(selected)))
                     mode <- oldmode <- "add"
                     assign("mode", mode, envir=.chesstrainer)
                     assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                     listseqs <- TRUE
                     .newround(seqno1=TRUE)
                  }
                  eval(expr=switch2)
                  next
               }

               # 'rounds/runden >/</>=/<= value' entered

               tmp <- strcapture(.text("strcaprounds"), searchterm, data.frame(text=character(), sign=character(), cutoff=integer()))

               if (!is.na(tmp$cutoff)) {
                  cat(.text("selseqrounds", list(tmp$sign, tmp$cutoff)))
                  if (identical(tmp$sign, "="))
                      tmp$sign <- "=="
                  selected <- eval(parse(text = paste("rounds.all", tmp$sign, tmp$cutoff)))
                  selected <- list.files(seqdir[seqdirpos], pattern="\\.rds$")[selected]
                  if (length(selected) == 0L) {
                     cat(.text("noseqsfound"))
                     selected <- NULL
                  } else {
                     cat(.text("numseqfound", length(selected)))
                     mode <- oldmode <- "add"
                     assign("mode", mode, envir=.chesstrainer)
                     assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                     listseqs <- TRUE
                     .newround(seqno1=TRUE)
                  }
                  eval(expr=switch2)
                  next
               }

               # 'age/alter >/</>=/<= value' entered

               tmp <- strcapture(.text("strcapage"), searchterm, data.frame(text=character(), sign=character(), cutoff=numeric()))

               if (!is.na(tmp$cutoff)) {
                  cat(.text("selseqage", list(tmp$sign, tmp$cutoff)))
                  if (identical(tmp$sign, "="))
                      tmp$sign <- "=="
                  selected <- eval(parse(text = paste("age.all", tmp$sign, tmp$cutoff)))
                  selected[is.na(selected)] <- FALSE
                  selected <- list.files(seqdir[seqdirpos], pattern="\\.rds$")[selected]
                  if (length(selected) == 0L) {
                     cat(.text("noseqsfound"))
                     selected <- NULL
                  } else {
                     cat(.text("numseqfound", length(selected)))
                     mode <- oldmode <- "add"
                     assign("mode", mode, envir=.chesstrainer)
                     assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                     listseqs <- TRUE
                     .newround(seqno1=TRUE)
                  }
                  eval(expr=switch2)
                  next
               }

               # 'difficulty/schwierigkeit >/</>=/<= value' entered

               tmp <- strcapture(.text("strcapdiff"), searchterm, data.frame(text=character(), sign=character(), cutoff=numeric()))

               if (!is.na(tmp$cutoff)) {
                  cat(.text("selseqdiff", list(tmp$sign, tmp$cutoff)))
                  if (identical(tmp$sign, "="))
                      tmp$sign <- "=="
                  selected <- eval(parse(text = paste("difficulty.all", tmp$sign, tmp$cutoff)))
                  selected[is.na(selected)] <- FALSE
                  selected <- list.files(seqdir[seqdirpos], pattern="\\.rds$")[selected]
                  if (length(selected) == 0L) {
                     cat(.text("noseqsfound"))
                     selected <- NULL
                  } else {
                     cat(.text("numseqfound", length(selected)))
                     mode <- oldmode <- "add"
                     assign("mode", mode, envir=.chesstrainer)
                     assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                     listseqs <- TRUE
                     .newround(seqno1=TRUE)
                  }
                  eval(expr=switch2)
                  next
               }

               # if nothing above applies, then a string was entered for matching against the file names

               cat(.text("seqsearchterm", searchterm))

               andsearch <- FALSE
               orsearch  <- FALSE

               if (startsWith(searchterm, "& ")) {
                  andsearch <- TRUE
                  searchterm <- substr(searchterm, 3L, nchar(searchterm))
               }
               if (startsWith(searchterm, "| ")) {
                  orsearch <- TRUE
                  searchterm <- substr(searchterm, 3L, nchar(searchterm))
               }
               tmp <- suppressWarnings(try(grep(searchterm, files.all, perl=TRUE), silent=TRUE))
               if (inherits(tmp, "try-error") || length(grep(searchterm, files.all, perl=TRUE)) == 0L) {
                  cat(.text("noseqsfound"))
               } else {
                  if (.iskey(click, "searchseqsshow")) {
                     tmp <- grepl(searchterm, files.all, perl=TRUE)
                     tab <- data.frame(Name=files.all[tmp])
                     tab$Name <- format(tab$Name, justify="left")
                     names(tab)[1] <- ""
                     rownames(tab) <- which(tmp)
                     print(tab, print.gap=2)
                  } else {
                     if (andsearch || orsearch) {
                        selected2 <- grepl(searchterm, files.all, perl=TRUE)
                        selected2 <- list.files(seqdir[seqdirpos], pattern="\\.rds$")[selected2]
                        if (andsearch)
                           selected <- intersect(selected, selected2)
                        if (orsearch)
                           selected <- union(selected, selected2)
                     } else {
                        selected <- grepl(searchterm, files.all, perl=TRUE)
                        selected <- list.files(seqdir[seqdirpos], pattern="\\.rds$")[selected]
                     }
                     cat(.text("numseqfound", length(selected)))
                     mode <- oldmode <- "add"
                     assign("mode", mode, envir=.chesstrainer)
                     assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                     listseqs <- TRUE
                     .newround(seqno1=TRUE)
                  }
               }

               eval(expr=switch2)
               next

            }

            # * (or 8) to select all sequences (starts a new round) (only in add and test mode)

            if (mode %in% c("add","test") && .iskey(click, "selectall")) {
               if (!is.null(selected)) {
                  .texttop(.text("allseqselected"), sleep=1, showlast=FALSE)
                  selected <- NULL
               } else {
                  .texttop(.text("allseqalreadyselected"), sleep=1)
               }
               mode <- oldmode <- "add"
               assign("mode", mode, envir=.chesstrainer)
               assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
               .newround(seqno1=TRUE)
               next
            }

            # ? to select sequences that start with the same moves

            if (.iskey(click, "findmoves")) {
               if (i == 1)
                  next
               seqident <- lapply(dat.all.short, function(x) {
                  if (!is.null(x$endmoves)) {
                     tmp <- apply(x$endmoves, 1, function(endmove) rbind(x$moves[-nrow(x$moves),], endmove))
                     tmp <- any(sapply(tmp, function(endseq) identical(sub$moves[seq_len(i-1L),1:4], endseq[seq_len(i-1L),1:4])))
                  } else {
                     tmp <- identical(sub$moves[seq_len(i-1L),1:4], x$moves[seq_len(i-1L),1:4])
                  }
                  if (tmp && identical(flip, x$flip) && identical(sub$pos, x$pos)) {
                     if (san) {
                        nextmoves <- x$sanall[i+c(0:(max(1,movestoshow)-1))]
                     } else {
                        nextmoves <- x$moveall[i+c(0:(max(1,movestoshow)-1))]
                     }
                     nextmoves[is.na(nextmoves)] <- ""
                     return(nextmoves)
                  } else {
                     return()
                  }
               })
               notnull <- !sapply(seqident, is.null)
               seqident <- seqident[notnull]
               if (any(notnull)) {
                  .flush()
                  cat(.text("seqsmatchstart"))
                  tab <- data.frame(files.all[notnull])
                  if (movestoshow > 0) {
                     nextmoves <- do.call(rbind, seqident)
                     nextmoves <- .rename(nextmoves)
                     tab <- cbind(tab, nextmoves)
                     colnames(tab) <- c(.text("sequence"), seq(movestoshow))
                  } else {
                     colnames(tab) <- .text("sequence")
                  }
                  rownames(tab) <- which(notnull)
                  .printdf(tab, align=c("l",rep("r",movestoshow)))
                  .texttop(.text("selmatchestop"), assign=FALSE)
                  selmatches <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onKeybd=.keyfun)
                  if (identical(selmatches, "\r") || identical(selmatches, "ctrl-J") || .confirm(selmatches)) {
                     cat(.text("selmatchesconfirm", sum(notnull)))
                     selected <- files.all[notnull]
                     assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                     .newround(seqno1=TRUE)
                  } else {
                     .texttop(onlylast=TRUE)
                  }
               } else {
                  .texttop(.text("noseqsfound"), sleep=1.5)
               }
               next
            }

            # ' to select sequences that include the same position; ] just shows them without selecting

            if (.iskey(click, c("findpos","findposshow"))) {
               searchterm <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
               searchterm <- .fenpart(searchterm)
               seqident <- lapply(dat.all.short, function(x) {
                  if (any(searchterm == x$fenshortall) && identical(flip, x$flip)) {
                     if (searchterm %in% x$fenshortend) {
                        return(rep("",movestoshow))
                     } else {
                        pos <- min(which(searchterm == x$fenshort))
                     }
                     if (san) {
                        nextmoves <- x$sanall[pos-1+c(1:max(1,movestoshow))]
                     } else {
                        nextmoves <- x$moveall[pos-1+c(1:max(1,movestoshow))]
                     }
                     nextmoves[is.na(nextmoves)] <- ""
                     return(nextmoves)
                  } else {
                     return()
                  }
               })
               notnull <- !sapply(seqident, is.null)
               seqident <- seqident[notnull]
               if (any(notnull)) {
                  .flush()
                  cat(.text("seqsinclpos"))
                  tab <- data.frame(files.all[notnull])
                  if (movestoshow > 0) {
                     nextmoves <- do.call(rbind, seqident)
                     nextmoves <- .rename(nextmoves)
                     tab <- cbind(tab, nextmoves)
                     colnames(tab) <- c(.text("sequence"), seq(movestoshow))
                  } else {
                     colnames(tab) <- .text("sequence")
                  }
                  rownames(tab) <- which(notnull)
                  .printdf(tab, align=c("l",rep("r",movestoshow)))
                  if (.iskey(click, "findpos")) {
                     .texttop(.text("selmatchestop"), assign=FALSE)
                     selmatches <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onKeybd=.keyfun)
                     if (identical(selmatches, "\r") || identical(selmatches, "ctrl-J") || .confirm(selmatches)) {
                        cat(.text("selmatchesconfirm", sum(notnull)))
                        selected <- files.all[notnull]
                        assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                        .newround(seqno1=TRUE)
                     } else {
                        .texttop(onlylast=TRUE)
                     }
                  }
               } else {
                  .texttop(.text("noseqsfound"), sleep=1.5)
               }
               next
            }

            # [ to find sequences that include the same position and show a frequency table for the next moves

            if (.iskey(click, "findposfreq")) {
               searchterm <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
               searchterm <- .fenpart(searchterm)
               seqident <- lapply(dat.all.short, function(x) {
                  if (any(searchterm == x$fenshortall) && identical(flip, x$flip)) {
                     if (searchterm %in% x$fenshortend) {
                        return("")
                     } else {
                        pos <- min(which(searchterm == x$fenshort))
                     }
                     if (san) {
                        nextmoves <- x$sanall[pos]
                     } else {
                        nextmoves <- x$moveall[pos]
                     }
                     nextmoves[is.na(nextmoves)] <- ""
                     return(nextmoves)
                  } else {
                     return()
                  }
               })
               notnull <- !sapply(seqident, is.null)
               seqident <- seqident[notnull]
               if (any(notnull)) {
                  nextmoves <- do.call(rbind, seqident)
                  nextmoves <- .rename(nextmoves)
                  nextmoves <- nextmoves[nextmoves!=""]
                  if (length(nextmoves) == 0L) {
                     .texttop(.text("noseqsfurthermoves"), sleep=1.5)
                  } else {
                     tab <- as.data.frame(table(nextmoves))
                     .flush()
                     tab <- tab[order(tab$Freq, decreasing=TRUE),,drop=FALSE]
                     rownames(tab) <- NULL
                     tab$perc <- .percent(tab$Freq)
                     colnames(tab) <- c(.text("move"),"n","%")
                     print(tab, print.gap=2)
                  }
                  next
               } else {
                  .texttop(.text("noseqsfound"), sleep=1.5)
               }
               next
            }

            # ; to select sequences that end in the same position

            if (.iskey(click, "findend")) {
               if (i == 1)
                  next
               searchterm <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
               searchterm <- .fenpart(searchterm)
               seqident <- sapply(dat.all, function(x) grepl(searchterm, .last(x$moves$fen), fixed=TRUE) && identical(flip, x$flip))
               if (any(seqident)) {
                  #eval(expr=switch1)
                  .flush()
                  cat(.text("seqsendpos"))
                  tab <- data.frame(files.all[seqident])
                  colnames(tab) <- .text("sequence")
                  rownames(tab) <- which(seqident)
                  .printdf(tab, align="l")
                  .texttop(.text("selmatchestop"), assign=FALSE)
                  selmatches <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onKeybd=.keyfun)
                  if (identical(selmatches, "\r") || identical(selmatches, "ctrl-J") || .confirm(selmatches)) {
                     cat(.text("selmatchesconfirm", sum(seqident)))
                     selected <- files.all[seqident]
                     assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                     .newround(seqno1=TRUE)
                  } else {
                     .texttop(onlylast=TRUE)
                  }
                  #eval(expr=switch2)
               } else {
                  .texttop(.text("noseqsfound"), sleep=1.5)
               }
               next
            }

            # : to select sequences where a particular piece is on a particular square

            if (.iskey(click, "findpiecepos")) {
               if (i == 1)
                  next
               lastmove <- attr(pos,"move")
               lastmove <- strsplit(lastmove, "[-x]")[[1]]
               if (length(lastmove) == 3L) {
                  piece <- "00"
               } else {
                  if (nchar(lastmove[[1]]) == 3L) {
                     piece <- substr(lastmove[[1]], 1L, 1L)
                  } else if (nchar(lastmove[[1]]) == 2L) {
                     piece <- ""
                  } else {
                     piece <- "0"
                  }
               }
               targetsquare <- substr(lastmove[[2]], 1L, 2L)
               piececolor <- ifelse(sidetoplay == "w", "b", "w")
               whattofind <- paste0(piece, targetsquare, piececolor, collapse="")
               seqident <- sapply(dat.all, function(x) {
                  if (nrow(x$moves) == 0L)
                     return(FALSE)
                  moves <- strsplit(x$moves$move, "[-x]")
                  pieces <- sapply(moves, function(z) {
                     if (length(z) == 3L) {
                        piece <- "00"
                     } else {
                        if (nchar(z[[1]]) == 3L) {
                           piece <- substr(z[[1]], 1L, 1L)
                        } else if (nchar(z[[1]]) == 2L) {
                           piece <- ""
                        } else {
                           piece <- "0"
                        }
                     }
                     return(piece)
                  })
                  targetsquares <- sapply(moves, function(z) substr(z[[2]], 1L, 2L))
                  if (is.null(x$pos)) {
                     piececolors <- ifelse(.is.even(1:nrow(x$moves)), "b", "w")
                  } else {
                     if (flip) {
                        piece <- x$pos[9-x$moves[1,1], 9-x$moves[1,2]]
                     } else {
                        piece <- x$pos[x$moves[1,1], x$moves[1,2]]
                     }
                     if (startsWith(piece, "W")) {
                        piececolors <- ifelse(.is.even(1:nrow(x$moves)), "b", "w")
                     } else {
                        piececolors <- ifelse(.is.even(1:nrow(x$moves)), "w", "b")
                     }
                  }
                  whattofinds <- paste0(pieces, targetsquares, piececolors)
                  any(whattofind == whattofinds) && identical(flip, x$flip)
               })
               if (any(seqident)) {
                  #eval(expr=switch1)
                  .flush()
                  cat(.text("seqsmatchpossquare"))
                  tab <- data.frame(files.all[seqident])
                  colnames(tab) <- .text("sequence")
                  rownames(tab) <- which(seqident)
                  .printdf(tab, align="l")
                  .texttop(.text("selmatchestop"), assign=FALSE)
                  selmatches <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onKeybd=.keyfun)
                  if (identical(selmatches, "\r") || identical(selmatches, "ctrl-J") || .confirm(selmatches)) {
                     cat(.text("selmatchesconfirm", sum(seqident)))
                     selected <- files.all[seqident]
                     assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                     .newround(seqno1=TRUE)
                  } else {
                     .texttop(onlylast=TRUE)
                  }
                  #eval(expr=switch2)
               } else {
                  .texttop(.text("noseqsfound"), sleep=1.5)
               }
               next
            }

            ################################################################

            ### function keys

            # F1 to show the help overlay

            if (.iskey(click, "showhelp")) {
               oldlang <- lang
               .showhelp()
               lang <- .get("lang")
               if (oldlang != lang) {
                  settings$lang <- lang # in case lang was switched in help menu
                  saveRDS(settings, file=file.path(configdir, "settings.rds"))
                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
               }
               dev.hold()
               .redrawpos(pos, flip=flip)
               .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
               dev.flush()
               next
            }

            # F2 to show the leaderboard and player statistics

            if (.iskey(click, "leaderboard")) {
               tmp <- .leaderboard(seqdir[seqdirpos], files)
               if (tmp == 0) {
                  if (is.null(selected)) {
                     .texttop(.text("noleader"), sleep=1.5)
                  } else {
                     .texttop(.text("noleader_selected"), sleep=1.5)
                  }
               } else {
                  dev.hold()
                  .redrawpos(pos, flip=flip)
                  .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
                  dev.flush()
               }
               next
            }

            # F3 to show the settings

            if (.iskey(click, "showsettings")) {
               tab <- list(lang=lang, player=player, mode=mode, seqdir=seqdir[seqdirpos], selmode=selmode, zenmode=zenmode, timed=timed, timepermove=timepermove, expval=expval,
                           multiplier=multiplier, adjustwrong=adjustwrong, adjusthint=adjusthint, showeval=showeval, evalsteps=evalsteps, movestoshow=movestoshow,
                           showcoords=showcoords, showtransp=showtransp, showmatdiff=showmatdiff, showbestnumber=showbestnumber, san=san, piecesymbols=piecesymbols, wait=wait, delay=delay, idletime=idletime, mintime=mintime, sleepadj=sleepadj, mar=mar, mar2=mar2,
                           volume=volume, showgraph=showgraph, repmistake=repmistake, target=target,
                           # cex=cex, cex.top=cex.top, cex.bot=cex.bot, cex.eval=cex.eval, cex.coords=cex.coords, cex.matdiff=cex.matdiff, cex.plots=cex.plots, cex.glyphs=cex.glyphs, cex.lichess=cex.lichess,
                           difffun=difffun, difflen=difflen, diffmin=diffmin,
                           sfpath=sfpath, depth1=depth1, depth2=depth2, depth3=depth3, sflim=sflim, multipv1=multipv1, multipv2=multipv2, threads=threads, hash=hash, hintdepth=hintdepth, monthssfcache=monthssfcache, contanalysis=contanalysis, usesfcache=usesfcache)
                           #lichessdb=lichessdb, speeds=speeds, ratings=ratings, liout=liout, lisort=lisort, barlen=barlen, invertbar=invertbar, token=paste0(rep("*", nchar(token), collapse=""), uselicache=uselicache, showlibar=showlibar, monthslicache=monthslicache, minfreq=minfreq, minperc=minperc)
               .showsettings(tab)
               dev.hold()
               .redrawpos(pos, flip=flip)
               .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
               dev.flush()
               next
            }

            # F4 to adjust the colors and sizes

            if (.iskey(click, "vizsettings")) {
               eval(expr=switch1)
               .vizsettings(cols.all, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove, liout)
               eval(expr=switch2)
               dev.hold()
               .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
               .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
               dev.flush()
               .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               .drawlibar(.get("lasttotals"), flip=flip)
               .clearliwin(dev.after=2L)
               cols <- sapply(cols.all, function(x) .get(x))
               saveRDS(cols, file=file.path(configdir, "colors.rds"))
               cex         <- .get("cex")
               cex.top     <- .get("cex.top")
               cex.bot     <- .get("cex.bot")
               cex.eval    <- .get("cex.eval")
               cex.coords  <- .get("cex.coords")
               cex.matdiff <- .get("cex.matdiff")
               cex.plots   <- .get("cex.plots")
               cex.glyphs  <- .get("cex.glyphs")
               cex.lichess <- .get("cex.lichess")
               settings$cex         <- cex
               settings$cex.top     <- cex.top
               settings$cex.bot     <- cex.bot
               settings$cex.eval    <- cex.eval
               settings$cex.coords  <- cex.coords
               settings$cex.matdiff <- cex.matdiff
               settings$cex.plots   <- cex.plots
               settings$cex.glyphs  <- cex.glyphs
               settings$cex.lichess <- cex.lichess
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            # F5 to adjust the main settings

            if (.iskey(click, "mainsettings")) {
               oldtimed <- timed
               oldmar <- mar
               oldshoweval <- showeval
               oldshowlibar <- showlibar
               tmp <- .mainsettings(devhold=TRUE, lang, piecesymbols, paste0(showeval, collapse=","), showlibar, showcoords, showmatdiff, showbestnumber, san, timed, zenmode, wait, repmistake, showgraph, compseq, showtransp, mar, volume, delay, sleepadj, entriesperpage)
               while (tmp$restart) {
                  lang <- tmp$lang
                  mar <- tmp$mar
                  assign("lang", lang, envir=.chesstrainer)
                  assign("mar", mar, envir=.chesstrainer)
                  if (!identical(oldmar, mar)) {
                     oldmar <- mar
                     dev.hold()
                     .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
                     .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
                     assign("evalsteps", 2, envir=.chesstrainer)
                     .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
                     .drawlibar(.get("lasttotals"), flip=flip)
                     assign("evalsteps", .get("evalsteps"), envir=.chesstrainer)
                     tmp <- .mainsettings(devhold=FALSE, lang, piecesymbols, paste0(showeval, collapse=","), showlibar, showcoords, showmatdiff, showbestnumber, san, timed, zenmode, wait, repmistake, showgraph, compseq, showtransp, mar, volume, delay, sleepadj, entriesperpage)
                  } else {
                     tmp <- .mainsettings(devhold=TRUE, lang, piecesymbols, paste0(showeval, collapse=","), showlibar, showcoords, showmatdiff, showbestnumber, san, timed, zenmode, wait, repmistake, showgraph, compseq, showtransp, mar, volume, delay, sleepadj, entriesperpage)
                  }
               }
               piecesymbols   <- tmp$piecesymbols
               showeval       <- tmp$showeval
               showlibar      <- tmp$showlibar
               showcoords     <- tmp$showcoords
               showmatdiff    <- tmp$showmatdiff
               showbestnumber <- tmp$showbestnumber
               san            <- tmp$san
               timed          <- tmp$timed
               zenmode        <- tmp$zenmode
               wait           <- tmp$wait
               repmistake     <- tmp$repmistake
               showgraph      <- tmp$showgraph
               compseq        <- tmp$compseq
               showtransp     <- tmp$showtransp
               mar            <- tmp$mar
               volume         <- tmp$volume
               delay          <- tmp$delay
               sleepadj       <- tmp$sleepadj
               entriesperpage <- tmp$entriesperpage
               assign("piecesymbols", piecesymbols, envir=.chesstrainer)
               assign("showlibar", showlibar, envir=.chesstrainer)
               assign("showcoords", showcoords, envir=.chesstrainer)
               assign("showmatdiff", showmatdiff, envir=.chesstrainer)
               assign("showbestnumber", showbestnumber, envir=.chesstrainer)
               assign("san", san, envir=.chesstrainer)
               assign("timed", timed, envir=.chesstrainer)
               assign("zenmode", zenmode, envir=.chesstrainer)
               assign("mar", mar, envir=.chesstrainer)
               assign("volume", volume, envir=.chesstrainer)
               assign("sleepadj", sleepadj, envir=.chesstrainer)
               assign("entriesperpage", entriesperpage, envir=.chesstrainer)
               dev.hold()
               .redrawpos(pos, flip=flip)
               .drawannot(circles=circles, arrows=arrows, glyph=glyph)
               .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
               if (showmatdiff) {
                  .drawmatdiff(pos, flip, force=TRUE)
               } else {
                  .clearmatdiff()
               }
               dev.flush()
               settings$lang           <- lang
               settings$piecesymbols   <- piecesymbols
               settings$showeval       <- showeval
               settings$showlibar      <- showlibar
               settings$showcoords     <- showcoords
               settings$showmatdiff    <- showmatdiff
               settings$showbestnumber <- showbestnumber
               settings$san            <- san
               settings$timed          <- timed
               settings$zenmode        <- zenmode
               settings$wait           <- wait
               settings$repmistake     <- repmistake
               settings$showgraph      <- showgraph
               settings$compseq        <- compseq
               settings$showtransp     <- showtransp
               settings$mar            <- mar
               settings$volume         <- volume
               settings$delay          <- delay
               settings$sleepadj       <- sleepadj
               settings$entriesperpage <- entriesperpage
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               if (oldtimed != timed) {
                  if (timed) {
                     .newround()
                  } else {
                     .drawtimer(clear=TRUE)
                     sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
                  }
               }
               if (!identical(oldshoweval, showeval)) {
                  if (showeval[[mode]]) {
                     .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
                  } else {
                     .drawevalbar(clear=TRUE)
                  }
               }
               if (!identical(oldshowlibar, showlibar)) {
                  if (showlibar) {
                     if (contliquery)
                        .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
                  } else {
                     .drawlibar(clear=TRUE)
                  }
               }
               next
            }

            # F6 to adjust the miscellaneous settings

            if (.iskey(click, "miscsettings")) {
               tmp <- .miscsettings(multiplier, adjustwrong, adjusthint, timepermove, movestoshow, idletime, mintime, evalsteps, target)
               dev.hold()
               .redrawpos(pos, flip=flip)
               .drawannot(circles=circles, arrows=arrows, glyph=glyph)
               dev.flush()
               multiplier  <- tmp$multiplier
               adjustwrong <- tmp$adjustwrong
               adjusthint  <- tmp$adjusthint
               timepermove <- tmp$timepermove
               movestoshow <- tmp$movestoshow
               idletime    <- tmp$idletime
               mintime     <- tmp$mintime
               evalsteps   <- tmp$evalsteps
               target      <- tmp$target
               assign("evalsteps", evalsteps, envir=.chesstrainer)
               settings$multiplier  <- multiplier
               settings$adjustwrong <- adjustwrong
               settings$adjusthint  <- adjusthint
               settings$timepermove <- timepermove
               settings$movestoshow <- movestoshow
               settings$idletime    <- idletime
               settings$mintime     <- mintime
               settings$evalsteps   <- evalsteps
               settings$target      <- target
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            # F7 to adjust the Stockfish settings

            if (.iskey(click, "sfsettings")) {
               tmp <- .sfsettings(sfproc, sfrun, sfpath, usesfcache, depth1, depth2, depth3, sflim, multipv1, multipv2, threads, hash, hintdepth, monthssfcache)
               dev.hold()
               .redrawpos(pos, flip=flip)
               .drawannot(circles=circles, arrows=arrows, glyph=glyph)
               dev.flush()
               sfproc        <- tmp$sfproc
               sfrun         <- tmp$sfrun
               sfpath        <- tmp$sfpath
               depth1        <- tmp$depth1
               depth2        <- tmp$depth2
               depth3        <- tmp$depth3
               sflim         <- tmp$sflim
               multipv1      <- tmp$multipv1
               multipv2      <- tmp$multipv2
               threads       <- tmp$threads
               hash          <- tmp$hash
               hintdepth     <- tmp$hintdepth
               monthssfcache <- tmp$monthssfcache
               usesfcache    <- tmp$usesfcache
               assign("usesfcache", usesfcache, envir=.chesstrainer)
               settings$sfpath        <- sfpath
               settings$depth1        <- depth1
               settings$depth2        <- depth2
               settings$depth3        <- depth3
               settings$sflim         <- sflim
               settings$multipv1      <- multipv1
               settings$multipv2      <- multipv2
               settings$threads       <- threads
               settings$hash          <- hash
               settings$hintdepth     <- hintdepth
               settings$monthssfcache <- monthssfcache
               settings$usesfcache    <- usesfcache
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            # F8 to adjust the Lichess database settings

            if (.iskey(click, "lisettings")) {
               tmp <- .lisettings(speeds, ratings, lichessdb, uselicache, liout, lisort, barlen, invertbar, minfreq, minperc, token, monthslicache, isonline)
               dev.hold()
               .redrawpos(pos, flip=flip)
               .drawannot(circles=circles, arrows=arrows, glyph=glyph)
               dev.flush()
               speeds     <- tmp$speeds
               ratings    <- tmp$ratings
               lichessdb  <- tmp$lichessdb
               uselicache <- tmp$uselicache
               liout      <- tmp$liout
               lisort     <- tmp$lisort
               barlen     <- tmp$barlen
               invertbar  <- tmp$invertbar
               minfreq    <- tmp$minfreq
               minperc    <- tmp$minperc
               token      <- tmp$token
               assign("uselicache", uselicache, envir=.chesstrainer)
               assign("liout", liout, envir=.chesstrainer)
               settings$speeds     <- speeds
               settings$ratings    <- ratings
               settings$lichessdb  <- lichessdb
               settings$uselicache <- uselicache
               settings$liout      <- liout
               settings$lisort     <- lisort
               settings$barlen     <- barlen
               settings$invertbar  <- invertbar
               settings$minfreq    <- minfreq
               settings$minperc    <- minperc
               settings$token      <- token
               if (mode != "play" && contliquery)
                  .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               next
            }

            # F9 to select / manage sequence directories

            if (.iskey(click, "seqdirsettings")) {
               tmp <- .seqdirsettings(seqdir, seqdirpos, pageseqdir)
               seqdirold <- seqdir
               seqdirposold <- seqdirpos
               seqdir <- tmp$seqdir
               seqdirpos <- tmp$seqdirpos
               settings$seqdir <- seqdir
               settings$seqdirpos <- seqdirpos
               saveRDS(settings, file=file.path(configdir, "settings.rds"))
               if (!identical(pageseqdir, tmp$page)) {
                  pageseqdir <- tmp$page
                  settings$pageseqdir <- pageseqdir
                  saveRDS(settings, file=file.path(configdir, "settings.rds"))
               }
               if (!identical(seqdir, seqdirold) || !identical(seqdirpos, seqdirposold)) {
                  selected   <- NULL
                  filename   <- ""
                  lastseq    <- ""
                  bestmove   <- list("")
                  replast    <- FALSE
                  nextseq    <- FALSE
                  searchterm <- ""
                  searchtermfull <- ""
                  oldmode    <- ifelse(mode %in% c("play","analysis"), "add", mode)
                  mode <- "add"
                  assign("mode", mode, envir=.chesstrainer)
                  assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                  session.seqsplayed <- c(session.seqsplayed, 0L)
                  session.mean.scores <- c(session.mean.scores, list(NULL))
                  session.length <- session.length + 1L
                  selmodeold <- selmode
                  selmode <- .loadselmode(seqdir, seqdirpos, selmode, texttop=TRUE)
                  if (selmodeold != selmode && !file.exists(file.path(seqdir[seqdirpos], ".sequential")))
                     .texttop(.text("selmodeswitch", selmode), sleep=1.5, showlast=FALSE)
                  .newround(seqno1=TRUE)
               } else {
                  dev.hold()
                  .redrawpos(pos, flip=flip)
                  .drawannot(circles=circles, arrows=arrows, glyph=glyph)
                  dev.flush()
            }
               next
            }

            # o to print the FEN and open the position on lichess.org

            if (.iskey(click, "openfenli")) {
               eval(expr=switch1)
               fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
               cat(style_bold("FEN:"), fen, "\n")
               eval(expr=switch2)
               if (flip) {
                  fen <- paste0("https://lichess.org/analysis/standard/", gsub(" ", "_", fen, fixed=TRUE), "?color=black")
               } else {
                  fen <- paste0("https://lichess.org/analysis/standard/", gsub(" ", "_", fen, fixed=TRUE), "?color=white")
               }
               browseURL(fen)
               next
            }

            # F10 (or ctrl-1) to show the histograms / scatterplot

            if (.iskey(click, "distributions")) {
               if (k <= 1L) {
                  .texttop(.text("toofewscores"), sleep=1.5)
                  next
               }
               if (sum(rounds.selected) == 0L) {
                  .texttop(.text("toofewplays"), sleep=1.5)
                  next
               }
               .distributions(scores.selected, rounds.selected, age.selected, difficulty.selected, multiplier, target, difffun)
               dev.hold()
               .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
               .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
               dev.flush()
               .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               .drawlibar(.get("lasttotals"), flip=flip)
               next
            }

            # F11 (or ctrl-2) to show the session info

            if (.iskey(click, "sessioninfo")) {
               if (sum(session.seqsplayed) <= 1L) {
                  .texttop(.text("toofewseqsplayed"), sleep=1.5)
                  next
               }
               session.playtime <- round(proc.time()[[3]] - session.time.start)
               texttop <- .get("texttop")
               tmp <- .sessioninfo(session.seqsplayed, session.mean.scores, session.playtime)
               assign("texttop", texttop, envir=.chesstrainer)
               if (!identical(mar2, tmp$mar2)) {
                  mar2 <- tmp$mar2
                  settings$mar2 <- mar2
                  saveRDS(settings, file=file.path(configdir, "settings.rds"))
               }
               dev.hold()
               .redrawpos(pos, flip=flip)
               .texttop(onlylast=TRUE)
               .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
               dev.flush()
               next
            }

            # F12 (or ctrl-3) to show the session history graph

            if (.iskey(click, "historygraph")) {
               player.file <- file.path(tools::R_user_dir(package="chesstrainer", which="data"), "sessions", paste0(player, ".rds"))
               if (file.exists(player.file)) {
                  session.playtime <- round(proc.time()[[3]] - session.time.start)
                  texttop <- .get("texttop")
                  tmp <- .historygraph(player, session.date.start, session.playtime, sum(session.seqsplayed))
                  assign("texttop", texttop, envir=.chesstrainer)
                  if (!identical(mar2, tmp$mar2)) {
                     mar2 <- tmp$mar2
                     settings$mar2 <- mar2
                     saveRDS(settings, file=file.path(configdir, "settings.rds"))
                  }
               } else {
                  .texttop(.text("nosessionhistory"), sleep=1.5)
                  next
               }
               dev.hold()
               .redrawpos(pos, flip=flip)
               .texttop(onlylast=TRUE)
               .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
               dev.flush()
               next
            }

            # ctrl-0 to edit the session history file

            if (advanced && .iskey(click, "edithistory")) {
               player.file <- file.path(tools::R_user_dir(package="chesstrainer", which="data"), "sessions", paste0(player, ".rds"))
               if (file.exists(player.file)) {
                  dat.player <- readRDS(player.file)
                  dosave <- FALSE
                  eval(expr=switch1)
                  while (TRUE) {
                     print(dat.player)
                     cat(style_bold(.text("edithistory")))
                     rowvals <- readline(prompt="")
                     # enter to exit
                     if (identical(rowvals , ""))
                        break
                     # 'number - number' entered
                     tmp <- strcapture("^([[:digit:]]+)\\s*-\\s*([[:digit:]]+)$", rowvals, data.frame(row.lo=integer(), row.hi=integer()))
                     if (!is.na(tmp$row.lo)) {
                        if (tmp$row.lo < 1L || tmp$row.lo > nrow(dat.player) || tmp$row.hi < tmp$row.lo || tmp$row.hi > nrow(dat.player)) {
                           next
                        } else {
                           dat.player <- dat.player[-(tmp$row.lo:tmp$row.hi),]
                           rownames(dat.player) <- NULL
                           dosave <- TRUE
                           next
                        }
                     }
                     # 'number' entered
                     if (grepl("^[1-9][0-9]*$", rowvals)) {
                        rowval <- as.numeric(rowvals)
                        if (rowval < 1 || rowval > nrow(dat.player)) {
                           next
                        } else {
                           dat.player <- dat.player[-rowval,]
                           rownames(dat.player) <- NULL
                           dosave <- TRUE
                           next
                        }
                     }
                  }
                  eval(expr=switch2)
                  if (dosave)
                     saveRDS(dat.player, file=player.file)
                  next
               } else {
                  .texttop(.text("nosessionhistory"), sleep=1.5)
                  next
               }
            }

            ##################################################################

            # ctrl-o to check if the FENs in the openings database (all.tsv) match those constructed when making the same moves

            if (.iskey(click, "chkmovesalltsv")) {
               next # disabled
               openings$fen <- ""
               flip <- FALSE
               dev.hold()
               .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
               dev.flush()
               for (j in 1:nrow(openings)) {
                  print(j)
                  moves <- strsplit(openings$uci[j], " ", fixed=TRUE)[[1]]
                  nmoves <- length(moves)
                  pos <- start.pos
                  i <- 1L
                  sidetoplay <- "w"
                  while (TRUE) {
                     tmp <- .parsemove(moves[i], pos=pos, flip=flip, evalval=NA, i=i, sidetoplay=sidetoplay, rename=FALSE, returnline=0, hintdepth=1, san=FALSE)
                     pos <- .updateboard(pos, move=data.frame(x1=tmp$x1, y1=tmp$y1, x2=tmp$x2, y2=tmp$y2, show=TRUE, move=tmp$txt), flip=flip, autoprom=TRUE, draw=FALSE, x2y2=FALSE)
                     i <- i + 1L
                     sidetoplay <- ifelse(sidetoplay == "w", "b", "w")
                     if (i > nmoves)
                        break
                  }
                  fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart="w", i)
                  openings$fen[j] <- .fenpart(fen, parts=1:4)
               }
               print(table(openings$epd == openings$fen))
               .newround()
               next
            }

            # ctrl-g to generate sequences

            if (.iskey(click, "genseqs")) {

               next # disabled

               if (flip && sidetoplay == "b" || !flip && sidetoplay == "w") {
                  cat("Wrong side to play.\n")
                  next
               }

               if (!isonline) {
                  cat("Not online.\n")
                  next
               }

               eval(expr=switch1)

               genminperc <- readline(prompt=style_bold("Minimum percent (10 is the default): "))
               if (identical(genminperc, "")) {
                  genminperc <- 10
               } else {
                  genminperc <- as.numeric(genminperc)
               }

               genminfreq <- readline(prompt=style_bold("Minimum number of games (1000 is the default): "))
               if (identical(genminfreq, "")) {
                  genminfreq <- 1000
               } else {
                  genminfreq <- as.numeric(genminfreq)
               }

               movedb <- readline(prompt=style_bold("Move database (1 = Stockfish, 2 = Lichess): "))
               if (identical(movedb, "")) {
                  movedb <- 1
               } else {
                  movedb <- as.numeric(movedb)
               }

               nmoves <- readline(prompt=style_bold("Number of moves: "))
               if (identical(nmoves, ""))
                  next
               nmoves <- as.numeric(nmoves)

               basename <- readline(prompt=style_bold("Filename base: "))
               if (identical(basename, ""))
                  next

               if (is.null(sub$pos)) {
                  startpos <- start.pos
               } else {
                  startpos <- sub$pos
               }
               sub$startfen <- .genfen(startpos, flip=flip, sidetoplay=sidetoplaystart, sidetoplaystart=sidetoplaystart, i=1)

               .texttop(.text("genseqs"), sleep=1)

               .genseqs(pos, sub, nmoves=nmoves, genminperc=genminperc, genminfreq=genminfreq, movedb=movedb, basename=basename, level=0, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i,
                        isonline=isonline, lichessdb=lichessdb, token=token, speeds=speeds, ratings=ratings, liout=liout, lisort=lisort, barlen=barlen, invertbar=invertbar, minfreq=minfreq, minperc=minperc,
                        sfproc=sfproc, sfrun=sfrun, depth=depth2, seqdir=seqdir[seqdirpos])

               cat("Done!\n")
               playsound(system.file("sounds", "complete.ogg", package="chesstrainer"))

               eval(expr=switch2)

               dev.hold()
               .redrawpos(pos, flip=flip)
               dev.flush()
               .clearliwin(dev.after=2L)

               next

            }

            ##################################################################

            # if click is an actual click (and drag) on the board

            if (verbose) {
               cat("(click1.x, click1.y): ", click1.x, ", ", click1.y, sep="")
               cat("\n")
               cat("(click2.x, click2.y): ", click2.x, ", ", click2.y, sep="")
               cat("\n")
            }

            # just in case a click is not registered

            if (is.null(click1.x) || is.null(click2.x) || is.null(click1.y) || is.null(click2.y))
               next

            if (is.na(click1.x) || is.na(click2.x) || is.na(click1.y) || is.na(click2.y))
               next

            if (click1.x == click2.x && click1.y == click2.y) {

               # if the start and end positions are the same

               if (identical(button, 2L)) {

                  # if the right button was pressed, then draw a circle on the square or if the square already has a circle, remove it

                  hascircle <- apply(circles, 1, function(x) isTRUE(x[1] == click1.x && x[2] == click1.y))

                  if (any(hascircle)) {
                     dev.hold()
                     .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), flip=flip, hold=FALSE)
                     circles <- circles[!hascircle,,drop=FALSE]
                     .drawsquare(click1.x, click1.y, flip)
                     .drawpiece(click1.x, click1.y, ifelse(flip, pos[9-click1.x,9-click1.y], pos[click1.x,click1.y]))
                     checkpos <- as.numeric(.get("checkpos"))
                     if (identical(checkpos, c(click1.x, click1.y)))
                        .drawcheck(pos, flip=flip)
                     .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
                     .drawglyph(glyph)
                     dev.flush()
                  } else {
                     .drawcircle(click1.x, click1.y)
                     circles <- rbind(circles, c(click1.x, click1.y))
                  }

                  next # jump back to [c]

               }

            }

            input <- FALSE

         } # end of 'while (input) {}' / jumps back to [c] but if input=FALSE, then we continue here

         if (!run.rnd)
            next # jumps to [b] but since run.rnd is FALSE then jumps to [a]

         # if we are here, then the start and end positions of the mouse move are not the same

         # if the right button was used for the move, draw an arrow and jump back to [b]

         if (identical(button, 2L)) {
            tmp <- apply(arrows, 1, function(x) identical(x, c(click1.x, click1.y, click2.x, click2.y)))
            if (any(tmp)) { # but if the arrow already exists, remove it
               dev.hold()
               .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), flip=flip, hold=FALSE)
               arrows <- arrows[!tmp,,drop=FALSE]
               .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
               dev.flush()
               next
            } else {
               dev.hold()
               .drawarrow(click1.x, click1.y, click2.x, click2.y)
               arrows <- rbind(arrows, c(click1.x, click1.y, click2.x, click2.y))
               .drawglyph(glyph) # redraw the glyph so it is always on top
               dev.flush()
            }
            drawcircles  <- FALSE # to prevent circles from being redrawn
            drawarrows   <- FALSE # to prevent arrows from being redrawn
            showstartcom <- FALSE # to prevent the start comment from being shown again
            showpgntags  <- FALSE # to prevent the PGN tags from being shown again
            next
         }

         # if using <right> all the way to the end of a sequence, then i > nrow(sub$moves) which causes an error when trying to move a piece, so jump back to [b]

         if (mode == "test" && i > nrow(sub$moves) && !islastmove)
            next

         drawcircles  <- TRUE
         drawarrows   <- TRUE
         showstartcom <- TRUE
         showpgntags  <- TRUE

         # if the left button was used for the move and there are arrows/circles, remove the annotations before making the move

         circlesvar <- ""
         arrowsvar  <- ""

         dev.hold()

         .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), flip=flip, hold=FALSE)
         if (nrow(circles) >= 1L)
            circlesvar <- paste0(apply(circles, 1, function(x) paste0("(",x[1],",",x[2],")")), collapse=";")
         if (nrow(arrows) >= 1L)
            arrowsvar <- paste0(apply(arrows, 1, function(x) paste0("(",x[1],",",x[2],",",x[3],",",x[4],")")), collapse=";")
         circles <- matrix(nrow=0, ncol=2)
         arrows  <- matrix(nrow=0, ncol=4)
         harrows <- matrix(nrow=0, ncol=4)
         evalvals <- NULL

         .drawglyph(glyph) # redraw the glyph since it may have been overdrawn by a rectangle or removed above when removing the annotations

         dev.flush()

         if (!islastmove) {

            # check that the move is legal; if it is not, then jump back to [b]

            islegal <- .islegal(click1.x, click1.y, click2.x, click2.y, pos, flip, sidetoplay)

            if (!islegal)
               next

         }

         if (mode %in% c("add","play","analysis")) {

            # if we are here, then the move is legal

            .rmannot(pos, glyph=glyph, flip=flip)
            .texttop("")
            glyph <- ""

            # in add/play mode, check if there are any sequences that include this position; if so, get all possible next moves (but not for moves from the starting position)

            if (compseq && mode %in% c("add","play","analysis") && !.is.start.pos(pos)) {
               searchterm <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
               searchterm <- .fenpart(searchterm)
               nextmoves <- lapply(dat.all.short, function(x) {
                  if (any(searchterm == x$fenshortall) && identical(flip, x$flip)) {
                     if (searchterm %in% x$fenshortend) {
                        return()
                     } else {
                        pos <- min(which(searchterm == x$fenshort))
                     }
                     nextmoves <- x$moveall[pos]
                     if (is.na(nextmoves))
                        return()
                     return(nextmoves)
                  } else {
                     return()
                  }
               })
               notnull <- !sapply(nextmoves, is.null)
               nextmoves <- nextmoves[notnull]
               if (any(notnull)) {
                  nextmoves <- unlist(nextmoves)
                  nextmoves <- unlist(strsplit(nextmoves, "/", fixed=TRUE))
                  nextmoves <- unique(nextmoves)
                  nextmoves <- nextmoves[nextmoves!=""]
               }
            }

            # if in add, play, or analysis mode, make the move

            oldpos <- pos
            tmp <- .updateboard(pos, move=data.frame(click1.x, click1.y, click2.x, click2.y, NA, NA), flip=flip, autoprom=FALSE)
            moveuci <- .lan2uci(attr(tmp,"move"), sidetoplay=sidetoplay)
            movesan <- .parsemove(moveuci, pos=pos, flip=flip, evalval=NA, i=NA, sidetoplay=sidetoplay, rename=FALSE, returnline=2, hintdepth=1, san=TRUE)
            pos <- tmp

            # if the move made was not one of the possible moves from the sequences, indicate this (but not for moves from the starting position)

            if (compseq && mode == "play" && !.is.start.pos(oldpos) && any(notnull) && !is.element(attr(pos,"move"), nextmoves))
               .texttop(.text("notseqmove"), sleep=2)

            if (compseq && mode %in% c("add","analysis") && !.is.start.pos(oldpos) && any(notnull) && !is.element(attr(pos,"move"), nextmoves)) {
               if (san) {
                  movesuci <- sapply(nextmoves, .lan2uci, sidetoplay=sidetoplay)
                  nextmoves <- sapply(movesuci, .parsemove, pos=oldpos, flip=flip, evalval=NA, i=i, sidetoplay=sidetoplay, rename=FALSE, returnline=2, hintdepth=1, san=TRUE)
               }
               nextmoves <- .rename(nextmoves)
               nextmoves <- paste(nextmoves, collapse=", ")
               .texttop(.text("existingseqmoves", nextmoves))
               if (contanalysis)
                  Sys.sleep(1)
            }

            # remove testend info

            if (mode == "add" && isTRUE(sub$testend)) {
               sub$commentend <- NULL
               sub$testend <- NULL
            }

         }

         if (mode == "test") {

            if (!islastmove) {

               domistake <- TRUE

               # if it is the last move and there are multiple endmoves, check if any of them matches; if so, copy it to sub$moves

               if (i == nrow(sub$moves) && !is.null(sub$endmoves)) {
                  endmovematch <- apply(sub$endmoves, 1, function(x) all(c(click1.x == x[1], click1.y == x[2], click2.x == x[3], click2.y == x[4])))
                  if (any(endmovematch)) {
                     endmovematch <- which(endmovematch)[1]
                     sub$moves[i,] <- sub$endmoves[endmovematch,]
                  }
               }

               # if in test mode, check that the move is correct (and also check that a promotion is made correctly)

               if (all(c(click1.x == sub$moves$x1[i], click1.y == sub$moves$y1[i], click2.x == sub$moves$x2[i], click2.y == sub$moves$y2[i]))) {
                  tmp <- .updateboard(pos, move=data.frame(click1.x, click1.y, click2.x, click2.y, sub$moves[i,5:6]), flip=flip, autoprom=FALSE, x2y2=FALSE)
                  if (!identical(tmp, "prommistake")) {
                     movesplayed <- movesplayed + 1
                     timenow <- proc.time()[[3]]
                     timetotal <- timetotal + (timenow - timestart)
                     if (timed)
                        .drawtimer(movestoplay, movesplayed, timetotal, timepermove)
                     domistake <- FALSE
                     pos <- tmp
                     .drawevalbar(sub$moves$eval[i], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
                  }
               }

               # if the move was incorrect, adjust the score, show that it was the wrong move, and jump back to [b]

               if (domistake) {
                  mistake <- TRUE
                  scoreadd <- min(adjustwrong, 100-score)
                  score <- score + scoreadd
                  .textbot(score=score, onlyscore=TRUE)
                  .rmrect(click1.x, click1.y, flip=flip)
                  .addrect(click2.x, click2.y, col=.get("col.wrong"))
                  playsound(system.file("sounds", "error.ogg", package="chesstrainer"))
                  Sys.sleep(delay/2)
                  .rmrect(click2.x, click2.y, flip=flip)
                  .drawglyph(glyph)
                  next
               }

               # otherwise we continue

               .rmannot(pos, glyph=glyph, flip=flip)
               assign("x2y2", c(click2.x,click2.y), envir=.chesstrainer)
               glyph <- sub$moves$glyph[i]

               i <- i + 1L
               sidetoplay <- ifelse(sidetoplay == "w", "b", "w")

               fen <- .genfen(pos, flip, sidetoplay, sidetoplay, i)
               .touchsfcachefile(fen)
               .touchlicachefile(fen, lichessdb, speeds, ratings)

            }

            if (i > nrow(sub$moves)) {

               # end of the sequence in test mode

               if (nrow(sub$moves) == 0L && !isTRUE(sub$testend)) {

                  # if the sequence has no moves and has no test at end, then it must be just a start comment

                  onlycommentstart <- TRUE
                  playendsound <- FALSE
                  runthis <- TRUE
                  dowait <- FALSE

               } else {

                  onlycommentstart <- FALSE
                  playendsound <- TRUE
                  runthis <- TRUE
                  dowait <- wait
                  waitforclick <- TRUE

                  if (timed) {

                     # check that time was not exceeded in timed mode

                     timepermitted <- timepermove * movestoplay

                     if (verbose) {
                        cat(style_bold("Moves played:  "), movestoplay, "\n")
                        cat(style_bold("Time permitted:"), timepermitted, "\n")
                        cat(style_bold("Time total:    "), timetotal, "\n")
                     }

                     if (timetotal > timepermitted) {
                        mistake <- TRUE
                        scoreadd <- min(adjustwrong, 100-score)
                        score <- score + scoreadd
                        .texttop(.text("tooslow", round(timetotal, digits=2), round(timepermitted, digits=2)))
                        .waitforclick()
                     }

                  } else {

                     sideindicator <- .drawsideindicator(sidetoplay, flip=flip)

                  }

                  opening <- .findopening(sub$moves[seq_len(i-1L),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening=opening, openings=openings, posnull=is.null(sub$pos))

                  # show end comment (either default or commentend)

                  if (is.null(sub$commentend)) {
                     if (mistake) {
                        .texttop(.text("keeppracticing"))
                     } else {
                        .texttop(.text("welldone"))
                     }
                  } else {
                     .texttop(sub$commentend)
                  }

                  # if isTRUE(sub$testend), carry out the test at the end of the sequence using annotations

                  if (isTRUE(sub$testend)) {
                     click1.x <- NULL
                     click1.y <- NULL
                     click2.x <- NULL
                     click2.y <- NULL
                     empty.square <- FALSE
                     switched.square <- FALSE
                     new.piece <- FALSE
                     button <- 0L
                     click.num <- 0
                     circlesvar <- ""
                     arrowsvar  <- ""
                     runtest <- TRUE
                     while (TRUE) {
                        click <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onMouseDown=mousedown, onMouseMove=mousemove, onMouseUp=mouseup, onKeybd=.keyfun)
                        if (is.character(click)) { # any key press takes the user to the dowait below ([f])
                           dosave <- FALSE
                           dowait <- TRUE
                           runtest <- FALSE
                           runthis <- FALSE
                           waitforclick <- FALSE
                           .texttop("")
                           break
                        }
                        if (is.null(click1.x) || is.null(click2.x) || is.null(click1.y) || is.null(click2.y))
                           next
                        if (is.na(click1.x) || is.na(click2.x) || is.na(click1.y) || is.na(click2.y))
                           next
                        if (identical(button, 0L)) {
                           if (nrow(circles) == 0L && nrow(arrows) == 0L) {
                              click.num <- 0
                              next
                           }
                           if (nrow(circles) >= 1L)
                              circlesvar <- paste0(apply(circles, 1, function(x) paste0("(",x[1],",",x[2],")")), collapse=";")
                           if (nrow(arrows) >= 1L)
                              arrowsvar <- paste0(apply(arrows, 1, function(x) paste0("(",x[1],",",x[2],",",x[3],",",x[4],")")), collapse=";")
                           break
                        }
                        if (identical(button, 2L)) {
                           dev.hold()
                           if (click1.x == click2.x && click1.y == click2.y) {
                              hascircle <- apply(circles, 1, function(x) isTRUE(x[1] == click1.x && x[2] == click1.y))
                              if (any(hascircle)) {
                                 .drawsquare(click1.x, click1.y, flip)
                                 .drawpiece(click1.x, click1.y, ifelse(flip, pos[9-click1.x,9-click1.y], pos[click1.x,click1.y]))
                                 circles <- circles[!hascircle,,drop=FALSE]
                                 checkpos <- as.numeric(.get("checkpos"))
                                 if (identical(checkpos, c(click1.x, click1.y)))
                                    .drawcheck(pos, flip=flip)
                                 .drawglyph(glyph)
                              } else {
                                 .drawcircle(click1.x, click1.y)
                                 circles <- rbind(circles, c(click1.x, click1.y))
                              }
                           } else {
                              tmp <- apply(arrows, 1, function(x) identical(x, c(click1.x, click1.y, click2.x, click2.y)))
                              if (any(tmp)) {
                                 .rmannot(pos, circles=circles, arrows=arrows, flip=flip, hold=FALSE)
                                 arrows <- arrows[!tmp,,drop=FALSE]
                                 .drawannot(circles=circles, arrows=arrows, glyph=glyph)
                              } else {
                                 .drawarrow(click1.x, click1.y, click2.x, click2.y)
                                 arrows <- rbind(arrows, c(click1.x, click1.y, click2.x, click2.y))
                                 .drawglyph(glyph) # redraw the glyph so it is always on top
                              }
                           }
                           .drawglyph(glyph)
                           dev.flush()
                        }
                     }
                     .rmannot(pos, circles=circles, arrows=arrows, flip=flip)
                     circles <- matrix(nrow=0, ncol=2)
                     arrows  <- matrix(nrow=0, ncol=4)
                     if (runtest) {
                        if (!identical(sort(strsplit(sub$symbolend$circles, ";", fixed=TRUE)[[1]]), sort(strsplit(circlesvar, ";", fixed=TRUE)[[1]])))
                           mistake <- TRUE
                        if (!identical(sort(strsplit(sub$symbolend$arrows, ";", fixed=TRUE)[[1]]), sort(strsplit(arrowsvar, ";", fixed=TRUE)[[1]])))
                           mistake <- TRUE
                        if (mistake) {
                           playsound(system.file("sounds", "error.ogg", package="chesstrainer"))
                           playendsound <- FALSE
                           scoreadd <- min(adjustwrong, 100-score)
                           score <- score + scoreadd
                        }
                     }
                  }

               }

               lastseq <- seqname

               if (mistake && repmistake) {
                  replast <- TRUE
                  filename <- seqname
               } else {
                  nextseqval <- sub$moves$nextseq[i-1L]
                  if (length(nextseqval) != 0L && !identical(nextseqval, "")) {
                     if (!endsWith(nextseqval, ".rds"))
                        nextseqval <- paste0(nextseqval, ".rds")
                     if (is.element(nextseqval, files)) {
                        nextseq <- TRUE
                        filename <- nextseqval
                        playendsound <- FALSE
                     }
                  }
               }

               # adjust the score (but only if no mistake was made)

               if (!mistake)
                  score <- max(1, round(score * multiplier))

               if (runthis) {

                  if (playendsound)
                     playsound(system.file("sounds", "complete.ogg", package="chesstrainer"))

                  # if sub$endmoves is not NULL, show alternative endmoves via arrows

                  if (!is.null(sub$endmoves)) {
                     harrows <- .parseannot(paste0(apply(sub$endmoves, 1, function(x) paste0("(",x[1],",",x[2],",",x[3],",",x[4],")")), collapse=";"), cols=4)
                     evalvals <- sub$endmoves$eval
                     .drawarrows(arrows=harrows, hint=TRUE, evalvals=evalvals, sidetoplay=ifelse(sidetoplay == "w", "b", "w"), allarrows=TRUE)
                  }

                  # show symbolend if it is not NULL

                  if (!is.null(sub$symbolend)) {
                     circles <- .parseannot(sub$symbolend$circles, cols=2)
                     arrows  <- .parseannot(sub$symbolend$arrows, cols=4)
                     .drawannot(circles=circles, arrows=arrows)
                  }

                  .drawglyph(glyph)

                  # if it is (stale)mate, show (stale)mate glyph(s) on king(s)

                  ismate <- isTRUE(endsWith(sub$moves$move[i-1L], "#"))
                  isdraw <- isTRUE(endsWith(sub$moves$move[i-1L], "%"))

                  if (ismate || isdraw) {
                     wkpos <- which(pos == "WK", arr.ind=TRUE)
                     bkpos <- which(pos == "BK", arr.ind=TRUE)
                     if (flip) {
                        wkpos <- 9 - wkpos
                        bkpos <- 9 - bkpos
                     }
                     if (sidetoplay == "w") {
                        kingpos <- rbind(wkpos, bkpos)
                     } else {
                        kingpos <- rbind(bkpos, wkpos)
                     }
                  }

                  if (ismate)
                     .drawglyph("#", x2y2=kingpos[1,])
                  if (isdraw) {
                     .drawglyph("\U000000BD", x2y2=kingpos[1,])
                     .drawglyph("\U000000BD", x2y2=kingpos[2,])
                  }

                  #if (!dowait && (!is.null(sub$commentend) || !is.null(sub$symbolend) || .isglyph(glyph) || (sidetoplay == "w" && !flip) || (sidetoplay == "s" && flip))) # to also wait if not ending on a player move
                  if (!onlycommentstart && !dowait && (!is.null(sub$commentend) || !is.null(sub$symbolend) || !is.null(sub$endmoves) || .isglyph(glyph) || ismate || isdraw))
                     .waitforclick()

                  rounds <- rounds + 1L

                  tmp <- data.frame(date=as.numeric(Sys.time()), round=rounds, score=score)

                  if (is.null(sub$player[[player]])) {
                     sub$player[[player]] <- tmp
                  } else {
                     sub$player[[player]] <- rbind(sub$player[[player]], tmp)
                  }

                  difficulty <- .difffun(sub$player[[player]]$score, difflen, diffmin, adjusthint, multiplier)

                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age=0, difficulty, i, totalmoves, selmode, k, seqno)

                  # increase session.seqsplayed and compute session.mean.scores

                  session.seqsplayed[session.length] <- session.seqsplayed[session.length] + 1L
                  session.mean.scores[[session.length]] <- c(session.mean.scores[[session.length]], mean(scores.all, na.rm=TRUE))

                  if (showgraph && !onlycommentstart) {
                     tmp <- .progressgraph(sub$player[[player]])
                     if (!identical(mar2, tmp$mar2)) {
                        mar2 <- tmp$mar2
                        settings$mar2 <- mar2
                        saveRDS(settings, file=file.path(configdir, "settings.rds"))
                     }
                     dev.hold()
                     .redrawpos(pos, flip=flip)
                     dev.flush()
                  }

                  dosave <- TRUE

               }

               contplay <- FALSE

               if (dowait) { # [f]

                  if (runthis) {

                     # always show evaluation bar at end even if eval is FALSE
                     if (!showeval[[mode]])
                        .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=TRUE)

                     # also show the Lichess bar (but only if not a (stale)mate / draw)
                     if (contliquery) {
                        if (token != "" && isonline && isTRUE(!grepl("[#%]$", sub$moves$move[i-1L])))
                           .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc, showout=FALSE)
                     } else {
                        if (isTRUE(!grepl("[#%]$", sub$moves$move[i-1L])))
                           .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc, showout=FALSE, onlycache=TRUE)
                     }

                  }

                  while (TRUE) {

                     if (waitforclick)
                        click <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onMouseDown=function(button,x,y) return(c(x,y,button)), onKeybd=.keyfun)

                     waitforclick <- TRUE

                     if (is.numeric(click) && identical(click[3], 0)) # left button goes to next sequence
                        break

                     if (.iskey(click, "next")) { # n goes to next sequence without saving without saving
                        dosave <- FALSE
                        break
                     }

                     if (.iskey(click, "replast") || (is.numeric(click) && identical(click[3], 1))) { # r or middle button repeats the sequence
                        .texttop(.text("replast"), sleep=0.75, showlast=FALSE)
                        replast <- TRUE
                        filename <- seqname
                        break
                     }

                     if (.iskey(click, "switchmode") || .iskey(click, "addnewseq") || .iskey(click, "addnewseqatpos") || (is.numeric(click) && identical(click[3], 2))) { # space, a/A, and right mouse button goes to add mode
                        dev.hold()
                        if (!contliquery)
                           .drawlibar(clear=TRUE)
                        if (unflip) {
                           flip <- !flip
                           unflip <- FALSE
                           list2env(.doflip(sub, pos, flip), envir=environment())
                           .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
                        } else {
                           .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), glyph=glyph, flip=flip, hold=FALSE)
                        }
                        if (ismate || isdraw)
                           .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
                        dev.flush()
                        saveRDS(sub, file=file.path(seqdir[seqdirpos], seqname))
                        dosave <- FALSE
                        glyph <- ""
                        oldmode <- "test"
                        mode <- "add"
                        assign("mode", mode, envir=.chesstrainer)
                        sub$player     <- NULL
                        sub$commentend <- NULL # TODO: move commentend to last comment?
                        sub$symbolend  <- NULL
                        sub$endmoves   <- NULL
                        sub$testend    <- NULL
                        sub$tags       <- NULL
                        show <- FALSE
                        showcomp <- TRUE
                        .texttop("")
                        .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
                        sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
                        fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
                        res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
                        evalval  <- res.sf$eval[1:multipv1]
                        bestmove <- res.sf$bestmove[1:multipv1]
                        #bestmove[.is.null(bestmove)] <- ""
                        matetype <- res.sf$matetype
                        sfproc   <- res.sf$sfproc
                        sfrun    <- res.sf$sfrun
                        if (contanalysis && identical(matetype, "none")) {
                           tmp <- .showbestmove(pos, flip, sidetoplay, sidetoplaystart, i, circles, arrows, harrows, glyph, bestmove, evalval, hintdepth, sfproc, sfrun, depth1, multipv1)
                           harrows  <- tmp$harrows
                           evalvals <- tmp$evalvals
                        }
                        .drawdepth(showeval[[mode]])
                        if (contliquery && identical(matetype, "none"))
                           .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
                        .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
                        contplay <- TRUE
                        break
                     }

                     if (.iskey(click, "playmode")) { # \ goes to play mode
                        dev.hold()
                        .drawlibar(clear=TRUE)
                        if (unflip) {
                           flip <- !flip
                           unflip <- FALSE
                           list2env(.doflip(sub, pos, flip), envir=environment())
                           .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
                        } else {
                           .rmannot(pos, circles=circles, arrows=rbind(arrows, harrows), glyph=glyph, flip=flip, hold=FALSE)
                        }
                        if (ismate || isdraw)
                           .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
                        dev.flush()
                        saveRDS(sub, file=file.path(seqdir[seqdirpos], seqname))
                        dosave <- FALSE
                        glyph <- ""
                        sub$moves <- sub$moves[seq_len(i-1L),,drop=FALSE]
                        oldmode <- "test"
                        mode <- "play"
                        assign("mode", mode, envir=.chesstrainer)
                        sub$player     <- NULL
                        sub$commentend <- NULL # TODO: move commentend to last comment?
                        sub$symbolend  <- NULL
                        sub$endmoves   <- NULL
                        sub$testend    <- NULL
                        sub$tags       <- NULL
                        show <- FALSE
                        showcomp <- TRUE
                        if (timed)
                           .drawtimer(clear=TRUE)
                        .texttop("")
                        .drawevalbar(sub$moves$eval[i-1L], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
                        sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
                        fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
                        compmove <- (flip && sidetoplay == "w") || (!flip && sidetoplay == "b")
                        if (compmove) {
                           res.sf <- .sf.eval(sfproc=sfproc, sfrun=ifelse(contliquery, FALSE, sfrun), depth=depth3, multipv=multipv1, sflim=sflim, fen=fen, compmove=TRUE)
                           evalval  <- res.sf$eval
                           bestmove <- res.sf$bestmove
                        } else {
                           res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
                           evalval  <- res.sf$eval[1:multipv1]
                           bestmove <- res.sf$bestmove[1:multipv1]
                           #bestmove[.is.null(bestmove)] <- ""
                        }
                        matetype <- res.sf$matetype
                        sfproc   <- res.sf$sfproc
                        sfrun    <- ifelse(contliquery, sfrun, res.sf$sfrun)
                        if (compmove && (contliquery || !is.na(sflim) || depth1 > depth3)) {
                           res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
                           evalval  <- res.sf$eval[1:multipv1]
                           matetype <- res.sf$matetype
                           sfproc   <- res.sf$sfproc
                           sfrun    <- res.sf$sfrun
                        }
                        if (compmove && contliquery) {
                           res.li <- .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
                           bestmove <- res.li$selmove # [d]
                        }
                        .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
                        contplay <- TRUE
                        break
                     }

                     if (.iskey(click, "setscore")) {
                        score <- .setscore(score)
                        dev.hold()
                        .redrawpos(pos, flip=flip)
                        .textbot(score=score, onlyscore=TRUE)
                        .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph)
                        if (ismate)
                           .drawglyph("#", x2y2=kingpos[1,])
                        if (isdraw) {
                           .drawglyph("\U000000BD", x2y2=kingpos[1,])
                           .drawglyph("\U000000BD", x2y2=kingpos[2,])
                        }
                        dev.flush()
                        sub$player[[player]]$score[length(sub$player[[player]]$score)] <- score
                        next
                     }

                     if (.iskey(click, "addbookmark")) {
                        bookmark <- seqname
                        if (file.exists(file.path(seqdir[seqdirpos], ".bookmarks"))) {
                           tmp <- try(read.table(file.path(seqdir[seqdirpos], ".bookmarks"), header=FALSE), silent=TRUE)
                           if (inherits(tmp, "try-error")) {
                              bookmarks <- bookmark
                           } else {
                              bookmarks <- unique(c(bookmark, tmp[[1]]))
                              bookmarks <- bookmarks[is.element(bookmarks, list.files(seqdir[seqdirpos], pattern="\\.rds$"))]
                           }
                        } else {
                           bookmarks <- bookmark
                        }
                        write.table(data.frame(bookmarks), file=file.path(seqdir[seqdirpos], ".bookmarks"), col.names=FALSE, row.names=FALSE, quote=FALSE)
                        .texttop(.text("bookmarked", bookmark), sleep=1.5)
                        next
                     }

                     if (.iskey(click, "openfenli")) {
                        eval(expr=switch1)
                        fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
                        cat(style_bold("FEN:"), fen, "\n")
                        eval(expr=switch2)
                        if (flip) {
                           fen <- paste0("https://lichess.org/analysis/standard/", gsub(" ", "_", fen, fixed=TRUE), "?color=black")
                        } else {
                           fen <- paste0("https://lichess.org/analysis/standard/", gsub(" ", "_", fen, fixed=TRUE), "?color=white")
                        }
                        browseURL(fen)
                        next
                     }

                     if (.iskey(click, "triggermistake")) {
                        scoreadd <- min(adjustwrong, 100-score)
                        score <- score + scoreadd
                        .textbot(score=score, onlyscore=TRUE)
                        sub$player[[player]]$score[length(sub$player[[player]]$score)] <- score
                        playsound(system.file("sounds", "error.ogg", package="chesstrainer"))
                        if (mistake && repmistake) {
                           replast <- TRUE
                           filename <- seqname
                        }
                        next
                     }

                     if (.iskey(click, "copyfen")) {
                        eval(expr=switch1)
                        fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i+1L)
                        cat(style_bold("FEN:"), fen, "\n")
                        eval(expr=switch2)
                        clipr::write_clip(fen, object_type="character")
                        .texttop(.text("copyfen"), sleep=0.75)
                        next
                     }

                     if (.iskey(click, "copyseqname")) {
                        eval(expr=switch1)
                        cat(seqnum, " ", seqname, "\n")
                        clipr::write_clip(seqname, object_type="character")
                        eval(expr=switch2)
                        next
                     }

                     if (.iskey(click, "progressgraph")) {
                        if (is.null(sub$player[[player]]$score))
                           next
                        tmp <- .progressgraph(sub$player[[player]])
                        if (!identical(mar2, tmp$mar2)) {
                           mar2 <- tmp$mar2
                           settings$mar2 <- mar2
                           saveRDS(settings, file=file.path(configdir, "settings.rds"))
                        }
                        dev.hold()
                        .redrawpos(pos, flip=flip)
                        .drawannot(circles=circles, arrows=arrows, harrows=harrows, glyph=glyph, hint=TRUE, evalvals=evalvals, sidetoplay=sidetoplay)
                        if (ismate)
                           .drawglyph("#", x2y2=kingpos[1,])
                        if (isdraw) {
                           .drawglyph("\U000000BD", x2y2=kingpos[1,])
                           .drawglyph("\U000000BD", x2y2=kingpos[2,])
                        }
                        dev.flush()
                        next
                     }

                     if (.iskey(click, "liquery") && !contliquery) {
                        if (is.null(token) || token == "") {
                           .texttop(.text("needtoken"), sleep=2)
                           next
                        }
                        if (!isonline) {
                           .texttop(.text("nointqueryli"), sleep=2)
                           next
                        }
                        assign("contliquery", TRUE, envir=.chesstrainer)
                        .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
                        assign("contliquery", FALSE, envir=.chesstrainer)
                        next
                     }

                     if (.iskey(click, "uselicache")) {
                        uselicache <- !uselicache
                        .texttop(.text("uselicache", uselicache), sleep=1.5)
                        assign("uselicache", uselicache, envir=.chesstrainer)
                        settings$uselicache <- uselicache
                        saveRDS(settings, file=file.path(configdir, "settings.rds"))
                        next
                     }

                     if (advanced && .iskey(click, "printmoves")) {
                        print(sub$moves)
                        next
                     }

                     if (advanced && .iskey(click, "printpos")) {
                        print(pos)
                        next
                     }

                     if (advanced && .iskey(click, "printsub")) {
                        print(sub)
                        next
                     }

                     if (advanced && .iskey(click, "verbose")) {
                        eval(expr=switch1)
                        .printverbose(selected, seqno, filename, lastseq, upsidedown, flip, unflip, replast, nextseq, oldmode, i, seqname, seqnum, score, rounds, totalmoves, show, showcomp, comment, bestmove, starteval, evalval, scoreadd, sidetoplay, givehint1, givehint2, mistake, timetotal, movesplayed, movestoplay, drawcircles, drawarrows, showstartcom, pos)
                        eval(expr=switch2)
                        next
                     }

                  }

               } # end of 'if (dowait) {}'

               if (!replast)
                  seqno <- .incrseqno(seqno, k, selmode, seqname, lastseq, nextseq, filename, files)

               if (dosave) {
                  if (unflip)
                     list2env(.doflip(sub, pos, !flip), envir=environment())
                  saveRDS(sub, file=file.path(seqdir[seqdirpos], seqname))
                  if (unflip)
                     list2env(.doflip(sub, pos, flip), envir=environment())
               }

               if (contplay)
                  next

               Sys.sleep(2*delay)

               if (!replast && k > 1L) {
                  if (selmode %in% c("sequential","sequential_len","sequential_mov","sequential_ran","age_oldest")) {
                     if (seqno == 1L) {
                        assign("seed", get(".Random.seed", envir=.GlobalEnv, inherits=FALSE), envir=.chesstrainer)
                        playsound(system.file("sounds", "finished.ogg", package="chesstrainer"))
                        .texttop(.text("finishedround"), sleep=2, showlast=FALSE)
                     }
                  } else {
                     anyabove <- sum(scores.selected >= target)
                     scores.selected[which(seqname == files)] <- score
                     if (dosave && selmode %in% c("score_random", "score_highest") && all(scores.selected < target) && anyabove) {
                        playsound(system.file("sounds", "finished.ogg", package="chesstrainer"))
                        .texttop(.text("belowtarget", target), sleep=2, showlast=FALSE)
                     }
                  }
               }

               run.rnd <- FALSE
               next

            }

         } else {

            i <- i + 1L
            sidetoplay <- ifelse(sidetoplay == "w", "b", "w")

         }

         if (mode %in% c("add","play","analysis")) {

            # here we are after the player move in add, play, or analysis mode

            fen <- .genfen(pos, flip, sidetoplay, sidetoplaystart, i)
            if (mode %in% c("add","analysis")) {
               # in add and analysis mode, get the evaluation and next bestmove using depth1
               res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
               evalval  <- res.sf$eval[1:multipv1]
               bestmove <- res.sf$bestmove[1:multipv1] # [d]
               #bestmove[.is.null(bestmove)] <- ""
            } else {
               # in play mode, get the evaluation and next bestmove using depth3 (with sflim), but we can skip this is contliquery is on
               res.sf <- .sf.eval(sfproc=sfproc, sfrun=ifelse(contliquery, FALSE, sfrun), depth=depth3, multipv=multipv1, sflim=sflim, fen=fen, compmove=TRUE)
               evalval  <- res.sf$eval
               bestmove <- res.sf$bestmove # [d]
            }
            matetype <- res.sf$matetype
            sfproc   <- res.sf$sfproc
            sfrun    <- ifelse(contliquery, sfrun, res.sf$sfrun)

            .touchsfcachefile(fen)
            .touchlicachefile(fen, lichessdb, speeds, ratings)

            # in play mode, run .sf.eval() one more time to base the actual evaluation on depth1 (and without sflim) and not depth3 or in case contliquery is on

            if (mode == "play" && (contliquery || !is.na(sflim) || depth1 > depth3)) {
               res.sf <- .sf.eval(sfproc=sfproc, sfrun=sfrun, depth=depth1, fen=fen)
               evalval  <- res.sf$eval[1:multipv1]
               matetype <- res.sf$matetype
               sfproc   <- res.sf$sfproc
               sfrun    <- res.sf$sfrun
            }

            .drawevalbar(evalval[1], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])

            # in play mode with contliquery, set bestmove to the one selected from the Lichess database

            if (mode == "play" && contliquery) {
               res.li <- .liquery(pos, flip, sidetoplay, sidetoplaystart, i, isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc)
               bestmove <- res.li$selmove # [d]
               Sys.sleep(max(1,4*delay)) # pause so that player can register whether their move was good or not
            }

            # if we are in analysis mode and make a move (i.e., we go into a new variation), then cut away the previous variation

            if (mode == "analysis")
               sub$moves <- sub$moves[seq_len(i-2L),,drop=FALSE]

            # determine the correct value for 'show' in sub

            if (mode == "add") {
               if (flip) {
                  showval <- ifelse(sidetoplay == "b", TRUE, show)
               } else {
                  showval <- ifelse(sidetoplay == "w", TRUE, show)
               }
               if (!showcomp)
                  showval <- FALSE
            } else {
               if (flip) {
                  showval <- sidetoplay == "b"
               } else {
                  showval <- sidetoplay == "w"
               }
            }

            # add the current move to sub

            sub$moves <- sub$moves[seq_len(i-2L),]
            sub$moves <- rbind(sub$moves, data.frame(x1=click1.x, y1=click1.y, x2=click2.x, y2=click2.y, show=showval, move=attr(pos,"move"), san=movesan, eval=evalval[1], comment=comment, circles=circlesvar, arrows=arrowsvar, glyph="", nextseq="", fen=fen))
            comment <- ""
            glyph <- ""

            # in add mode, check if there are sequences with the current position that occurred via a move transposition

            if (mode == "add" && showtransp && transposi >= i)
               transposi <- .findmovetransp(fen=fen, flip=flip, i=i, sub=sub, dat=dat.all.short, files=files.all, pos=sub$pos, contanalysis=contanalysis, movestoshow=movestoshow) # TODO: does this require updating to allow for multiple endmoves?

            # use the correct symbol if it is mate or draw by stalemate / threefold repetition / fifty-move rule

            if (identical(matetype, "mate")) {
               sub$moves$move[i-1L] <- sub("+", "#", sub$moves$move[i-1L], fixed=TRUE)
               sub$moves$san[i-1L] <- sub("+", "#", sub$moves$san[i-1L], fixed=TRUE)
            }

            if (identical(matetype, "stalemate")) {
               sub$moves$move[i-1L] <- paste0(sub$moves$move[i-1L], "%")
               sub$moves$san[i-1L] <- paste0(sub$moves$san[i-1L], "%")
            }

            threefold <- any(table(sapply(sub$moves$fen, .fenpart, parts=1:4)) == 3L)

            if (threefold) {
               sub$moves$move[i-1L] <- paste0(sub$moves$move[i-1L], "%")
               sub$moves$san[i-1L] <- paste0(sub$moves$san[i-1L], "%")
            }

            fifty <- identical(strsplit(fen, " ", fixed=TRUE)[[1]][5], "100")

            if (fifty) {
               sub$moves$move[i-1L] <- paste0(sub$moves$move[i-1L], "%")
               sub$moves$san[i-1L] <- paste0(sub$moves$san[i-1L], "%")
            }

            # add the move as an endmove if endmoves is not null ([e])

            if (!is.null(sub$endmoves)) {
               if (flip && sidetoplay == "w" || !flip && sidetoplay == "b") {
                  if (!is.element(sub$moves$move[i-1L], sub$endmoves$move)) {
                     sub$endmoves <- rbind(sub$endmoves, sub$moves[i-1L,,drop=FALSE])
                     rownames(sub$endmoves) <- paste0(i-1L, letters[seq_len(nrow(sub$endmoves))])
                  }
               } else {
                  sub$endmoves <- NULL # but erase endmoves if it is the wrong side to play
               }
            }

            # check for (stale)mate

            if (!identical(matetype, "none")) {
               .texttop(.text(matetype))
               if (matetype == "stalemate")
                  evalval <- 0
               .drawevalbar(evalval[1], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               if (mode %in% c("play","analysis")) {
                  playsound(system.file("sounds", "complete.ogg", package="chesstrainer"))
                  mode <- "analysis"
                  assign("mode", mode, envir=.chesstrainer)
                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
               }
               next
            }

            # check for threefold repetition

            if (threefold) {
               .texttop(.text("threefold"))
               evalval <- 0
               .drawevalbar(evalval[1], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               if (mode %in% c("play","analysis")) {
                  playsound(system.file("sounds", "complete.ogg", package="chesstrainer"))
                  mode <- "analysis"
                  assign("mode", mode, envir=.chesstrainer)
                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
               }
               next
            }

            # check fifty-move rule

            if (fifty) {
               .texttop(.text("fifty"))
               evalval <- 0
               .drawevalbar(evalval[1], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               if (mode %in% c("play","analysis")) {
                  playsound(system.file("sounds", "complete.ogg", package="chesstrainer"))
                  mode <- "analysis"
                  assign("mode", mode, envir=.chesstrainer)
                  .textbot(show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, selmode, k, seqno)
               }
               next
            }

         }

         # try to match the moves with the openings in the openings database

         opening <- .findopening(sub$moves[seq_len(i-1L),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening=opening, openings=openings, posnull=is.null(sub$pos))

         if (mode == "test") {

            if (isTRUE(sub$moves$show[i])) {

               # in test mode, let the trainer play the next move and increase i

               .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
               #.waitforclick()
               if (timed) {
                  .drawtimer(movestoplay, movesplayed, timetotal, timepermove)
               } else {
                  sideindicator <- .drawsideindicator(sidetoplay, flip=flip)
               }
               .texttop(sub$moves$comment[i])
               circles <- .parseannot(sub$moves$circles[i], cols=2)
               arrows  <- .parseannot(sub$moves$arrows[i], cols=4)
               glyph   <- sub$moves$glyph[i-1L]
               .drawglyph(glyph)
               if (nrow(circles) >= 1L || nrow(arrows) >= 1L) {
                  .drawannot(circles=circles, arrows=arrows, glyph=glyph)
                  .waitforclick()
                  .rmannot(pos, circles=circles, arrows=arrows, flip=flip)
               } else {
                  Sys.sleep(delay)
               }
               .rmannot(pos, glyph=glyph, flip=flip)
               pos <- .updateboard(pos, move=sub$moves[i,1:6], flip=flip, autoprom=TRUE)
               .drawevalbar(sub$moves$eval[i], i=i, starteval=starteval, flip=flip, showeval=showeval[[mode]])
               .texttop(sub$moves$comment[i])
               circles <- matrix(nrow=0, ncol=2)
               arrows  <- matrix(nrow=0, ncol=4)
               i <- i + 1L
               glyph <- sub$moves$glyph[i-1L]
               .drawglyph(glyph)
               sidetoplay <- ifelse(sidetoplay == "w", "b", "w")
               opening <- .findopening(sub$moves[seq_len(i-1L),1:4], pos=pos, flip=flip, sidetoplay=sidetoplay, sidetoplaystart=sidetoplaystart, i=i, opening=opening, openings=openings, posnull=is.null(sub$pos))

               fen <- .genfen(pos, flip, sidetoplay, sidetoplay, i)
               .touchsfcachefile(fen)
               .touchlicachefile(fen, lichessdb, speeds, ratings)

               if (isTRUE(sub$moves$show[i]))
                  Sys.sleep(delay)

            } else {

               .texttop("")

            }

         }

         .textbot(i=i, totalmoves=totalmoves, onlyi=TRUE)
         givehint1 <- FALSE
         givehint2 <- FALSE

         # go to [b]

      } # end of while (run.rnd) {}

      assign("x2y2", c(NA,NA), envir=.chesstrainer)

      # go to [a]

   } # end of while (run.all) {}

   return(invisible())

}
