.vizsettings <- function(cols.all, flip=FALSE, show=TRUE, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove, liout) {

   mode       <- .get("mode")
   timed      <- .get("timed")
   zenmode    <- .get("zenmode")
   x2y2       <- .get("x2y2")
   score      <- .get("score")
   lasteval   <- .get("lasteval")
   texttop    <- .get("texttop")
   assign("mode", "add", envir=.chesstrainer)
   assign("timed", FALSE, envir=.chesstrainer)
   assign("zenmode", FALSE, envir=.chesstrainer)
   assign("x2y2", c(2,5), envir=.chesstrainer)
   assign("texttop", "Lorem ipsum", envir=.chesstrainer)

   pos <- .get("pos")

   tab1 <- data.frame(x=cols.all, val=sapply(cols.all, function(x) .get(x), USE.NAMES=FALSE))
   tab1$explanation <- .text("colsetexpl")

   tab2 <- data.frame(x = c("cex", "cex.top", "cex.bot", "cex.eval", "cex.coords", "cex.matdiff", "cex.plots", "cex.glyphs", "cex.lichess"),
                      val = c(.get("cex"), .get("cex.top"), .get("cex.bot"), .get("cex.eval"), .get("cex.coords"), .get("cex.matdiff"), .get("cex.plots"), .get("cex.glyphs"), .get("cex.lichess")))
   tab2$explanation <- .text("cexsetexpl")

   tab <- rbind(tab1, c("", "", ""), tab2)

   tab <- rbind(tab, c("", "", ""))
   tab <- rbind(tab, c("scheme.brown", "", .text("scheme_brown")))
   tab <- rbind(tab, c("scheme.green", "", .text("scheme_green")))
   tab <- rbind(tab, c("scheme.blue",  "", .text("scheme_blue")))
   tab <- rbind(tab, c("scheme.gray",  "", .text("scheme_gray")))
   tab <- rbind(tab, c("scheme.light", "", .text("scheme_light")))

   names(tab) <- c("", "", "")

   numbers.col    <- which(startsWith(tab[,1], "col."))
   numbers.cex    <- which(startsWith(tab[,1], "cex"))
   numbers.scheme <- which(startsWith(tab[,1], "scheme."))

   dev.hold()

   .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
   .addrect(4, 2, col=.get("col.wrong"))
   .addrect(4, 3, col=.get("col.rect"))
   .addrect(4, 4, col=.get("col.hint"))
   .drawmatdiffsettings()
   .drawsquare(0, 4, flip, col=.get("col.square.be"))
   .drawsquare(0, 5, flip, col=.get("col.square.be"))
   .addrect(0, 4, .get("col.bg"))
   .addrect(0, 5, .get("col.bg"))
   .drawcircle(4, 5)
   .drawarrow(3, 6, 6, 6, col=.get("col.annot"))
   .drawarrow(3, 7, 6, 7, col=.get("col.best1"), width=1)
   .drawarrow(3, 8, 6, 8, col=.get("col.best2"), width=1)
   .drawsideindicator("w", flip=flip)
   .drawsideindicator("b", flip=flip, clear=FALSE)
   .drawevalbar(0.2, flip=flip)
   .drawlibar(totals=c(110,10,90))
   .drawtimer(settings=TRUE)
   .drawglyph("!!")
   .drawbox(1.18, 1.18, 3.82, 3.82)

   dev.flush()

   if (liout == 2) {
      out <- structure(list(move = c("e4", "d4", "c4", "\U0000265Ef3", "e3", "g3", "b3", "f4", "d3", "b4", "\U0000265Ec3", "g4", "total"), `%` = c(61, 26, 4, 3, 1, 1, 1, 1, 1, 1, 0, 0, 100), total = c("2.1B", "907.1M", "125.8M", "115.2M", "46.7M", "39.6M", "37.3M", "34.7M", "16.5M", "16.4M", "13.4M", "9.7M", "3.5B"), `white%` = c(49, 50, 51, 51, 47, 49, 49, 50, 46, 51, 49, 49, 49), `draw%` = c(5, 5, 5, 5, 4, 5, 5, 4, 5, 5, 5, 4, 5), `black%` = c(46, 45, 44, 44, 49, 46, 46, 46, 49, 44, 46, 47, 46)), row.names = c(NA, -13L), class = "data.frame")
      .updateliwin(out)
   }

   while (TRUE) {
      .flush()
      cat(style_bold(.text("currentsettings")))
      print(tab, right=FALSE, print.gap=3)
      cat("\n")
      resp <- readline(prompt=style_bold(.text("whichsetting")))
      if (identical(resp, ""))
         break
      if (grepl("^[1-9][0-9]*$", resp)) {
         number <- round(as.numeric(resp))
         if (number < 1 || number > nrow(tab))
            next
         if (number %in% which(tab[,1] == ""))
            next
         if (number %in% numbers.col)
            val <- readline(prompt=style_bold(.text("colval", tab[number,2])))
         if (number %in% numbers.cex)
            val <- readline(prompt=style_bold(.text("cexval", tab[number,2])))
         if (number %in% numbers.scheme) {
            if (number == which(tab[,1] == "scheme.brown"))
               scheme <- c(col.bg="#211b12", col.fg="gray75", col.square.l="#f0d9b5", col.square.d="#b58863", col.top="#b09d7f", col.bot="#b09d7f", col.help="#b09d7f", col.border="#63462e", col.rect="darkseagreen4", col.square.be="#6b6b6b")
            if (number == which(tab[,1] == "scheme.green"))
               scheme <- c(col.bg="#211b12", col.fg="gray75", col.square.l="#ffffdd", col.square.d="#86a666", col.top="#aabbaa", col.bot="#aabbaa", col.help="#aabbaa", col.border="#335533", col.rect="gray42", col.square.be="#6b6b6b")
            if (number == which(tab[,1] == "scheme.blue"))
               scheme <- c(col.bg="#101010", col.fg="gray75", col.square.l="#dee3e6", col.square.d="#8ca2ad", col.top="#7f99b0", col.bot="#7f99b0", col.help="#7f99b0", col.border="#2e5163", col.rect="gray42", col.square.be="#6b6b6b")
            if (number == which(tab[,1] == "scheme.gray"))
               scheme <- c(col.bg="#101010", col.fg="gray75", col.square.l="#a9a9a9", col.square.d="#6b6b6b", col.top="#aeaeae", col.bot="#aeaeae", col.help="#aeaeae", col.border="#646464", col.rect="darkseagreen4", col.square.be="gray30")
            if (number == which(tab[,1] == "scheme.light"))
               scheme <- c(col.bg="gray90", col.fg="gray25", col.square.l="#a9a9a9", col.square.d="#6b6b6b", col.top="gray25", col.bot="gray25", col.help="gray25", col.border="#646464", col.rect="darkseagreen4", col.square.be="gray30")
            tab[which(tab[,1] %in% names(scheme)),2] <- unname(scheme)
            for (j in 1:length(scheme))
               assign(names(scheme[j]), unname(scheme[j]), envir=.chesstrainer)
         }
         if (number %in% c(numbers.col, numbers.cex)) {
            val <- trimws(val)
            if (identical(val, ""))
               next
            if (number %in% numbers.col) {
               if (!(is.element(val, colors()) || grepl("^#[0-9A-Fa-f]{6}(?:[0-9A-Fa-f]{2})?$", val)))
                  next
               assign(tab[number,1], val, envir=.chesstrainer)
               tab[number,2] <- val
            }
            if (number %in% numbers.cex) {
               if (!grepl("^[0-9.]+$", val))
                  next
               cex <- as.numeric(val)
               cex[cex < 0.1] <- 0.1
               assign(tab[number,1], cex, envir=.chesstrainer)
               tab[number,2] <- cex
            }
         }
         dev.hold()
         .redrawall(pos, flip, show, showcomp, player, seqdir, seqdirpos, seqname, seqnum, opening, score, rounds, age, difficulty, i, totalmoves, sidetoplay, selmode, k, seqno, movestoplay, movesplayed, timetotal, timepermove)
         .addrect(4, 2, col=.get("col.wrong"))
         .addrect(4, 3, col=.get("col.rect"))
         .addrect(4, 4, col=.get("col.hint"))
         .drawmatdiffsettings()
         .drawsquare(0, 4, flip, col=.get("col.square.be"))
         .drawsquare(0, 5, flip, col=.get("col.square.be"))
         .addrect(0, 4, .get("col.bg"))
         .addrect(0, 5, .get("col.bg"))
         .drawcircle(4, 5)
         .drawarrow(3, 6, 6, 6, col=.get("col.annot"))
         .drawarrow(3, 7, 6, 7, col=.get("col.best1"), width=1)
         .drawarrow(3, 8, 6, 8, col=.get("col.best2"), width=1)
         .drawsideindicator("w", flip=flip)
         .drawsideindicator("b", flip=flip, clear=FALSE)
         .drawevalbar(0.2, flip=flip)
         .drawlibar(totals=c(110,10,90))
         .drawtimer(settings=TRUE)
         .drawglyph("!!")
         .drawbox(1.18, 1.18, 3.82, 3.82)
         dev.flush()
         if (liout == 2)
            .updateliwin(out)
      }
   }

   assign("mode", mode, envir=.chesstrainer)
   assign("timed", timed, envir=.chesstrainer)
   assign("zenmode", zenmode, envir=.chesstrainer)
   assign("x2y2", x2y2, envir=.chesstrainer)
   assign("score", score, envir=.chesstrainer)
   assign("lasteval", lasteval, envir=.chesstrainer)
   assign("texttop", texttop, envir=.chesstrainer)

   return()

}

.mainsettings <- function(devhold, lang, piecesymbols, showeval, showlibar, showcoords, showmatdiff, showbestnumber, san, timed, zenmode, wait, repmistake, showgraph, compseq, showtransp, mar, volume, delay, sleepadj, entriesperpage) {

   col.help  <- .get("col.help")
   font.mono <- .get("font.mono")
   col.text  <- .get("col.square.d")

   restart <- FALSE

   if (devhold)
      dev.hold()

   .drawbox()

   cex <- 0.9
   cex.mult <- 0.8

   title.xpos <- 1.5
   title.ypos <- c(8.2 - 0.5 * c(0:3), 6.1 - 0.3 * c(0:5), 4.1 - 1.00 * c(0:2))

   box.xpos.1 <- 1.7
   boxtext.xpos.1 <- 1.9
   box.xpos.2 <- 5.2
   boxtext.xpos.2 <- 5.4

   text(title.xpos, title.ypos[1],  .text("lang:"),              pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[2],  .text("piecesymbols:"),      pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[3],  .text("evalbar:"),           pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[4],  .text("showlibar:"),         pos=4, cex=cex, family=font.mono, col=col.help, font=2)

   text(boxtext.xpos.1, title.ypos[5],  .text("showcoords"),     pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(boxtext.xpos.2, title.ypos[5],  .text("showmatdiff"),    pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(boxtext.xpos.1, title.ypos[6],  .text("showbestnumber"), pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(boxtext.xpos.2, title.ypos[6],  .text("san"),            pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(boxtext.xpos.1, title.ypos[7],  .text("timed"),          pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(boxtext.xpos.2, title.ypos[7],  .text("zenmode"),        pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(boxtext.xpos.1, title.ypos[8],  .text("wait"),           pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(boxtext.xpos.2, title.ypos[8],  .text("repmistake"),     pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(boxtext.xpos.1, title.ypos[9],  .text("compseq"),        pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(boxtext.xpos.2, title.ypos[9],  .text("showtransp"),     pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(boxtext.xpos.1, title.ypos[10], .text("showgraph"),      pos=4, cex=cex, family=font.mono, col=col.help, font=2)

   text(title.xpos, title.ypos[11], .text("mar"),                pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(5.2,        title.ypos[11], .text("volume"),             pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[12], .text("delay"),              pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(5.2,        title.ypos[12], .text("sleepadj"),           pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[13], .text("entriesperpage"),     pos=4, cex=cex, family=font.mono, col=col.help, font=2)

   lang.opts <- c("en", "de")
   lang.xpos <- 3.5
   lang.ypos <- title.ypos[1]
   lang.txt  <- c("English", "Deutsch")
   lang.on   <- lang.opts == lang
   lang.box  <- list()
   for (i in seq_along(lang.txt)) {
      lang.box[[i]] <- .drawbutton(lang.xpos[i], lang.ypos, text=lang.txt[i], len=max(nchar(lang.txt)), on=lang.on[i], cex=cex)
      lang.xpos <- c(lang.xpos, lang.box[[i]][3] + 0.2)
   }

   piecesymbols.opts <- 1:3
   piecesymbols.xpos <- 3.5
   piecesymbols.ypos <- title.ypos[2]
   piecesymbols.txt  <- c("\U0000265A\U0000265B\U0000265C\U0000265D\U0000265E", "KQRBN", "KDTLS")
   piecesymbols.on   <- piecesymbols.opts == piecesymbols
   piecesymbols.box  <- list()
   for (i in seq_along(piecesymbols.txt)) {
      piecesymbols.box[[i]] <- .drawbutton(piecesymbols.xpos[i], piecesymbols.ypos, text=piecesymbols.txt[i], len=max(nchar(piecesymbols.txt)), on=piecesymbols.on[i], cex=cex)
      piecesymbols.xpos <- c(piecesymbols.xpos, piecesymbols.box[[i]][3] + 0.2)
   }

   showeval.opts <- rep(TRUE, 4L)
   showeval.xpos <- 3.5
   showeval.ypos <- title.ypos[3]
   showeval.txt  <- c(.text("addmode"), .text("testmode"), .text("playmode"), .text("analysismode"))
   showeval.on   <- showeval.opts == strsplit(showeval, ",", fixed=TRUE)[[1]]
   showeval.box  <- list()
   for (i in seq_along(showeval.txt)) {
      showeval.box[[i]] <- .drawbutton(showeval.xpos[i], showeval.ypos, text=showeval.txt[i], len=max(nchar(showeval.txt)), on=showeval.on[i], cex=cex)
      showeval.xpos <- c(showeval.xpos, showeval.box[[i]][3] + 0.2)
   }

   showlibar.on   <- c(showlibar, !showlibar)
   showlibar.xpos <- 3.5
   showlibar.ypos <- title.ypos[4]
   showlibar.txt  <- c(.text("on"), .text("off"))
   showlibar.box  <- list()
   for (i in seq_along(showlibar.txt)) {
      showlibar.box[[i]] <- .drawbutton(showlibar.xpos[i], showlibar.ypos, text=showlibar.txt[i], len=max(nchar(showlibar.txt)), on=showlibar.on[i], cex=cex)
      showlibar.xpos <- c(showlibar.xpos, showlibar.box[[i]][3] + 0.2)
   }

   showcoords.xpos <- box.xpos.1
   showcoords.ypos <- title.ypos[5]
   showcoords.box <- .drawcheckbox(showcoords.xpos, showcoords.ypos, on=showcoords, cex=cex)

   showmatdiff.xpos <- box.xpos.2
   showmatdiff.ypos <- title.ypos[5]
   showmatdiff.box <- .drawcheckbox(showmatdiff.xpos, showmatdiff.ypos, on=showmatdiff, cex=cex)

   showbestnumber.xpos <- box.xpos.1
   showbestnumber.ypos <- title.ypos[6]
   showbestnumber.box <- .drawcheckbox(showbestnumber.xpos, showbestnumber.ypos, on=showbestnumber, cex=cex)

   san.xpos <- box.xpos.2
   san.ypos <- title.ypos[6]
   san.box <- .drawcheckbox(san.xpos, san.ypos, on=san, cex=cex)

   timed.xpos <- box.xpos.1
   timed.ypos <- title.ypos[7]
   timed.box <- .drawcheckbox(timed.xpos, timed.ypos, on=timed, cex=cex)

   zenmode.xpos <- box.xpos.2
   zenmode.ypos <- title.ypos[7]
   zenmode.box <- .drawcheckbox(zenmode.xpos, zenmode.ypos, on=zenmode, cex=cex)

   wait.xpos <- box.xpos.1
   wait.ypos <- title.ypos[8]
   wait.box <- .drawcheckbox(wait.xpos, wait.ypos, on=wait, cex=cex)

   repmistake.xpos <- box.xpos.2
   repmistake.ypos <- title.ypos[8]
   repmistake.box <- .drawcheckbox(repmistake.xpos, repmistake.ypos, on=repmistake, cex=cex)

   compseq.xpos <- box.xpos.1
   compseq.ypos <- title.ypos[9]
   compseq.box <- .drawcheckbox(compseq.xpos, compseq.ypos, on=compseq, cex=cex)

   showtransp.xpos <- box.xpos.2
   showtransp.ypos <- title.ypos[9]
   showtransp.box <- .drawcheckbox(showtransp.xpos, showtransp.ypos, on=showtransp, cex=cex)

   showgraph.xpos <- box.xpos.1
   showgraph.ypos <- title.ypos[10]
   showgraph.box <- .drawcheckbox(showgraph.xpos, showgraph.ypos, on=showgraph, cex=cex)

   mar.xpos <- c(1.7,4.5)
   mar.ypos <- title.ypos[11] - 0.4 * (title.ypos[11]-title.ypos[12])
   mar.box  <- .drawslider(x=mar.xpos, mar.ypos, xlab=c(1,10), cex=cex*cex.mult)
   .updateslider(NULL, mar.ypos, oldval=mar[1], xlim=mar.xpos, range=c(1,10), round=0.5, cex=cex*cex.mult)

   volume.xpos <- c(5.4,8)
   volume.ypos <- title.ypos[11] - 0.4 * (title.ypos[11]-title.ypos[12])
   volume.box  <- .drawslider(x=volume.xpos, volume.ypos, xlab=c(0,100), cex=cex*cex.mult)
   .updateslider(NULL, volume.ypos, oldval=volume, xlim=volume.xpos, range=c(0,100), round=TRUE, cex=cex*cex.mult)

   delay.xpos <- c(1.7,4.5)
   delay.ypos <- title.ypos[12] - 0.4 * (title.ypos[11]-title.ypos[12])
   delay.box  <- .drawslider(x=delay.xpos, delay.ypos, xlab=c(0,2), cex=cex*cex.mult)
   .updateslider(NULL, delay.ypos, oldval=delay, xlim=delay.xpos, range=c(0,2), round=0.05, cex=cex*cex.mult)

   sleepadj.xpos <- c(5.4,8)
   sleepadj.ypos <- title.ypos[12] - 0.4 * (title.ypos[11]-title.ypos[12])
   sleepadj.box  <- .drawslider(x=sleepadj.xpos, sleepadj.ypos, xlab=c(0,2), cex=cex*cex.mult)
   .updateslider(NULL, sleepadj.ypos, oldval=sleepadj, xlim=sleepadj.xpos, range=c(0,2), round=0.1, cex=cex*cex.mult)

   entriesperpage.xpos <- c(1.7,4.5)
   entriesperpage.ypos <- title.ypos[13] - 0.4 * (title.ypos[11]-title.ypos[12])
   entriesperpage.box  <- .drawslider(x=entriesperpage.xpos, entriesperpage.ypos, xlab=c(5,40), cex=cex*cex.mult)
   .updateslider(NULL, entriesperpage.ypos, oldval=entriesperpage, xlim=entriesperpage.xpos, range=c(5,40), round=TRUE, cex=cex*cex.mult)

   dev.flush()

   .mousedownfun <- function(button,x,y) {
      if (length(button) == 0L)
         button <- 3
      button <<- button
      xy1 <<- .calcxy(x, y, plt)
      return(NULL)
   }

   .mouseupfun <- function(button,x,y) {
      xy2 <<- .calcxy(x, y, plt)
      return(1)
   }

   while (TRUE) {

      plt <- par("plt")

      button <- NULL
      xy1 <- NULL
      xy2 <- NULL

      resp <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onMouseDown=.mousedownfun, onMouseUp=.mouseupfun, onKeybd=.keyfun)

      if (is.numeric(resp)) {

         if (button == 2)
            break

         if (button != 0)
            next

         if (xy1[1] <= 1 || xy1[1] >= 9 || xy1[2] <= 1 || xy1[2] >= 9)
            break

         hit <- sapply(lang.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            if (lang.on[i])
               next
            lang.on <- !lang.on
            for (i in seq_along(lang.txt)) {
               .drawbutton(lang.xpos[i], lang.ypos, text=lang.txt[i], len=max(nchar(lang.txt)), on=lang.on[i], cex=cex)
            }
            lang <- lang.opts[lang.on]
            restart <- TRUE
            break
         }

         hit <- sapply(piecesymbols.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            if (piecesymbols.on[i])
               next
            piecesymbols.on <- rep(FALSE, length(piecesymbols.on))
            piecesymbols.on[i] <- TRUE
            for (i in seq_along(piecesymbols.txt)) {
               .drawbutton(piecesymbols.xpos[i], piecesymbols.ypos, text=piecesymbols.txt[i], len=max(nchar(piecesymbols.txt)), on=piecesymbols.on[i], cex=cex)
            }
            piecesymbols <- piecesymbols.opts[piecesymbols.on]
            next
         }

         hit <- sapply(showeval.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            showeval.on[i] <- !showeval.on[i]
            .drawbutton(showeval.xpos[i], showeval.ypos, text=showeval.txt[i], len=max(nchar(showeval.txt)), on=showeval.on[i], cex=cex)
            next
         }

         hit <- sapply(showlibar.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            if (showlibar.on[i])
               next
            showlibar.on <- !showlibar.on
            for (i in seq_along(showlibar.txt)) {
               .drawbutton(showlibar.xpos[i], showlibar.ypos, text=showlibar.txt[i], len=max(nchar(showlibar.txt)), on=showlibar.on[i], cex=cex)
            }
            next
         }

         hit <- xy1[1] >= showcoords.box[1] & xy1[2] >= showcoords.box[2] & xy1[1] <= showcoords.box[3] & xy1[2] <= showcoords.box[4]
         if (hit) {
            showcoords <- !showcoords
            .drawcheckbox(showcoords.xpos, showcoords.ypos, on=showcoords, cex=cex)
            next
         }

         hit <- xy1[1] >= showmatdiff.box[1] & xy1[2] >= showmatdiff.box[2] & xy1[1] <= showmatdiff.box[3] & xy1[2] <= showmatdiff.box[4]
         if (hit) {
            showmatdiff <- !showmatdiff
            .drawcheckbox(showmatdiff.xpos, showmatdiff.ypos, on=showmatdiff, cex=cex)
            next
         }

         hit <- xy1[1] >= showbestnumber.box[1] & xy1[2] >= showbestnumber.box[2] & xy1[1] <= showbestnumber.box[3] & xy1[2] <= showbestnumber.box[4]
         if (hit) {
            showbestnumber <- !showbestnumber
            .drawcheckbox(showbestnumber.xpos, showbestnumber.ypos, on=showbestnumber, cex=cex)
            next
         }

         hit <- xy1[1] >= san.box[1] & xy1[2] >= san.box[2] & xy1[1] <= san.box[3] & xy1[2] <= san.box[4]
         if (hit) {
            san <- !san
            .drawcheckbox(san.xpos, san.ypos, on=san, cex=cex)
            next
         }

         hit <- xy1[1] >= timed.box[1] & xy1[2] >= timed.box[2] & xy1[1] <= timed.box[3] & xy1[2] <= timed.box[4]
         if (hit) {
            timed <- !timed
            .drawcheckbox(timed.xpos, timed.ypos, on=timed, cex=cex)
            next
         }

         hit <- xy1[1] >= zenmode.box[1] & xy1[2] >= zenmode.box[2] & xy1[1] <= zenmode.box[3] & xy1[2] <= zenmode.box[4]
         if (hit) {
            zenmode <- !zenmode
            .drawcheckbox(zenmode.xpos, zenmode.ypos, on=zenmode, cex=cex)
            next
         }

         hit <- xy1[1] >= wait.box[1] & xy1[2] >= wait.box[2] & xy1[1] <= wait.box[3] & xy1[2] <= wait.box[4]
         if (hit) {
            wait <- !wait
            .drawcheckbox(wait.xpos, wait.ypos, on=wait, cex=cex)
            next
         }

         hit <- xy1[1] >= repmistake.box[1] & xy1[2] >= repmistake.box[2] & xy1[1] <= repmistake.box[3] & xy1[2] <= repmistake.box[4]
         if (hit) {
            repmistake <- !repmistake
            .drawcheckbox(repmistake.xpos, repmistake.ypos, on=repmistake, cex=cex)
            next
         }

         hit <- xy1[1] >= compseq.box[1] & xy1[2] >= compseq.box[2] & xy1[1] <= compseq.box[3] & xy1[2] <= compseq.box[4]
         if (hit) {
            compseq <- !compseq
            .drawcheckbox(compseq.xpos, compseq.ypos, on=compseq, cex=cex)
            next
         }

         hit <- xy1[1] >= showtransp.box[1] & xy1[2] >= showtransp.box[2] & xy1[1] <= showtransp.box[3] & xy1[2] <= showtransp.box[4]
         if (hit) {
            showtransp <- !showtransp
            .drawcheckbox(showtransp.xpos, showtransp.ypos, on=showtransp, cex=cex)
            next
         }

         hit <- xy1[1] >= showgraph.box[1] & xy1[2] >= showgraph.box[2] & xy1[1] <= showgraph.box[3] & xy1[2] <= showgraph.box[4]
         if (hit) {
            showgraph <- !showgraph
            .drawcheckbox(showgraph.xpos, showgraph.ypos, on=showgraph, cex=cex)
            next
         }

         hit <- xy1[1] >= mar.box[1] & xy1[2] >= mar.box[2] & xy1[1] <= mar.box[3] & xy1[2] <= mar.box[4]
         if (hit) {
            oldmar <- mar
            mar <- .updateslider(xy2[1], mar.ypos, oldval=mar[1], xlim=mar.xpos, range=c(1,10), round=0.5, cex=cex*cex.mult)
            mar <- rep(mar, 4)
            if (!identical(oldmar, mar)) {
               assign("mar", mar, envir=.chesstrainer)
               restart <- TRUE
               break
            }
            next
         }

         hit <- xy1[1] >= volume.box[1] & xy1[2] >= volume.box[2] & xy1[1] <= volume.box[3] & xy1[2] <= volume.box[4]
         if (hit) {
            volume <- .updateslider(xy2[1], volume.ypos, oldval=volume, xlim=volume.xpos, range=c(0,100), round=TRUE, cex=cex*cex.mult)
            assign("volume", volume, envir=.chesstrainer)
            playsound(system.file("sounds", "move.ogg", package="chesstrainer"))
            next
         }

         hit <- xy1[1] >= delay.box[1] & xy1[2] >= delay.box[2] & xy1[1] <= delay.box[3] & xy1[2] <= delay.box[4]
         if (hit) {
            delay <- .updateslider(xy2[1], delay.ypos, oldval=delay, xlim=delay.xpos, range=c(0,2), round=0.05, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= sleepadj.box[1] & xy1[2] >= sleepadj.box[2] & xy1[1] <= sleepadj.box[3] & xy1[2] <= sleepadj.box[4]
         if (hit) {
            sleepadj <- .updateslider(xy2[1], sleepadj.ypos, oldval=sleepadj, xlim=sleepadj.xpos, range=c(0,2), round=0.05, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= entriesperpage.box[1] & xy1[2] >= entriesperpage.box[2] & xy1[1] <= entriesperpage.box[3] & xy1[2] <= entriesperpage.box[4]
         if (hit) {
            entriesperpage <- .updateslider(xy2[1], entriesperpage.ypos, oldval=entriesperpage, xlim=entriesperpage.xpos, range=c(5,40), round=TRUE, cex=cex*cex.mult)
            next
         }

      }

      if (.iskey(resp, "mainsettings") || .iskey(resp, "quit") || .iskey(resp, "escape"))
         break

   }

   showeval <- setNames(showeval.on, c("add", "test", "play", "analysis"))
   showlibar <- showlibar.on[1]

   out <- list(lang=lang, piecesymbols=piecesymbols, showeval=showeval, showlibar=showlibar, showcoords=showcoords, showmatdiff=showmatdiff, showbestnumber=showbestnumber, san=san, timed=timed, zenmode=zenmode, wait=wait, repmistake=repmistake,
               showgraph=showgraph, compseq=compseq, showtransp=showtransp, mar=mar, volume=volume, delay=delay, sleepadj=sleepadj, entriesperpage=entriesperpage, restart=restart)

   #.erase(1, 1, 9, 9)

   return(out)

}

.miscsettings <- function(multiplier, adjustwrong, adjusthint, timepermove, movestoshow, idletime, mintime, evalsteps, target) {

   col.help  <- .get("col.help")
   font.mono <- .get("font.mono")
   col.text  <- .get("col.square.d")

   dev.hold()

   .drawbox()

   cex <- 0.9
   cex.mult <- 0.8

   title.xpos <- 1.5
   title.ypos <- c(8.2 - 1.15 * c(0:7))

   text(title.xpos, title.ypos[1], .text("multiplier"),  pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[2], .text("adjustwrong"), pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(5.2,        title.ypos[2], .text("adjusthint"),  pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[3], .text("timepermove"), pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(5.2,        title.ypos[3], .text("movestoshow"), pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[4], .text("idletime"),    pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[5], .text("mintime"),     pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[6], .text("evalsteps"),   pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(5.2,        title.ypos[6], .text("target"),      pos=4, cex=cex, family=font.mono, col=col.help, font=2)

   multiplier.xpos <- c(1.7,8)
   multiplier.ypos <- title.ypos[1] - 0.4 * (title.ypos[1]-title.ypos[2])
   multiplier.box  <- .drawslider(x=multiplier.xpos, multiplier.ypos, xlab=c(0,1), cex=cex*cex.mult)
   .updateslider(NULL, multiplier.ypos, oldval=multiplier, xlim=multiplier.xpos, range=c(0,1), round=0.01, cex=cex*cex.mult)

   adjustwrong.xpos <- c(1.7,4.5)
   adjustwrong.ypos <- title.ypos[2] - 0.4 * (title.ypos[2]-title.ypos[3])
   adjustwrong.box  <- .drawslider(x=adjustwrong.xpos, adjustwrong.ypos, xlab=c(0,100), cex=cex*cex.mult)
   .updateslider(NULL, adjustwrong.ypos, oldval=adjustwrong, xlim=adjustwrong.xpos, range=c(0,100), round=TRUE, cex=cex*cex.mult)

   adjusthint.xpos <- c(5.4,8)
   adjusthint.ypos <- title.ypos[2] - 0.4 * (title.ypos[2]-title.ypos[3])
   adjusthint.box  <- .drawslider(x=adjusthint.xpos, adjusthint.ypos, xlab=c(0,100), cex=cex*cex.mult)
   .updateslider(NULL, adjusthint.ypos, oldval=adjusthint, xlim=adjusthint.xpos, range=c(0,100), round=TRUE, cex=cex*cex.mult)

   timepermove.xpos <- c(1.7,4.5)
   timepermove.ypos <- title.ypos[3] - 0.4 * (title.ypos[3]-title.ypos[4])
   timepermove.box  <- .drawslider(x=timepermove.xpos, timepermove.ypos, xlab=c(1,20), cex=cex*cex.mult)
   .updateslider(NULL, timepermove.ypos, oldval=timepermove, xlim=timepermove.xpos, range=c(1,20), round=TRUE, cex=cex*cex.mult)

   movestoshow.xpos <- c(5.4,8)
   movestoshow.ypos <- title.ypos[3] - 0.4 * (title.ypos[3]-title.ypos[4])
   movestoshow.box  <- .drawslider(x=movestoshow.xpos, movestoshow.ypos, xlab=c(0,20), cex=cex*cex.mult)
   .updateslider(NULL, movestoshow.ypos, oldval=movestoshow, xlim=movestoshow.xpos, range=c(0,20), round=TRUE, cex=cex*cex.mult)

   idletime.xpos <- c(1.7,8)
   idletime.ypos <- title.ypos[4] - 0.4 * (title.ypos[4]-title.ypos[5])
   idletime.box  <- .drawslider(x=idletime.xpos, idletime.ypos, xlab=c(1,240), cex=cex*cex.mult)
   .updateslider(NULL, idletime.ypos, oldval=idletime, xlim=idletime.xpos, range=c(1,240), round=TRUE, cex=cex*cex.mult)

   mintime.xpos <- c(1.7,8)
   mintime.ypos <- title.ypos[5] - 0.4 * (title.ypos[5]-title.ypos[6])
   mintime.box  <- .drawslider(x=mintime.xpos, mintime.ypos, xlab=c(1,240), cex=cex*cex.mult)
   .updateslider(NULL, mintime.ypos, oldval=mintime, xlim=mintime.xpos, range=c(1,240), round=TRUE, cex=cex*cex.mult)

   evalsteps.xpos <- c(1.7,4.5)
   evalsteps.ypos <- title.ypos[6] - 0.4 * (title.ypos[6]-title.ypos[7])
   evalsteps.box  <- .drawslider(x=evalsteps.xpos, evalsteps.ypos, xlab=c(2,20), cex=cex*cex.mult)
   .updateslider(NULL, evalsteps.ypos, oldval=evalsteps, xlim=evalsteps.xpos, range=c(2,20), round=TRUE, cex=cex*cex.mult)

   target.xpos <- c(5.4,8)
   target.ypos <- title.ypos[6] - 0.4 * (title.ypos[6]-title.ypos[7])
   target.box  <- .drawslider(x=target.xpos, target.ypos, xlab=c(0,100), cex=cex*cex.mult)
   .updateslider(NULL, target.ypos, oldval=target, xlim=target.xpos, range=c(0,100), round=TRUE, cex=cex*cex.mult)

   dev.flush()

   .mousedownfun <- function(button,x,y) {
      if (length(button) == 0L)
         button <- 3
      button <<- button
      xy1 <<- .calcxy(x, y, plt)
      return(NULL)
   }

   .mouseupfun <- function(button,x,y) {
      xy2 <<- .calcxy(x, y, plt)
      return(1)
   }

   while (TRUE) {

      plt <- par("plt")

      button <- NULL
      xy1 <- NULL
      xy2 <- NULL

      resp <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onMouseDown=.mousedownfun, onMouseUp=.mouseupfun, onKeybd=.keyfun)

      if (is.numeric(resp)) {

         if (button == 2)
            break

         if (button != 0)
            next

         if (xy1[1] <= 1 || xy1[1] >= 9 || xy1[2] <= 1 || xy1[2] >= 9)
            break

         hit <- xy1[1] >= multiplier.box[1] & xy1[2] >= multiplier.box[2] & xy1[1] <= multiplier.box[3] & xy1[2] <= multiplier.box[4]
         if (hit) {
            multiplier <- .updateslider(xy2[1], multiplier.ypos, oldval=multiplier, xlim=multiplier.xpos, range=c(0,1), round=0.01, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= adjustwrong.box[1] & xy1[2] >= adjustwrong.box[2] & xy1[1] <= adjustwrong.box[3] & xy1[2] <= adjustwrong.box[4]
         if (hit) {
            adjustwrong <- .updateslider(xy2[1], adjustwrong.ypos, oldval=adjustwrong, xlim=adjustwrong.xpos, range=c(0,100), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= adjusthint.box[1] & xy1[2] >= adjusthint.box[2] & xy1[1] <= adjusthint.box[3] & xy1[2] <= adjusthint.box[4]
         if (hit) {
            adjusthint <- .updateslider(xy2[1], adjusthint.ypos, oldval=adjusthint, xlim=adjusthint.xpos, range=c(0,100), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= timepermove.box[1] & xy1[2] >= timepermove.box[2] & xy1[1] <= timepermove.box[3] & xy1[2] <= timepermove.box[4]
         if (hit) {
            timepermove <- .updateslider(xy2[1], timepermove.ypos, oldval=timepermove, xlim=timepermove.xpos, range=c(1,20), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= movestoshow.box[1] & xy1[2] >= movestoshow.box[2] & xy1[1] <= movestoshow.box[3] & xy1[2] <= movestoshow.box[4]
         if (hit) {
            movestoshow <- .updateslider(xy2[1], movestoshow.ypos, oldval=movestoshow, xlim=movestoshow.xpos, range=c(0,20), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= idletime.box[1] & xy1[2] >= idletime.box[2] & xy1[1] <= idletime.box[3] & xy1[2] <= idletime.box[4]
         if (hit) {
            idletime <- .updateslider(xy2[1], idletime.ypos, oldval=idletime, xlim=idletime.xpos, range=c(1,240), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= mintime.box[1] & xy1[2] >= mintime.box[2] & xy1[1] <= mintime.box[3] & xy1[2] <= mintime.box[4]
         if (hit) {
            mintime <- .updateslider(xy2[1], mintime.ypos, oldval=mintime, xlim=mintime.xpos, range=c(0,240), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= evalsteps.box[1] & xy1[2] >= evalsteps.box[2] & xy1[1] <= evalsteps.box[3] & xy1[2] <= evalsteps.box[4]
         if (hit) {
            evalsteps <- .updateslider(xy2[1], evalsteps.ypos, oldval=evalsteps, xlim=evalsteps.xpos, range=c(2,20), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= target.box[1] & xy1[2] >= target.box[2] & xy1[1] <= target.box[3] & xy1[2] <= target.box[4]
         if (hit) {
            target <- .updateslider(xy2[1], target.ypos, oldval=target, xlim=target.xpos, range=c(0,100), round=TRUE, cex=cex*cex.mult)
            next
         }

      }

      if (.iskey(resp, "miscsettings") || .iskey(resp, "quit") || .iskey(resp, "escape"))
         break

   }

   out <- list(multiplier=multiplier, adjustwrong=adjustwrong, adjusthint=adjusthint, timepermove=timepermove, movestoshow=movestoshow, idletime=idletime, mintime=mintime, evalsteps=evalsteps, target=target)

   #.erase(1, 1, 9, 9)

   return(out)

}

.sfsettings <- function(sfproc, sfrun, sfpath, usesfcache, depth1, depth2, depth3, sflim, multipv1, multipv2, threads, hash, hintdepth, monthssfcache) {

   lang      <- .get("lang")
   col.bg    <- .get("col.bg")
   col.help  <- .get("col.help")
   font.mono <- .get("font.mono")
   col.text  <- .get("col.square.d")
   switch1   <- .get("switch1")
   switch2   <- .get("switch2")
   cachedir  <- .get("cachedir")

   dev.hold()

   .drawbox()

   cex <- 0.9
   cex.mult <- 0.8

   title.xpos <- 1.5
   title.ypos <- c(8.2, 7.8, 7.2 - 1.02 * c(0:6))
   #sfpath <- sub(path.expand("~"), "~", sfpath)
   sfpath2 <- sfpath
   sfpath2 <- sub(path.expand("~"), "~", sfpath2)
   pathlen <- nchar(sfpath2)
   maxlen <- 55L
   if (pathlen >= maxlen)
      sfpath2 <- paste0("...", substr(sfpath2, max(1L,nchar(sfpath2)-maxlen), nchar(sfpath2)))

   text(title.xpos, title.ypos[1], .text("sfpath", sfpath2), pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[2], .text("sfrunning"),       pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(5.2,        title.ypos[2], .text("usecacheshort:"),  pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[3], .text("depth1"),          pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(5.2,        title.ypos[3], .text("multipv1"),        pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[4], .text("depth2"),          pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(5.2,        title.ypos[4], .text("multipv2"),        pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[5], .text("depth3"),          pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(5.2,        title.ypos[5], .text("hintdepth"),       pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[6], .text("sflim_level"),     pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(5.2,        title.ypos[6], .text("sflim_elo"),       pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[7], .text("threads"),         pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(5.2,        title.ypos[7], .text("hash"),            pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[8], .text("monthscache"),     pos=4, cex=cex, family=font.mono, col=col.help, font=2)

   sfrun.on   <- c(sfrun, !sfrun)
   sfrun.xpos <- title.xpos + strwidth(.text("sfrunning"), family=font.mono, font=2, cex=cex) + 0.2
   sfrun.ypos <- title.ypos[2]
   sfrun.txt  <- c(.text("on"), .text("off"))
   sfrun.box  <- list()
   for (i in seq_along(sfrun.txt)) {
      sfrun.box[[i]] <- .drawbutton(sfrun.xpos[i], sfrun.ypos, text=sfrun.txt[i], len=max(nchar(sfrun.txt)), on=sfrun.on[i], cex=cex)
      sfrun.xpos <- c(sfrun.xpos, sfrun.box[[i]][3] + 0.2)
   }

   usesfcache.opts <- c(TRUE, TRUE)
   usesfcache.xpos <- 5.2 + strwidth(.text("usecacheshort:"), family=font.mono, font=2, cex=cex) + 0.2
   usesfcache.ypos <- title.ypos[2]
   usesfcache.txt  <- c(.text("yes"), .text("no"))
   usesfcache.on   <- c(usesfcache, !usesfcache)
   usesfcache.box  <- list()
   for (i in seq_along(usesfcache.txt)) {
      usesfcache.box[[i]] <- .drawbutton(usesfcache.xpos[i], usesfcache.ypos, text=usesfcache.txt[i], len=max(nchar(usesfcache.txt)), on=usesfcache.on[i], cex=cex)
      usesfcache.xpos <- c(usesfcache.xpos, usesfcache.box[[i]][3] + 0.2)
   }

   depth1.xpos <- c(1.7,4.5)
   depth1.ypos <- title.ypos[3] - 0.4 * (title.ypos[3]-title.ypos[4])
   depth1.box  <- .drawslider(x=depth1.xpos, depth1.ypos, xlab=c(1,50), cex=cex*cex.mult)
   .updateslider(NULL, depth1.ypos, oldval=depth1, xlim=depth1.xpos, range=c(1,50), round=TRUE, cex=cex*cex.mult)

   depth2.xpos <- c(1.7,4.5)
   depth2.ypos <- title.ypos[4] - 0.4 * (title.ypos[4]-title.ypos[5])
   depth2.box  <- .drawslider(x=depth2.xpos, depth2.ypos, xlab=c(1,50), cex=cex*cex.mult)
   .updateslider(NULL, depth2.ypos, oldval=depth2, xlim=depth2.xpos, range=c(1,50), round=TRUE, cex=cex*cex.mult)

   depth3.xpos <- c(1.7,4.5)
   depth3.ypos <- title.ypos[5] - 0.4 * (title.ypos[5]-title.ypos[6])
   depth3.box  <- .drawslider(x=depth3.xpos, depth3.ypos, xlab=c(1,50), cex=cex*cex.mult)
   .updateslider(NULL, depth3.ypos, oldval=depth3, xlim=depth3.xpos, range=c(1,50), round=TRUE, cex=cex*cex.mult)

   multipv1.xpos <- c(5.4,8)
   multipv1.ypos <- title.ypos[3] - 0.4 * (title.ypos[3]-title.ypos[4])
   multipv1.box  <- .drawslider(x=multipv1.xpos, multipv1.ypos, xlab=1:5, cex=cex*cex.mult)
   .updateslider(NULL, multipv1.ypos, oldval=multipv1, xlim=multipv1.xpos, range=c(1,5), round=TRUE, cex=cex*cex.mult, text=FALSE)

   multipv2.xpos <- c(5.4,8)
   multipv2.ypos <- title.ypos[4] - 0.4 * (title.ypos[4]-title.ypos[5])
   multipv2.box  <- .drawslider(x=multipv2.xpos, multipv2.ypos, xlab=1:5, cex=cex*cex.mult)
   .updateslider(NULL, multipv2.ypos, oldval=multipv2, xlim=multipv2.xpos, range=c(1,5), round=TRUE, cex=cex*cex.mult, text=FALSE)

   hintdepth.xpos <- c(5.4,8)
   hintdepth.ypos <- title.ypos[5] - 0.4 * (title.ypos[5]-title.ypos[6])
   hintdepth.box  <- .drawslider(x=hintdepth.xpos, hintdepth.ypos, xlab=c(2,20), cex=cex*cex.mult)
   .updateslider(NULL, hintdepth.ypos, oldval=hintdepth, xlim=hintdepth.xpos, range=c(2,20), round=TRUE, cex=cex*cex.mult)

   if (is.na(sflim)) {
      sflim_level <- 20
      sflim_elo   <- 3190
   } else {
      if (sflim >= 0 && sflim <= 20) {
         sflim_level <- sflim
         sflim_elo   <- 3190
      } else {
         sflim_level <- 20
         sflim_elo   <- sflim
      }
   }

   sflim_level.xpos <- c(1.7,4.5)
   sflim_level.ypos <- title.ypos[6] - 0.4 * (title.ypos[6]-title.ypos[7])
   sflim_level.box  <- .drawslider(x=sflim_level.xpos, sflim_level.ypos, xlab=c(0,20), cex=cex*cex.mult)
   .updateslider(NULL, sflim_level.ypos, oldval=sflim_level, xlim=sflim_level.xpos, range=c(0,20), round=TRUE, cex=cex*cex.mult)

   sflim_elo.xpos <- c(5.4,8)
   sflim_elo.ypos <- title.ypos[6] - 0.4 * (title.ypos[6]-title.ypos[7])
   sflim_elo.box  <- .drawslider(x=sflim_elo.xpos, sflim_elo.ypos, xlab=c(1320,3190), cex=cex*cex.mult)
   .updateslider(NULL, sflim_elo.ypos, oldval=sflim_elo, xlim=sflim_elo.xpos, range=c(1320,3190), round=10, cex=cex*cex.mult)

   threads.xpos <- c(1.7,4.5)
   threads.ypos <- title.ypos[7] - 0.4 * (title.ypos[7]-title.ypos[8])
   threads.box  <- .drawslider(x=threads.xpos, threads.ypos, xlab=1:8, cex=cex*cex.mult)
   .updateslider(NULL, threads.ypos, oldval=threads, xlim=threads.xpos, range=c(1,8), round=TRUE, cex=cex*cex.mult, text=FALSE)

   hash.opts <- round(2^(6:11))
   hash.xpos <- c(5.4,8)
   hash.ypos <- title.ypos[7] - 0.4 * (title.ypos[7]-title.ypos[8])
   hash.box  <- .drawslider(x=hash.xpos, hash.ypos, xlab=2^(6:11), cex=cex*cex.mult)
   hash <- which.min(abs(hash - hash.opts))
   .updateslider(NULL, hash.ypos, oldval=hash, xlim=hash.xpos, range=c(1,6), round=TRUE, cex=cex*cex.mult, text=FALSE)
   hash <- hash.opts[hash]

   monthssfcache.xpos <- c(1.7,6)
   monthssfcache.ypos <- title.ypos[8] - 0.4 * (title.ypos[8]-title.ypos[9])
   monthssfcache.box  <- .drawslider(x=monthssfcache.xpos, monthssfcache.ypos, xlab=c(1,60), cex=cex*cex.mult)
   .updateslider(NULL, monthssfcache.ypos, oldval=monthssfcache, xlim=monthssfcache.xpos, range=c(1,60), round=TRUE, cex=cex*cex.mult)

   delcache.xpos <- 6.8
   delcache.ypos <- title.ypos[8] - 0.4 * (title.ypos[8]-title.ypos[9])
   delcache.txt  <- .text("delcache")
   delcache.on   <- FALSE
   delcache.box  <- list()
   delcache.box[[1]] <- .drawbutton(delcache.xpos, delcache.ypos, text=delcache.txt, len=max(nchar(delcache.txt)), on=delcache.on, cex=cex)

   dev.flush()

   .mousedownfun <- function(button,x,y) {
      if (length(button) == 0L)
         button <- 3
      button <<- button
      xy1 <<- .calcxy(x, y, plt)
      return(NULL)
   }

   .mouseupfun <- function(button,x,y) {
      xy2 <<- .calcxy(x, y, plt)
      return(1)
   }

   while (TRUE) {

      plt <- par("plt")

      button <- NULL
      xy1 <- NULL
      xy2 <- NULL

      resp <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onMouseDown=.mousedownfun, onMouseUp=.mouseupfun, onKeybd=.keyfun)

      if (is.numeric(resp)) {

         if (button == 2)
            break

         if (button != 0)
            next

         if (xy1[1] <= 1 || xy1[1] >= 9 || xy1[2] <= 1 || xy1[2] >= 9)
            break

         hit <- xy1[1] >= 1.5 & xy1[2] >= title.ypos[1]-(title.ypos[1]-title.ypos[2])/2 & xy1[1] <= 8.5 & xy1[2] <= 8.7
         if (hit) {
            oldpath <- sfpath
            if (.Platform$OS.type == "windows") {
               tmp <- choose.files(caption="", multi=FALSE)
               if (length(sfpath) == 0L)
                  next
            } else {
               eval(expr=switch1)
               tmp <- readline(prompt=style_bold(.text("sfenterpath")))
               eval(expr=switch2)
               if (identical(tmp, ""))
                  next
               tmp <- suppressWarnings(normalizePath(tmp))
               if (file.exists(tmp)) {
                  .texttop(.text("sfpathsuccess"), sleep=2)
               } else {
                  .texttop(.text("sfpathfail"), sleep=2)
                  next
               }
            }
            sfpath <- tmp
            if (oldpath != sfpath) {
               # (re)start stockfish if the path is new
               rect(title.xpos-0.1, title.ypos[1]-(title.ypos[2]-title.ypos[1])/2, 8.7, title.ypos[1]+(title.ypos[2]-title.ypos[1])/2, col=col.bg, border=col.bg)
               sfpath2 <- sfpath
               sfpath2 <- sub(path.expand("~"), "~", sfpath2)
               pathlen <- nchar(sfpath2)
               if (pathlen >= maxlen)
                  sfpath2 <- paste0("...", substr(sfpath2, max(1L,nchar(sfpath2)-maxlen), nchar(sfpath2)))
               text(title.xpos, title.ypos[1], .text("sfpath", sfpath2), pos=4, cex=cex, family=font.mono, col=col.help, font=2)
               tmp <- .sf.stop(sfproc, sfrun)
               sfproc <- tmp$sfproc
               sfrun  <- tmp$sfrun
               tmp <- .sf.start(sfproc, sfrun, sfpath, threads, hash)
               sfproc <- tmp$sfproc
               sfrun  <- tmp$sfrun
            }
            next
         }

         hit <- sapply(sfrun.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            if (i == 1) {
               if (sfrun)
                  next
               # start Stockfish
               tmp <- .sf.start(sfproc, sfrun, sfpath, threads, hash)
               sfproc <- tmp$sfproc
               sfrun  <- tmp$sfrun
            }
            if (i == 2) {
               # stop Stockfish
               tmp <- .sf.stop(sfproc, sfrun)
               sfproc <- tmp$sfproc
               sfrun  <- tmp$sfrun
            }
            sfrun.on <- c(sfrun, !sfrun)
            for (i in seq_along(sfrun.txt)) {
               .drawbutton(sfrun.xpos[i], sfrun.ypos, text=sfrun.txt[i], len=max(nchar(sfrun.txt)), on=sfrun.on[i], cex=cex)
            }
            next
         }

         hit <- sapply(usesfcache.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            if (usesfcache.on[i])
               next
            usesfcache.on <- !usesfcache.on
            for (i in seq_along(usesfcache.txt)) {
               .drawbutton(usesfcache.xpos[i], usesfcache.ypos, text=usesfcache.txt[i], len=max(nchar(usesfcache.txt)), on=usesfcache.on[i], cex=cex)
            }
            next
         }

         hit <- xy1[1] >= depth1.box[1] & xy1[2] >= depth1.box[2] & xy1[1] <= depth1.box[3] & xy1[2] <= depth1.box[4]
         if (hit) {
            depth1 <- .updateslider(xy2[1], depth1.ypos, oldval=depth1, xlim=depth1.xpos, range=c(1,50), round=TRUE, cex=cex*cex.mult)
            if (depth1 > depth2) {
               xnew <- (depth1 - 1) * (depth1.xpos[2] - depth1.xpos[1]) / (50 - 1) + depth1.xpos[1]
               depth2 <- .updateslider(xnew, depth2.ypos, oldval=depth2, xlim=depth2.xpos, range=c(1,50), round=TRUE, cex=cex*cex.mult)
            }
            next
         }

         hit <- xy1[1] >= depth2.box[1] & xy1[2] >= depth2.box[2] & xy1[1] <= depth2.box[3] & xy1[2] <= depth2.box[4]
         if (hit) {
            depth2 <- .updateslider(xy2[1], depth2.ypos, oldval=depth2, xlim=depth2.xpos, range=c(1,50), round=TRUE, cex=cex*cex.mult)
            if (depth2 < depth1) {
               xnew <- (depth2 - 1) * (depth2.xpos[2] - depth2.xpos[1]) / (50 - 1) + depth2.xpos[1]
               depth1 <- .updateslider(xnew, depth1.ypos, oldval=depth1, xlim=depth1.xpos, range=c(1,50), round=TRUE, cex=cex*cex.mult)
            }
            next
         }

         hit <- xy1[1] >= depth3.box[1] & xy1[2] >= depth3.box[2] & xy1[1] <= depth3.box[3] & xy1[2] <= depth3.box[4]
         if (hit) {
            depth3 <- .updateslider(xy2[1], depth3.ypos, oldval=depth3, xlim=depth3.xpos, range=c(1,50), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= multipv1.box[1] & xy1[2] >= multipv1.box[2] & xy1[1] <= multipv1.box[3] & xy1[2] <= multipv1.box[4]
         if (hit) {
            multipv1 <- .updateslider(xy2[1], multipv1.ypos, oldval=multipv1, xlim=multipv1.xpos, range=c(1,5), round=TRUE, cex=cex*cex.mult, text=FALSE)
            next
         }

         hit <- xy1[1] >= multipv2.box[1] & xy1[2] >= multipv2.box[2] & xy1[1] <= multipv2.box[3] & xy1[2] <= multipv2.box[4]
         if (hit) {
            multipv2 <- .updateslider(xy2[1], multipv2.ypos, oldval=multipv2, xlim=multipv2.xpos, range=c(1,5), round=TRUE, cex=cex*cex.mult, text=FALSE)
            next
         }

         hit <- xy1[1] >= hintdepth.box[1] & xy1[2] >= hintdepth.box[2] & xy1[1] <= hintdepth.box[3] & xy1[2] <= hintdepth.box[4]
         if (hit) {
            hintdepth <- .updateslider(xy2[1], hintdepth.ypos, oldval=hintdepth, xlim=hintdepth.xpos, range=c(2,20), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= sflim_level.box[1] & xy1[2] >= sflim_level.box[2] & xy1[1] <= sflim_level.box[3] & xy1[2] <= sflim_level.box[4]
         if (hit) {
            sflim_level <- .updateslider(xy2[1], sflim_level.ypos, oldval=sflim_level, xlim=sflim_level.xpos, range=c(0,20), round=TRUE, cex=cex*cex.mult)
            if (sflim_level < 20 && sflim_elo < 3190)
               sflim_elo <- .updateslider(sflim_elo.xpos[2], sflim_elo.ypos, oldval=sflim_elo, xlim=sflim_elo.xpos, range=c(1320,3190), round=10, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= sflim_elo.box[1] & xy1[2] >= sflim_elo.box[2] & xy1[1] <= sflim_elo.box[3] & xy1[2] <= sflim_elo.box[4]
         if (hit) {
            sflim_elo <- .updateslider(xy2[1], sflim_elo.ypos, oldval=sflim_elo, xlim=sflim_elo.xpos, range=c(1320,3190), round=10, cex=cex*cex.mult)
            if (sflim_level < 20 && sflim_elo < 3190)
               sflim_level <- .updateslider(sflim_level.xpos[2], sflim_level.ypos, oldval=sflim_level, xlim=sflim_level.xpos, range=c(0,20), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= threads.box[1] & xy1[2] >= threads.box[2] & xy1[1] <= threads.box[3] & xy1[2] <= threads.box[4]
         if (hit) {
            threads <- .updateslider(xy2[1], threads.ypos, oldval=threads, xlim=threads.xpos, range=c(1,8), round=TRUE, cex=cex*cex.mult, text=FALSE)
            next
         }

         hit <- xy1[1] >= hash.box[1] & xy1[2] >= hash.box[2] & xy1[1] <= hash.box[3] & xy1[2] <= hash.box[4]
         if (hit) {
            hash <- which(hash == hash.opts)
            hash <- .updateslider(xy2[1], hash.ypos, oldval=hash, xlim=hash.xpos, range=c(1,6), round=TRUE, cex=cex*cex.mult, text=FALSE)
            hash <- hash.opts[hash]
            next
         }

         hit <- xy1[1] >= monthssfcache.box[1] & xy1[2] >= monthssfcache.box[2] & xy1[1] <= monthssfcache.box[3] & xy1[2] <= monthssfcache.box[4]
         if (hit) {
            monthssfcache <- .updateslider(xy2[1], monthssfcache.ypos, oldval=monthssfcache, xlim=monthssfcache.xpos, range=c(1,60), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- sapply(delcache.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            .texttop(.text("rlydelcache", "Stockfish"), assign=FALSE)
            answer <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onKeybd=.keyfun)
            answer <- .confirm(answer)
            if (answer) {
               .texttop(.text("deletingcache"), sleep=1)
               unlink(file.path(cachedir, "stockfish", "*"))
            }
            .texttop("")
            next
         }

      }

      if (.iskey(resp, "sfsettings") || .iskey(resp, "quit") || .iskey(resp, "escape"))
         break

   }

   if (sflim_level == 20 && sflim_elo == 3190) {
      sflim <- NA
   } else {
      if (sflim_level < 20) {
         sflim <- sflim_level
      } else {
         sflim <- sflim_elo
      }
   }

   if (sfrun)
      .sf.setoptions(sfproc, threads, hash)

   usesfcache <- usesfcache.on[1]

   out <- list(sfproc=sfproc, sfrun=sfrun, sfpath=sfpath, depth1=depth1, depth2=depth2, depth3=depth3, sflim=sflim, multipv1=multipv1, multipv2=multipv2,
               threads=threads, hash=hash, hintdepth=hintdepth, monthssfcache=monthssfcache, usesfcache=usesfcache)

   #.erase(1, 1, 9, 9)

   return(out)

}

.lisettings <- function(speeds, ratings, lichessdb, uselicache, liout, lisort, barlen, invertbar, minfreq, minperc, token, monthslicache, isonline) {

   col.bg    <- .get("col.bg")
   col.help  <- .get("col.help")
   font.mono <- .get("font.mono")
   col.text  <- .get("col.square.d")
   switch1   <- .get("switch1")
   switch2   <- .get("switch2")
   cachedir  <- .get("cachedir")
   mode      <- .get("mode")

   dev.hold()

   .drawbox()

   cex <- 0.9
   cex.mult <- 0.8

   title.xpos <- 1.5
   #title.ypos <- 8.4 - 1.25 * c(0:5)
   title.ypos <- 8.4 - 1.02 * c(0:6)
   text(title.xpos, title.ypos[1], .text("speed"),         pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[2], .text("rating"),        pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[3], .text("lichessdb"),     pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(4.2,        title.ypos[3], .text("usecacheshort"), pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(6,          title.ypos[3], .text("delcache"),      pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[4], .text("monthscache"),   pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[5], .text("minfreq"),       pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(5.2,        title.ypos[5], .text("minperc"),       pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[6], .text("barlen"),        pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(6.3,        title.ypos[6], .text("invertbar"),     pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(title.xpos, title.ypos[7], .text("lisort"),        pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(4.4,        title.ypos[7], .text("liout"),         pos=4, cex=cex, family=font.mono, col=col.help, font=2)
   text(6.9,        title.ypos[7], .text("entertoken"),    pos=4, cex=cex, family=font.mono, col=col.help, font=2)

   speeds.opts <- c("ultraBullet", "bullet", "blitz", "rapid", "classical", "correspondence")
   speeds.xpos <- title.xpos + 0.2
   speeds.ypos <- title.ypos[1] - 0.4 * (title.ypos[1]-title.ypos[2])
   speeds.txt  <- c("ultra", "bullet", "blitz", "rapid", "classic", "corresp")
   speeds.on   <- speeds.opts %in% strsplit(speeds, ",", fixed=TRUE)[[1]]
   speeds.box  <- list()
   for (i in seq_along(speeds.txt)) {
      speeds.box[[i]] <- .drawbutton(speeds.xpos[i], speeds.ypos, text=speeds.txt[i], len=max(nchar(speeds.txt)), on=speeds.on[i], cex=cex)
      speeds.xpos <- c(speeds.xpos, speeds.box[[i]][3] + 0.2)
   }

   ratings.opts <- c(0, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2500)
   ratings.xpos <- title.xpos + 0.2
   ratings.ypos <- title.ypos[2] - 0.4 * (title.ypos[1]-title.ypos[2])
   ratings.txt  <- c(400, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2500)
   ratings.on   <- ratings.opts %in% strsplit(ratings, ",", fixed=TRUE)[[1]]
   ratings.box  <- list()
   for (i in seq_along(ratings.txt)) {
      ratings.box[[i]] <- .drawbutton(ratings.xpos[i], ratings.ypos, text=ratings.txt[i], len=max(nchar(ratings.txt)), on=ratings.on[i], cex=cex)
      ratings.xpos <- c(ratings.xpos, ratings.box[[i]][3] + 0.2)
   }

   lichessdb.opts <- c("lichess", "masters")
   lichessdb.xpos <- title.xpos + 0.2
   lichessdb.ypos <- title.ypos[3] - 0.4 * (title.ypos[1]-title.ypos[2])
   lichessdb.txt  <- c("players", "masters")
   lichessdb.on   <- lichessdb.opts == lichessdb
   lichessdb.box  <- list()
   for (i in seq_along(lichessdb.txt)) {
      lichessdb.box[[i]] <- .drawbutton(lichessdb.xpos[i], lichessdb.ypos, text=lichessdb.txt[i], len=max(nchar(lichessdb.txt)), on=lichessdb.on[i], cex=cex)
      lichessdb.xpos <- c(lichessdb.xpos, lichessdb.box[[i]][3] + 0.2)
   }

   uselicache.opts <- c(TRUE, TRUE)
   uselicache.xpos <- 4.2 + 0.2
   uselicache.ypos <- title.ypos[3] - 0.4 * (title.ypos[1]-title.ypos[2])
   uselicache.txt  <- c(.text("yes"), .text("no"))
   uselicache.on   <- c(uselicache, !uselicache)
   uselicache.box  <- list()
   for (i in seq_along(uselicache.txt)) {
      uselicache.box[[i]] <- .drawbutton(uselicache.xpos[i], uselicache.ypos, text=uselicache.txt[i], len=max(nchar(uselicache.txt)), on=uselicache.on[i], cex=cex)
      uselicache.xpos <- c(uselicache.xpos, uselicache.box[[i]][3] + 0.2)
   }

   delcache.opts <- c("players", "masters")
   delcache.xpos <- 6.0 + 0.2
   delcache.ypos <- title.ypos[3] - 0.4 * (title.ypos[1]-title.ypos[2])
   delcache.txt  <- delcache.opts
   delcache.on   <- c(FALSE, FALSE)
   delcache.box  <- list()
   for (i in seq_along(delcache.txt)) {
      delcache.box[[i]] <- .drawbutton(delcache.xpos[i], delcache.ypos, text=delcache.txt[i], len=max(nchar(delcache.txt)), on=delcache.on[i], cex=cex)
      delcache.xpos <- c(delcache.xpos, delcache.box[[i]][3] + 0.2)
   }

   monthslicache.xpos <- c(1.7,8)
   monthslicache.ypos <- title.ypos[4] - 0.4 * (title.ypos[1]-title.ypos[2])
   monthslicache.box  <- .drawslider(x=monthslicache.xpos, monthslicache.ypos, xlab=c(1,60), cex=cex*cex.mult)
   .updateslider(NULL, monthslicache.ypos, oldval=monthslicache, xlim=monthslicache.xpos, range=c(1,60), round=TRUE, cex=cex*cex.mult)

   minfreq.opts <- c(0, 10, 100, 1000, 10000, 100000, 1000000)
   minfreq.txt  <- c("0", "10", "100", "1k", "10k", "100k", "1m")
   minfreq.xpos <- c(1.7,4.5)
   minfreq.ypos <- title.ypos[5] - 0.4 * (title.ypos[1]-title.ypos[2])
   minfreq.box  <- .drawslider(x=minfreq.xpos, minfreq.ypos, xlab=minfreq.txt, cex=cex*cex.mult)
   minfreq <- which.min(abs(minfreq - minfreq.opts))
   .updateslider(NULL, minfreq.ypos, oldval=minfreq, xlim=minfreq.xpos, range=c(1,7), round=TRUE, cex=cex*cex.mult, text=FALSE)
   minfreq <- minfreq.opts[minfreq]

   minperc.xpos <- c(5.4,8)
   minperc.ypos <- title.ypos[5] - 0.4 * (title.ypos[1]-title.ypos[2])
   minperc.box  <- .drawslider(x=minperc.xpos, minperc.ypos, xlab=c(0,100), cex=cex*cex.mult)
   .updateslider(NULL, minperc.ypos, oldval=minperc, xlim=minperc.xpos, range=c(0,100), round=TRUE, cex=cex*cex.mult)

   barlen.xpos <- c(1.7,5.5)
   barlen.ypos <- title.ypos[6] - 0.4 * (title.ypos[1]-title.ypos[2])
   barlen.box  <- .drawslider(x=barlen.xpos, barlen.ypos, xlab=c(10,100), cex=cex*cex.mult)
   .updateslider(NULL, barlen.ypos, oldval=barlen, xlim=barlen.xpos, range=c(10,100), round=TRUE, cex=cex*cex.mult)

   invertbar.opts <- c("No", "Yes")
   invertbar.xpos <- 6.3 + 0.2
   invertbar.ypos <- title.ypos[6] - 0.4 * (title.ypos[1]-title.ypos[2])
   invertbar.txt  <- c(.text("no"), .text("yes"))
   invertbar.on   <- c(!invertbar, invertbar)
   invertbar.box  <- list()
   for (i in seq_along(invertbar.txt)) {
      invertbar.box[[i]] <- .drawbutton(invertbar.xpos[i], invertbar.ypos, text=invertbar.txt[i], len=max(nchar(invertbar.txt)), on=invertbar.on[i], cex=cex)
      invertbar.xpos <- c(invertbar.xpos, invertbar.box[[i]][3] + 0.2)
   }

   lisort.opts <- 1:2
   lisort.xpos <- title.xpos + 0.2
   lisort.ypos <- title.ypos[7] - 0.4 * (title.ypos[1]-title.ypos[2])
   lisort.txt  <- c(.text("lisortfreq"), .text("lisortwinperc"))
   lisort.on   <- lisort.opts == lisort
   lisort.box  <- list()
   for (i in seq_along(lisort.txt)) {
      lisort.box[[i]] <- .drawbutton(lisort.xpos[i], lisort.ypos, text=lisort.txt[i], len=max(nchar(lisort.txt)), on=lisort.on[i], cex=cex)
      lisort.xpos <- c(lisort.xpos, lisort.box[[i]][3] + 0.2)
   }

   liout.opts <- 1:2
   liout.xpos <- 4.4 + 0.2
   liout.ypos <- title.ypos[7] - 0.4 * (title.ypos[1]-title.ypos[2])
   liout.txt  <- c(.text("lioutconsole"), .text("lioutwindow"))
   liout.on   <- liout.opts == liout
   liout.box  <- list()
   for (i in seq_along(liout.txt)) {
      liout.box[[i]] <- .drawbutton(liout.xpos[i], liout.ypos, text=liout.txt[i], len=max(nchar(liout.txt)), on=liout.on[i], cex=cex)
      liout.xpos <- c(liout.xpos, liout.box[[i]][3] + 0.2)
   }

   text(6.9, liout.ypos, paste0(rep("*", min(10,nchar(token))), collapse=""), pos=4, cex=cex, family=font.mono, col=col.text, font=2)

   dev.flush()

   .mousedownfun <- function(button,x,y) {
      if (length(button) == 0L)
         button <- 3
      button <<- button
      xy1 <<- .calcxy(x, y, plt)
      return(NULL)
   }

   .mouseupfun <- function(button,x,y) {
      xy2 <<- .calcxy(x, y, plt)
      return(1)
   }

   while (TRUE) {

      plt <- par("plt")

      button <- NULL
      xy1 <- NULL
      xy2 <- NULL

      resp <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onMouseDown=.mousedownfun, onMouseUp=.mouseupfun, onKeybd=.keyfun)

      if (is.numeric(resp)) {

         if (button == 2)
            break

         if (button != 0)
            next

         if (xy1[1] <= 1 || xy1[1] >= 9 || xy1[2] <= 1 || xy1[2] >= 9)
            break

         hit <- sapply(speeds.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            speeds.on[i] <- !speeds.on[i]
            if (all(!speeds.on)) {
               speeds.on[i] <- !speeds.on[i]
               next
            }
            .drawbutton(speeds.xpos[i], speeds.ypos, text=speeds.txt[i], len=max(nchar(speeds.txt)), on=speeds.on[i], cex=cex)
            speeds <- paste0(speeds.opts[speeds.on], collapse=",")
            next
         }

         hit <- sapply(ratings.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            ratings.on[i] <- !ratings.on[i]
            if (all(!ratings.on)) {
               ratings.on[i] <- !ratings.on[i]
               next
            }
            .drawbutton(ratings.xpos[i], ratings.ypos, text=ratings.txt[i], len=max(nchar(ratings.txt)), on=ratings.on[i], cex=cex)
            ratings <- paste0(ratings.opts[ratings.on], collapse=",")
            next
         }

         hit <- sapply(lichessdb.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            if (lichessdb.on[i])
               next
            lichessdb.on <- !lichessdb.on
            for (i in seq_along(lichessdb.txt)) {
               .drawbutton(lichessdb.xpos[i], lichessdb.ypos, text=lichessdb.txt[i], len=max(nchar(lichessdb.txt)), on=lichessdb.on[i], cex=cex)
            }
            lichessdb <- lichessdb.opts[lichessdb.on]
            next
         }

         hit <- sapply(uselicache.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            if (uselicache.on[i])
               next
            uselicache.on <- !uselicache.on
            for (i in seq_along(uselicache.txt)) {
               .drawbutton(uselicache.xpos[i], uselicache.ypos, text=uselicache.txt[i], len=max(nchar(uselicache.txt)), on=uselicache.on[i], cex=cex)
            }
            next
         }

         hit <- sapply(delcache.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            .texttop(.text("rlydelcache", lichessdb.txt[i]), assign=FALSE)
            answer <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onKeybd=.keyfun)
            answer <- .confirm(answer)
            if (answer) {
               .texttop(.text("deletingcache"), sleep=1)
               unlink(file.path(cachedir, lichessdb.opts[i], "*"))
            }
            .texttop("")
            next
         }

         hit <- xy1[1] >= monthslicache.box[1] & xy1[2] >= monthslicache.box[2] & xy1[1] <= monthslicache.box[3] & xy1[2] <= monthslicache.box[4]
         if (hit) {
            monthslicache <- .updateslider(xy2[1], monthslicache.ypos, oldval=monthslicache, xlim=monthslicache.xpos, range=c(1,60), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= minfreq.box[1] & xy1[2] >= minfreq.box[2] & xy1[1] <= minfreq.box[3] & xy1[2] <= minfreq.box[4]
         if (hit) {
            minfreq <- which(minfreq == minfreq.opts)
            minfreq <- .updateslider(xy2[1], minfreq.ypos, oldval=minfreq, xlim=minfreq.xpos, range=c(1,7), round=TRUE, cex=cex*cex.mult, text=FALSE)
            minfreq <- minfreq.opts[minfreq]
            next
         }

         hit <- xy1[1] >= minperc.box[1] & xy1[2] >= minperc.box[2] & xy1[1] <= minperc.box[3] & xy1[2] <= minperc.box[4]
         if (hit) {
            minperc <- .updateslider(xy2[1], minperc.ypos, oldval=minperc, xlim=minperc.xpos, range=c(0,100), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- xy1[1] >= barlen.box[1] & xy1[2] >= barlen.box[2] & xy1[1] <= barlen.box[3] & xy1[2] <= barlen.box[4]
         if (hit) {
            barlen <- .updateslider(xy2[1], barlen.ypos, oldval=barlen, xlim=barlen.xpos, range=c(10,100), round=TRUE, cex=cex*cex.mult)
            next
         }

         hit <- sapply(invertbar.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            if (invertbar.on[i])
               next
            invertbar.on <- !invertbar.on
            for (i in seq_along(invertbar.txt)) {
               .drawbutton(invertbar.xpos[i], invertbar.ypos, text=invertbar.txt[i], len=max(nchar(invertbar.txt)), on=invertbar.on[i], cex=cex)
            }
            invertbar <- invertbar.on[2]
            next
         }

         hit <- sapply(lisort.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            if (lisort.on[i])
               next
            lisort.on <- !lisort.on
            for (i in seq_along(lisort.txt)) {
               .drawbutton(lisort.xpos[i], lisort.ypos, text=lisort.txt[i], len=max(nchar(lisort.txt)), on=lisort.on[i], cex=cex)
            }
            lisort <- lisort.opts[lisort.on]
            next
         }

         hit <- sapply(liout.box, function(coords) xy1[1] >= coords[1] & xy1[2] >= coords[2] & xy1[1] <= coords[3] & xy1[2] <= coords[4])
         if (any(hit)) {
            i <- which(hit)
            if (liout.on[i])
               next
            liout.on <- !liout.on
            for (i in seq_along(liout.txt)) {
               .drawbutton(liout.xpos[i], liout.ypos, text=liout.txt[i], len=max(nchar(liout.txt)), on=liout.on[i], cex=cex)
            }
            liout <- liout.opts[liout.on]
            assign("liout", liout, envir=.chesstrainer)
            if (liout == 1) {
               if (length(dev.list()) == 2L)
                  dev.off(which=3L)
            } else {
               .drawliwin()
               dev.set(which=2L)
               eval(expr=.get("switch2"))
            }
            next
         }

         hit <- xy1[1] >= 6.9 & xy1[2] >= liout.box[[1]][2] & xy1[1] <= 8.0 & xy1[2] <= (title.ypos[7]+0.2)
         if (hit) {
            eval(expr=switch1)
            tmp <- readline(prompt=style_bold(.text("token")))
            eval(expr=switch2)
            if (identical(tmp, ""))
               next
            if (!isonline) {
               .texttop(.text("tokenonline"), sleep=2)
               next
            }
            uselicache <- .get("uselicache")
            assign("uselicache", FALSE, envir=.chesstrainer)
            assign("mode", "", envir=.chesstrainer)
            res.li <- .liquery(pos=.get("pos"), flip=FALSE, sidetoplay="w", sidetoplaystart="w", i=1, isonline=isonline, lichessdb="lichess", token=tmp, speeds="blitz,rapid,classical", ratings="1200,1400,1600,1800", liout, lisort=1, barlen=50, invertbar=FALSE, minfreq=0, minperc=0, tokencheck=TRUE)
            assign("uselicache", uselicache, envir=.chesstrainer)
            assign("mode", mode, envir=.chesstrainer)
            if (is.null(res.li$out)) {
               .texttop(.text("tokensetfail"), sleep=2)
               next
            } else {
               token <- tmp
               .texttop(.text("tokensetsuccess"), sleep=2)
            }
            rect(4.8, invertbar.ypos-0.3, 8.5, invertbar.ypos+0.3, col=col.bg, border=NA)
            text(6, invertbar.ypos, paste0(rep("*", 10), collapse=""), pos=4, cex=cex, family=font.mono, col=col.text, font=2)
            next
         }

      }

      if (.iskey(resp, "liquery")) {
         uselicache <- .get("uselicache")
         contliquery <- .get("contliquery")
         assign("uselicache", FALSE, envir=.chesstrainer)
         assign("contliquery", TRUE, envir=.chesstrainer)
         assign("mode", "", envir=.chesstrainer)
         .liquery(.get("pos"), flip=FALSE, sidetoplay="w", sidetoplaystart="w", i=1, isonline=isonline, lichessdb, token, speeds, ratings, liout, lisort, barlen, invertbar, minfreq, minperc, showout=TRUE, showlibar=FALSE)
         assign("uselicache", uselicache, envir=.chesstrainer)
         assign("contliquery", contliquery, envir=.chesstrainer)
         assign("mode", mode, envir=.chesstrainer)
         next
      }

      if (.iskey(resp, "lisettings") || .iskey(resp, "quit") || .iskey(resp, "escape"))
         break

   }

   uselicache <- uselicache.on[1]

   out <- list(speeds=speeds, ratings=ratings, lichessdb=lichessdb, uselicache=uselicache, liout=liout, lisort=lisort, barlen=barlen,
               monthslicache=monthslicache, invertbar=invertbar, minfreq=minfreq, minperc=minperc, token=token)

   #.erase(1, 1, 9, 9)

   return(out)

}

.showsettings <- function(tab) {

   #.clearsideindicator()
   #.drawtimer(clear=TRUE)

   lang <- .get("lang")
   tab$lang <- switch(lang, de = "Deutsch", en = "English")

   col.help  <- .get("col.help")
   font.mono <- .get("font.mono")

   seqdir <- tab$seqdir
   seqdir <- sub(path.expand("~"), "~", seqdir)
   sfpath <- tab$sfpath
   sfpath <- sub(path.expand("~"), "~", sfpath)

   tab.save <- tab

   if (!is.na(tab$sflim)) {
      if (tab$sflim <= 20) {
         tab$sflim <- paste(tab$sflim, "(level)")
      } else {
         tab$sflim <- paste(tab$sflim, "(Elo)")
      }
   } else {
      tab$sflim <- .text("none")
   }

   #tab$showeval <- paste0(names(tab$showeval[tab$showeval]), collapse=", ")
   tab$showeval <- paste0(tab$showeval, collapse="/")
   if (lang == "en") {
      tab$showeval <- gsub("TRUE", "Yes", tab$showeval, fixed=TRUE)
      tab$showeval <- gsub("FALSE", "No", tab$showeval, fixed=TRUE)
   }
   if (lang == "de") {
      tab$showeval <- gsub("TRUE", "Ja",    tab$showeval, fixed=TRUE)
      tab$showeval <- gsub("FALSE", "Nein", tab$showeval, fixed=TRUE)
   }

   if (tab$piecesymbols == 1)
      tab$piecesymbols <- "\U0000265A\U0000265B\U0000265C\U0000265D\U0000265E"
   if (tab$piecesymbols == 2)
      tab$piecesymbols <- "KQRBN"
   if (tab$piecesymbols == 3) {
      if (lang == "de")
         tab$piecesymbols <- "KDTLS"
   }

   tab$mar  <- paste0(tab$mar,  collapse="/")
   tab$mar2 <- paste0(tab$mar2, collapse="/")

   tab <- as.data.frame(tab)

   tab <- t(tab)
   tab <- cbind(tab, .text("explsettings"))
   colnames(tab) <- c("", "")

   tab[,1] <- gsub("TRUE",  .text("on"),  tab[,1], fixed=TRUE)
   tab[,1] <- gsub("FALSE", .text("off"), tab[,1], fixed=TRUE)

   tab <- tab[rownames(tab) != "seqdir",]
   tab <- tab[rownames(tab) != "sfpath",]

   txt <- capture.output(print(tab, quote=FALSE, print.gap=3))
   txt <- txt[-1]

   maxchars <- max(nchar(txt))

   #lines <- paste0(rep("-", maxchars), collapse="")
   #txt <- c(lines, txt[-1], lines)

   if (nchar(seqdir) > maxchars-3)
      seqdir <- paste0("...", substr(seqdir, nchar(seqdir)-maxchars-3L+1L, nchar(seqdir)))
   if (nchar(sfpath) > maxchars-3)
      sfpath <- paste0("...", substr(sfpath, nchar(sfpath)-maxchars-3L+1L, nchar(sfpath)))

   txt <- gsub("<NA>", "NA  ", txt, fixed=TRUE)
   sfpos <- grep("depth1", txt, fixed=TRUE)
   txt <- c(.text("generalsettings"), txt[1:(sfpos-1)], "", .text("seqdirsettings"), seqdir, "", .text("sfsettings"), txt[sfpos:length(txt)], "", .text("sfpathsettings"), sfpath)

   cex <- .findcex(txt, font=font.mono, x1=1.5, x2=8.2, y1=2.0, y2=8.0)

   ypos <- seq(8.5, 1.5, length.out=length(txt))

   langswitch <- FALSE

   .drawbox()

   text(1.5, ypos, txt, pos=4, offset=0, cex=cex, family=font.mono, font=ifelse(grepl(":", txt), 2, 1), col=col.help)

   click <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onMouseDown=.mousedownfun, onKeybd=.keyfun)

   if (.iskey(click, "language")) {
      if (lang == "de") {
         lang <- "en"
      } else {
         lang <- "de"
      }
      assign("lang", lang, envir=.chesstrainer)
      langswitch <- TRUE
   }

   if (langswitch)
      .showsettings(tab.save)

   #.erase(1, 1, 9, 9)

   return()

}
