.searchterms <- function(seqdir, seqdirpos, cursearchterm, pagesavesearch) {

   col.bg    <- .get("col.bg")
   col.help  <- .get("col.help")
   font.mono <- .get("font.mono")
   switch1   <- .get("switch1")
   switch2   <- .get("switch2")

   entriesperpage <- .get("entriesperpage")
   searchshow <- .get("searchshow")

   # if there is no .searchterms file, create it

   if (!file.exists(file.path(seqdir[seqdirpos], ".searchterms")))
      file.create(file.path(seqdir[seqdirpos], ".searchterms"))

   # try to read the .searchterms file; if it is empty, read.table() generates an error

   dat <- try(read.table(file.path(seqdir[seqdirpos], ".searchterms"), sep="\t", header=FALSE, na.strings=""), silent=TRUE)

   if (inherits(dat, "try-error")) {

      if (cursearchterm == "") {
         .texttop(.text("nosearchterms"), sleep=1)
         return(NULL)
      }

      searchterms <- character(0)
      descriptions <- character(0)
      dates <- double(0)

   } else {

      # select searchterms column and remove duplicates

      searchterms <- dat[[1]]
      descriptions <- dat[[2]]
      if (ncol(dat) == 3L) {
         dates <- dat[[3]]
      } else {
         dates <- round(rep(as.numeric(Sys.time()), length(searchterms)), digits=2)
      }

   }

   cursearchterm2 <- cursearchterm
   cursearchtermlen <- nchar(cursearchterm2)
   maxlen <- 42L
   cursearchterm2 <- if (isTRUE(nchar(cursearchterm2) > maxlen)) paste0(substr(cursearchterm2, 1L, maxlen-3L), "...") else cursearchterm2

   searchterm <- ""
   num <- 0L
   keymode <- "select"
   whichpos <- 1L
   page <- pagesavesearch
   k <- length(searchterms)
   pages <- max(1, ceiling(k / entriesperpage))
   if (page > pages)
      page <- 1
   page <- max(1, page)

   tmp <- .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage)
   cex <- tmp$cex
   ypos <- tmp$ypos
   dist <- tmp$dist
   segpos <- tmp$segpos

   while (TRUE) {

      dev.hold()

      rect(1.4, 1.3, 8.7, 2.2, col=col.bg, border=NA)

      if (keymode=="select")
         text(1.8, 2, .text("selsearchterm", ifelse(num==0L, "", num)), pos=4, offset=0, cex=cex, family=font.mono, font=1, col=col.help)

      if (keymode=="remove")
         text(1.8, 2, .text("searchtermtoremove", ifelse(num==0L, "", num)), pos=4, offset=0, cex=cex, family=font.mono, font=1, col=col.help)

      if (keymode=="position" && whichpos==1L)
         text(1.8, 2, .text("searchtermtomove", ifelse(num==0L, "", num)), pos=4, offset=0, cex=cex, family=font.mono, font=1, col=col.help)

      if (keymode=="position" && whichpos==2L)
         text(1.8, 2, .text("searchtermnewpos", ifelse(num==0L, "", num)), pos=4, offset=0, cex=cex, family=font.mono, font=1, col=col.help)

      dev.flush()

      key <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onMouseDown=.mousedownfun, onKeybd=.keyfun)

      if (is.numeric(key)) {
         if (length(searchterms) == 0L)
            next
         if (identical(key[[3]], 1) || identical(key[[3]], 2)) {
            k <- length(searchterms)
            pages <- max(1, ceiling(k / entriesperpage))
            if (pages == 1)
               next
            oldpage <- page
            page <- page + 1
            if (page > pages)
               page <- 1
            .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage)
            next
         }
         x <- grconvertX(key[[1]], from="ndc", to="user")
         y <- grconvertY(key[[2]], from="ndc", to="user")
         if (x >= 1.5 && x <= 8.2 & y <= segpos[1] & y >= segpos[2]) {
            click <- which(y < ypos + dist & y > ypos - dist)
            click <- (page - 1) * entriesperpage + click
            if (isTRUE(click > length(searchterms)))
               next
            if (length(click) == 1L) {
               if (keymode=="select") {
                  searchterm <- searchterms[click]
                  .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage, sel=click)
                  dates[click] <- round(as.numeric(Sys.time()), digits=2)
                  Sys.sleep(0.5)
                  break
               }
               if (keymode=="remove") {
                  searchterms <- searchterms[-click]
                  descriptions <- descriptions[-click]
                  dates <- dates[-click]
                  tmp <- .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage)
                  cex <- tmp$cex
                  ypos <- tmp$ypos
                  dist <- tmp$dist
                  segpos <- tmp$segpos
                  num <- 0L
                  whichpos <- 1L
                  keymode <- "select"
               }
               if (keymode=="position") {
                  if (whichpos==1L) {
                     posfrom <- click
                     num <- 0L
                     whichpos <- 2L
                     next
                  }
                  if (whichpos==2L) {
                     posto <- click
                     num <- 0L
                     whichpos <- 1L
                     keymode <- "select"
                     searchtermtomove <- searchterms[posfrom]
                     descriptiontomove <- descriptions[posfrom]
                     datestomove <- dates[posfrom]
                     searchterms <- searchterms[-posfrom]
                     descriptions <- descriptions[-posfrom]
                     dates <- dates[-posfrom]
                     searchterms <- append(searchterms, searchtermtomove, after=posto-1)
                     descriptions <- append(descriptions, descriptiontomove, after=posto-1)
                     dates <- append(dates, datestomove, after=posto-1)
                     .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage)
                     next
                  }
               }
            }
            next
         } else {
            break
         }
      }

      # comma, q, or Escape to exit

      if (.iskey(key, "saveselsearch") || .iskey(key, "quit") || .iskey(key, "escape")) {
         if (keymode == "remove") {
            num <- 0L
            whichpos <- 1L
            keymode <- "select"
            next
         }
         if (keymode == "position") {
            num <- 0L
            whichpos <- 1L
            keymode <- "select"
            next
         }
         break
      }

      # F1 to show the help

      if (.iskey(key, "showhelp")) {
         .showhelp.searchterms()
         .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage)
         next
      }

      # down/right to show next page

      if (identical(key, "Down") || identical(key, "Right")) {
         k <- length(searchterms)
         pages <- max(1, ceiling(k / entriesperpage))
         if (pages == 1)
            next
         oldpage <- page
         page <- page + 1
         if (page > pages)
            page <- 1
         .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage)
         next
      }

      # up/left to show previous page

      if (identical(key, "Up") || identical(key, "Left")) {
         k <- length(searchterms)
         pages <- max(1, ceiling(k / entriesperpage))
         if (pages == 1)
            next
         oldpage <- page
         page <- page - 1
         if (page < 1)
            page <- pages
         .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage)
         next
      }

      # number = add number to num

      if (is.element(key, 0:9)) {
         newnum <- paste0(num, key, collapse="")
         newnum <- as.integer(newnum)
         if (nchar(newnum) > nchar(length(searchterms))) {
            next
         } else {
            num <- newnum
         }
         next
      }

      # enter = enter selected number

      if (.iskey(key, "enter")) {
         if (keymode=="select" && num==0L)
            break
         if (num < 1L || num > length(searchterms)) {
            num <- 0L
            whichpos <- 1L
            keymode <- "select"
            next
         }
         if (keymode=="select") {
            searchterm <- searchterms[num]
            .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage, sel=num)
            dates[num] <- round(as.numeric(Sys.time()), digits=2)
            Sys.sleep(0.5)
            break
         }
         if (keymode=="remove") {
            searchterms <- searchterms[-num]
            descriptions <- descriptions[-num]
            dates <- dates[-num]
            num <- 0L
            whichpos <- 1L
            keymode <- "select"
            tmp <- .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage)
            cex <- tmp$cex
            ypos <- tmp$ypos
            dist <- tmp$dist
            next
         }
         if (keymode=="position") {
            if (whichpos==1L) {
               posfrom <- num
               num <- 0L
               whichpos <- 2L
               next
            }
            if (whichpos==2L) {
               posto <- num
               num <- 0L
               whichpos <- 1L
               keymode <- "select"
               searchtermtomove <- searchterms[posfrom]
               descriptiontomove <- descriptions[posfrom]
               datestomove <- dates[posfrom]
               searchterms <- searchterms[-posfrom]
               descriptions <- descriptions[-posfrom]
               dates <- dates[-posfrom]
               searchterms <- append(searchterms, searchtermtomove, after=posto-1)
               descriptions <- append(descriptions, descriptiontomove, after=posto-1)
               dates <- append(dates, datestomove, after=posto-1)
               .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage)
               next
            }
         }
      }

      # backspace = remove last entered number

      if (.iskey(key, "backspace")) {
         if (nchar(num) == 1L) {
            num <- 0L
         } else {
            num <- as.integer(substr(num, 1L, nchar(num)-1L))
         }
         next
      }

      # s or a = save/add searchterm

      if (.iskey(key, "searchsave") && cursearchterm != "") {
         rect(1.4, 1.5, 8.7, 2.4, col=col.bg, border=NA)
         text(1.8, 2, .text("savesearchterm"), pos=4, offset=0, cex=cex, family=font.mono, font=1, col=col.help)
         text(1.8, 1.7, .text("searchterm", cursearchterm2), pos=4, offset=0, cex=cex, family=font.mono, font=1, col=col.help)
         answer <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onKeybd=.keyfun)
         if (identical(answer, "\r") || identical(answer, "ctrl-J") || .confirm(answer)) {
            searchterms <- c(searchterms, cursearchterm)
            eval(expr=switch1)
            description <- readline(prompt=style_bold(.text("description")))
            dates <- c(dates, round(as.numeric(Sys.time()), digits=2))
            eval(expr=switch2)
            descriptions <- c(descriptions, description)
            tmp <- .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage)
            cex <- tmp$cex
            ypos <- tmp$ypos
            dist <- tmp$dist
            segpos <- tmp$segpos
         }
         next
      }

      # r = go into removal mode

      if (.iskey(key, "searchremove") && length(searchterms) >= 1L) {
         keymode <- "remove"
         num <- 0L
         whichpos <- 1L
         next
      }

      # R = remove all searchterms

      if (.iskey(key, "searchremoveall")) {
         rect(1.4, 1.5, 8.7, 2.4, col=col.bg, border=NA)
         text(1.8, 2, .text("rlydelallsearchterms"), pos=4, offset=0, cex=cex, family=font.mono, font=1, col=col.help)
         answer <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onKeybd=.keyfun)
         if (.confirm(answer)) {
            searchterms <- character(0)
            descriptions <- character(0)
            tmp <- .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage)
            cex <- tmp$cex
            ypos <- tmp$ypos
            dist <- tmp$dist
            segpos <- tmp$segpos
         }
         next
      }

      # p = enter into change position mode

      if (.iskey(key, "searchposition") && length(searchterms) >= 2L) {
         keymode <- "position"
         num <- 0L
         whichpos <- 1L
         next
      }

      # t = toggle between showing searchterms and descriptions

      if (.iskey(key, "searchtoggle") && length(searchterms) >= 1L) {
         searchshow <- ifelse(searchshow == "searchterms", "descriptions", "searchterms")
         tmp <- .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage)
         cex <- tmp$cex
         ypos <- tmp$ypos
         dist <- tmp$dist
         segpos <- tmp$segpos
         next
      }

      # e = to edit the searchterms/descriptions

      if (.iskey(key, "searchedit")) {
         tmp <- data.frame(searchterm=searchterms, description=descriptions, dates=dates)
         tmp <- edit(tmp)
         searchterms <- tmp$searchterm
         descriptions <- tmp$description
         dates <- tmp$dates
         tmp <- .drawsearchterms(searchterms, descriptions, dates, searchshow, page, entriesperpage)
         cex <- tmp$cex
         ypos <- tmp$ypos
         dist <- tmp$dist
         segpos <- tmp$segpos
         next
      }

   }

   if (length(searchterms) == 0L) {
      try(file.remove(file.path(seqdir[seqdirpos], ".searchterms")), silent=TRUE)
   } else {
      write.table(data.frame(searchterms, descriptions, dates), file=file.path(seqdir[seqdirpos], ".searchterms"), sep="\t", na="", col.names=FALSE, row.names=FALSE, quote=FALSE)
   }

   #.erase(1, 1, 9, 9)

   return(list(searchterm=searchterm, searchshow=searchshow, page=page))

}

.drawsearchterms <- function(searchterms, descriptions, dates, searchshow, page, entriesperpage, sel=NULL) {

   col.bg    <- .get("col.bg")
   col.help  <- .get("col.help")
   font.mono <- .get("font.mono")

   k <- length(searchterms)
   pages <- max(1, ceiling(k / entriesperpage))

   dev.hold()

   .drawbox()

   if (k == 0L) {

      cex <- 1.0
      ypos <- NA_real_
      dist <- NA_real_
      segpos <- NA_real_
      text(1.8, 8, .text("searchterms"), pos=4, offset=0, cex=cex, family=font.mono, font=2, col=col.help)
      segments(1.8, 7.5, 8.2, 7.5, col=col.help)

   } else {

      if (searchshow == "descriptions")
         searchterms <- descriptions

      maxlen <- 60L
      searchtermslen <- nchar(searchterms)
      searchterms <- sapply(searchterms, function(x) if (isTRUE(nchar(x) > maxlen)) paste0(substr(x, 1L, maxlen-3L), "...") else x, USE.NAMES=FALSE)

      days <- pmax(0, round(as.numeric(Sys.time() - as.POSIXct(dates), units="days")))
      days <- ifelse(days > 1000, ">1000", days)

      tab <- data.frame(searchterms)
      names(tab) <- .text("searchterms")

      txt <- capture.output(print(tab, right=FALSE, print.gap=2))
      txt <- c(txt[1], "", txt[-1], "")
      txt[1] <- paste0("#", substr(txt[1], 2L, nchar(txt[1])))

      ypos1 <- 8
      ypos2 <- 2.5
      ypos <- seq(ypos1, ypos2, length.out=entriesperpage+3)

      tmp <- paste0(rep(" ", max(maxlen, nchar(txt[1]))), collapse="")
      cex <- .findcex(tmp, font=font.mono, x1=1.8, x2=7.5, y1=ypos1, y2=ypos2, mincex=1)

      toshow <- c(1:2, (page - 1) * entriesperpage + 3:(entriesperpage+2), length(txt))
      txt <- txt[toshow]

      tab <- data.frame(days)
      names(tab) <- .text("age")
      attributes(tab)$row.names <- rep("", nrow(tab))

      days <- capture.output(print(tab, print.gap=2))
      days <- c(days[1], "", days[-1], "")
      days <- days[toshow]

      segpos <- c(ypos[2], ypos[length(ypos)])
      segments(1.8, segpos[1], 8.2, segpos[1], col=col.help)
      segments(1.8, segpos[2], 8.2, segpos[2], col=col.help)

      bold <- c(2,rep(1,length(txt)-1))
      if (!is.null(sel)) {
         tohighlight <- sel - (page-1) * entriesperpage + 2
         bold[tohighlight] <- 2
      }
      text(1.8, ypos, txt,  pos=4, offset=0, cex=cex, family=font.mono, font=bold, col=col.help)
      text(8.2, ypos, days, pos=2, offset=0, cex=cex, family=font.mono, font=bold, col=col.help)

      dist <- (ypos[1] - ypos[2]) / 2
      ypos <- ypos[3:(length(ypos)-1)]

      if (pages > 1) {
         rect(4.5, 2.5-dist*0.9, 5.5, 2.5+dist*0.9, col=col.bg, border=NA)
         text(5, 2.5, paste0(page, " / ", pages), cex=cex, family=font.mono, col=col.help)
      }

   }

   dev.flush()

   return(list(cex=cex, ypos=ypos, dist=dist, segpos=segpos))

}

.showhelp.searchterms <- function() {

   lang <- .get("lang")

   col.help  <- .get("col.help")
   font.mono <- .get("font.mono")

   if (lang == "en") {

      txt <- c(
      "Help:",
      "<number> - select a query (or click on the query)",
      "s        - save a query",
      "r        - remove a query",
      "R        - remove all queries",
      "p        - change position of a query",
      "t        - toggle between queries and descriptions",
      "e        - edit queries / descriptions",
      "\U00002190 / \U00002192    - go back / forward one page",
      "F1       - show this help")

   }

   if (lang == "de") {

      txt <- c(
      "Hilfe:",
      "<Nummer> - Suche ausw\U000000E4hlen (oder auf die Suche klicken)",
      "s        - Suche sichern",
      "r        - Suche entfernen",
      "R        - alle Suchen entfernen",
      "p        - Position von Suche \U000000E4ndern",
      "t        - zwischen Suchen und Beschreibungen wechseln",
      "e        - Suchen / Beschreibungen bearbeiten",
      "\U00002190 / \U00002192    - eine Seite zur\U000000FCck / vorw\U000000E4rts gehen",
      "F1       - diese Hilfe anzeigen")

   }

   dev.hold()

   .drawbox()

   cex <- .findcex(txt, font=font.mono, x1=1.8, x2=8, y1=4.5, y2=7, mincex=1.1)
   ypos <- seq(7, 4.0, length.out=length(txt))

   text(1.8, ypos, txt, pos=4, offset=0, cex=cex, family=font.mono, font=c(2,rep(1, length(txt)-1)), col=col.help)

   dev.flush()

   .waitforclick()

}
