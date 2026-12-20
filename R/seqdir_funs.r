.seqdirsettings <- function(seqdir, seqdirpos, pageseqdir) {

   col.bg    <- .get("col.bg")
   col.help  <- .get("col.help")
   font.mono <- .get("font.mono")
   switch1   <- .get("switch1")
   switch2   <- .get("switch2")

   entriesperpage <- .get("entriesperpage")

   num <- 0L
   keymode <- "select"
   whichpos <- 1L
   page <- pageseqdir
   k <- length(seqdir)
   pages <- max(1, ceiling(k / entriesperpage))
   if (page > pages)
      page <- 1
   page <- max(1, page)

   seqdir <- normalizePath(seqdir, winslash="/")

   tmp <- .drawseqdir(seqdir, seqdirpos, page, entriesperpage)
   cex <- tmp$cex
   ypos <- tmp$ypos
   dist <- tmp$dist
   segpos <- tmp$segpos

   while (TRUE) {

      rect(1.4, 1.9, 8.7, 2.2, col=col.bg, border=NA)

      if (keymode=="select")
         text(1.8, 2, .text("selseqdir", ifelse(num==0L, "", num)), pos=4, offset=0, cex=cex, family=font.mono, font=1, col=col.help)

      if (keymode=="remove")
         text(1.8, 2, .text("seqdirtoremove", ifelse(num==0L, "", num)), pos=4, offset=0, cex=cex, family=font.mono, font=1, col=col.help)

      if (keymode=="position" && whichpos==1L)
         text(1.8, 2, .text("seqdirtomove", ifelse(num==0L, "", num)), pos=4, offset=0, cex=cex, family=font.mono, font=1, col=col.help)

      if (keymode=="position" && whichpos==2L)
         text(1.8, 2, .text("seqdirnewpos", ifelse(num==0L, "", num)), pos=4, offset=0, cex=cex, family=font.mono, font=1, col=col.help)

      key <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onMouseDown=.mousedownfun, onKeybd=.keyfun)

      if (is.numeric(key)) {
         x <- grconvertX(key[[1]], from="ndc", to="user")
         y <- grconvertY(key[[2]], from="ndc", to="user")
         if (identical(key[[3]], 1) || identical(key[[3]], 2)) {
            k <- length(seqdir)
            pages <- max(1, ceiling(k / entriesperpage))
            if (pages == 1)
               next
            oldpage <- page
            page <- page + 1
            if (page > pages)
               page <- 1
            .drawseqdir(seqdir, seqdirpos, page, entriesperpage)
            next
         }
         if (x >= 1.8 && x <= 8 && y <= segpos[1] && y >= segpos[2]) {
            click <- which(y < ypos + dist & y > ypos - dist)
            click <- (page - 1) * entriesperpage + click
            if (isTRUE(click > length(seqdir)))
               next
            if (length(click) == 1L) {
               if (keymode=="select") {
                  seqdirpos <- click
                  .drawseqdir(seqdir, seqdirpos, page, entriesperpage)
                  break
               }
               if (keymode=="remove") {
                  seqdir <- seqdir[-click]
                  if (click <= seqdirpos)
                     seqdirpos <- max(1L,seqdirpos-1L)
                  tmp <- .drawseqdir(seqdir, seqdirpos, page, entriesperpage)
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
                     seqdirtomove <- seqdir[posfrom]
                     seqdir <- seqdir[-posfrom]
                     seqdir <- append(seqdir, seqdirtomove, after=posto-1)
                     .drawseqdir(seqdir, seqdirpos, page, entriesperpage)
                     next
                  }
               }
            }
            next
         } else {
            break
         }
      }

      # F9, Escape, or q to exit

      if (.iskey(key, "seqdirsettings") || .iskey(key, "quit") || .iskey(key, "escape"))
         break

      # F1 to show the help

      if (.iskey(key, "showhelp")) {
         .showhelp.seqdir()
         .drawseqdir(seqdir, seqdirpos, page, entriesperpage)
         next
      }

      # down/right to show next page

      if (identical(key, "Down") || identical(key, "Right")) {
         k <- length(seqdir)
         pages <- max(1, ceiling(k / entriesperpage))
         if (pages == 1)
            next
         oldpage <- page
         page <- page + 1
         if (page > pages)
            page <- 1
         .drawseqdir(seqdir, seqdirpos, page, entriesperpage)
         next
      }

      # up/left to show previous page

      if (identical(key, "Up") || identical(key, "Left")) {
         k <- length(seqdir)
         pages <- max(1, ceiling(k / entriesperpage))
         if (pages == 1)
            next
         oldpage <- page
         page <- page - 1
         if (page < 1)
            page <- pages
         .drawseqdir(seqdir, seqdirpos, page, entriesperpage)
         next
      }

      # number = add number to num

      if (is.element(key, 0:9)) {
         newnum <- paste0(num, key, collapse="")
         newnum <- as.integer(newnum)
         if (nchar(newnum) > nchar(length(seqdir))) {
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
         if (num < 1L || num > length(seqdir)) {
            num <- 0L
            whichpos <- 1L
            keymode <- "select"
            next
         }
         if (keymode=="select") {
            seqdirpos <- num
            .drawseqdir(seqdir, seqdirpos, page, entriesperpage)
            num <- 0L
            whichpos <- 1L
            break
         }
         if (keymode=="remove") {
            if (length(seqdir) == 1L) {
               .texttop(.text("cannotremovesingleseqdir"), sleep=2, showlast=FALSE)
               num <- 0L
               whichpos <- 1L
               keymode <- "select"
               next
            }
            seqdir <- seqdir[-num]
            if (num <= seqdirpos)
               seqdirpos <- max(1L,seqdirpos-1L)
            num <- 0L
            whichpos <- 1L
            keymode <- "select"
            tmp <- .drawseqdir(seqdir, seqdirpos, page, entriesperpage)
            cex <- tmp$cex
            ypos <- tmp$ypos
            dist <- tmp$dist
            segpos <- tmp$segpos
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
               seqdirtomove <- seqdir[posfrom]
               seqdir <- seqdir[-posfrom]
               seqdir <- append(seqdir, seqdirtomove, after=posto-1)
               .drawseqdir(seqdir, seqdirpos, page, entriesperpage)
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

      # a = add directory

      if (keymode=="select" && .iskey(key, "seqdiradd")) {
         if (.Platform$OS.type == "windows") {
            seqdirnew <- choose.dir(caption="")
            if (is.na(seqdirnew))
               next
         } else {
            eval(expr=switch1)
            seqdirnew <- readline(prompt=style_bold(.text("addseqdir")))
            eval(expr=switch2)
            if (identical(seqdirnew, ""))
               next
            if (!dir.exists(seqdirnew)) {
               .texttop(.text("dirdoesnotexistcreate"), assign=FALSE)
               answer <- getGraphicsEvent(prompt="Chesstrainer", consolePrompt="", onKeybd=.keyfun)
               if (identical(answer, "\r") || identical(answer, "ctrl-J") || .confirm(answer)) {
                  succces <- dir.create(seqdirnew, showWarnings=FALSE, recursive=TRUE)
                  if (!succces) {
                     .texttop(.text("dircreateerror"), sleep=2)
                     next
                  }
               }
               .texttop("")
            }
         }
         seqdirnew <- normalizePath(seqdirnew, winslash="/")
         seqdir <- c(seqdir, seqdirnew)
         tmp <- .drawseqdir(seqdir, seqdirpos, page, entriesperpage)
         cex <- tmp$cex
         ypos <- tmp$ypos
         dist <- tmp$dist
         segpos <- tmp$segpos
         keymode <- "select"
         num <- 0L
         whichpos <- 1L
         next
      }

      # r = go into removal mode

      if (.iskey(key, "seqdirremove")) {
         keymode <- "remove"
         num <- 0L
         whichpos <- 1L
         next
      }

      # p = enter into change position mode

      if (.iskey(key, "seqdirposition") && length(seqdir) >= 2L) {
         keymode <- "position"
         num <- 0L
         whichpos <- 1L
         next
      }

   }

   #.erase(1, 1, 9, 9)

   return(list(seqdir=seqdir, seqdirpos=seqdirpos, page=page))

}

.drawseqdir <- function(seqdir, seqdirpos, page, entriesperpage) {

   col.bg    <- .get("col.bg")
   col.help  <- .get("col.help")
   font.mono <- .get("font.mono")

   k <- length(seqdir)
   pages <- max(1, ceiling(k / entriesperpage))

   dev.hold()

   .drawbox()

   seqdir <- gsub(path.expand("~"), "~", seqdir) # under Windows, the default path is usually "C:\\Users\\<User>\\Documents", but the default seqdir is under "C:\Users\<User>\AppData\..."
   seqdir <- gsub("\\", "/", seqdir, fixed=TRUE)

   maxlen <- 80L
   seqdirlen <- nchar(seqdir)
   seqdir <- sapply(seqdir, function(x) if (isTRUE(nchar(x) > maxlen)) paste0("...", substr(x, max(1L,nchar(x)-maxlen+4L), nchar(x))) else x, USE.NAMES=FALSE)

   tab <- data.frame(seqdir)
   names(tab) <- ""
   txt <- capture.output(print(tab, right=FALSE, print.gap=2))[-1]
   txt <- c(.text("seqdir"), "", txt, "")

   ypos1 <- 8
   ypos2 <- 2.5
   ypos <- seq(ypos1, ypos2, length.out=entriesperpage+3)

   #tmp <- paste0(rep(" ", max(70L, nchar(txt[1]))), collapse="")
   #cex <- .findcex(tmp, font=font.mono, x1=1.8, x2=7.5, y1=ypos1, y2=ypos2, mincex=1)
   #cex <- .findcex(txt, font=font.mono, x1=1.8, x2=8.2, y1=ypos1, y2=ypos2, mincex=1.1)
   cex <- .findcex(c(txt, paste0(rep(" ", 55L), collapse="")), font=font.mono, x1=1.8, x2=8.2, y1=ypos1, y2=ypos2, mincex=1)

   toshow <- c(1:2, (page - 1) * entriesperpage + 3:(entriesperpage+2), length(txt))
   txt <- txt[toshow]

   segpos <- c(ypos[2], ypos[length(ypos)])
   segments(1.8, segpos[1], 8.2, segpos[1], col=col.help)
   segments(1.8, segpos[2], 8.2, segpos[2], col=col.help)

   bold <- c(2, rep(1,length(txt)-1))
   tohighlight <- seqdirpos - (page-1) * entriesperpage + 2L
   if (tohighlight >= 1L)
      bold[tohighlight] <- 2
   text(1.8, ypos, txt, pos=4, offset=0, cex=cex, family=font.mono, font=bold, col=col.help)

   dist <- (ypos[1] - ypos[2]) / 2
   ypos <- ypos[3:(length(ypos)-1)]

   if (pages > 1) {
      rect(4.5, 2.5-dist*0.9, 5.5, 2.5+dist*0.9, col=col.bg, border=NA)
      text(5, 2.5, paste0(page, " / ", pages), cex=cex, family=font.mono, col=col.help)
   }

   dev.flush()

   return(list(cex=cex, ypos=ypos, dist=dist, segpos=segpos))

}

.showhelp.seqdir <- function() {

   lang <- .get("lang")

   col.help  <- .get("col.help")
   font.mono <- .get("font.mono")

   if (lang == "en") {

      txt <- c(
      "Sequence directory help:",
      "<number> - select a directory (or click on directory)",
      "a        - add a directory",
      "r        - remove a directory",
      "p        - change position of a directory",
      "\U00002190 / \U00002192    - go back / forward one page",
      "F1       - show this help")

   }

   if (lang == "de") {

      txt <- c(
      "Sequenzverzeichnis Hilfe:",
      "<Nummer> - Verzeichnis ausw\U000000E4hlen (oder auf das Verzeichnis klicken)",
      "a        - Verzeichnis hinzuf\U000000FCgen",
      "r        - Verzeichnis entfernen",
      "p        - Position von Verzeichnis \U000000E4ndern",
      "\U00002190 / \U00002192    - eine Seite zur\U000000FCck / vorw\U000000E4rts gehen",
      "F1       - diese Hilfe anzeigen")

   }

   dev.hold()

   .drawbox()

   cex <- .findcex(txt, font=font.mono, x1=1.8, x2=8, y1=4.5, y2=7, mincex=1.1)
   ypos <- seq(7, 4.5, length.out=length(txt))

   text(1.8, ypos, txt, pos=4, offset=0, cex=cex, family=font.mono, font=c(2,rep(1, length(txt)-1)), col=col.help)

   dev.flush()

   .waitforclick()

}
