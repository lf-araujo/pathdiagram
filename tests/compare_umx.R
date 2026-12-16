# The arrows pathdiagram reads must be the arrows umx makes, and the flat list
# it writes must make the same ones. Usage:
#   Rscript compare_umx.R <pathdiagram> <file.R|.org> ...
suppressMessages({library(OpenMx); library(umx)})
args <- commandArgs(TRUE); exe <- args[1]
flat <- function(x) if (is(x, "MxPath")) list(x) else if (is.list(x)) unlist(lapply(x, flat), recursive = FALSE) else NULL
arrows <- function(x) do.call(rbind, lapply(flat(x), function(p) {
  to <- if (all(is.na(p@to))) p@from else p@to
  e <- OpenMx:::expandPathConnect(p@from, to, p@connect); n <- max(length(e$from), length(e$to))
  if (!length(e$from)) return(NULL)
  r <- function(v) rep_len(v, n)
  data.frame(from = r(e$from), to = r(e$to), arrows = r(as.numeric(p@arrows)), free = r(p@free), value = r(as.numeric(p@values)),
             label = r(as.character(p@labels)), lbound = r(as.numeric(p@lbound)), ubound = r(as.numeric(p@ubound)))
}))
settle <- function(d) {                 # the later of two paths between the same variables wins
  k <- ifelse(d$arrows == 2, paste(pmin(d$from, d$to), pmax(d$from, d$to), 2), paste(d$from, d$to, 1))
  d <- d[!duplicated(k, fromLast = TRUE), ]; k <- k[!duplicated(k, fromLast = TRUE)]; d <- d[order(k), ]
  d$value[is.na(d$value)] <- 0; d$lbound[!d$free] <- NA; d$ubound[!d$free] <- NA   # bounds on a fixed path mean nothing
  two <- d$arrows == 2; lo <- pmin(d$from, d$to); hi <- pmax(d$from, d$to)
  d$from[two] <- lo[two]; d$to[two] <- hi[two]; rownames(d) <- NULL; d }
code <- function(f) {                     # each block parsed alone: one with a typo does not lose the rest
  x <- readLines(f, warn = FALSE); if (grepl("\\.R$", f)) return(as.list(parse(text = x)))
  on <- FALSE; out <- character(); all <- list()
  take <- function() { p <- try(parse(text = out), silent = TRUE); if (inherits(p, "try-error")) list() else as.list(p) }
  for (l in x) { if (grepl("^\\s*#\\+begin_src r(\\s|$)", l, ignore.case = TRUE)) { on <- TRUE; out <- character() }
    else if (grepl("^\\s*#\\+end_src", l, ignore.case = TRUE)) { if (on) all <- c(all, take()); on <- FALSE } else if (on) out <- c(out, l) }
  all }
bad <- 0; n <- 0
for (f in args[-1]) {
  ls <- system2(exe, c(shQuote(f), "--lists"), stdout = TRUE); ls <- strsplit(ls[!grepl("not fully", ls)], "\t")
  ex <- code(f)
  # run only what defines paths and plain values, in file order
  env <- new.env(); seen <- list(); fails <- list()
  for (e in ex) if (is.call(e) && as.character(e[[1]])[1] %in% c("<-", "=") && is.name(e[[2]])) {
    isp <- grepl("xPath\\(|^(c|list)\\(", paste(deparse(e[[3]]), collapse = "")); nm <- as.character(e[[2]])
    ok <- isp || grepl("^(c|paste0?|rep|[0-9\"])", paste(deparse(e[[3]]), collapse = ""))
    if (ok) { v <- try(suppressMessages(eval(e[[3]], env)), silent = TRUE)
      if (inherits(v, "try-error")) fails[[nm]] <- trimws(as.character(v)) else { assign(nm, v, env)
        if (!is(v, "MxPath") && !is.name(e[[3]]) && length(flat(v))) seen[[length(seen) + 1]] <- list(nm, v) } } }
  names_seen <- sapply(seen, `[[`, 1); used <- integer()
  for (l in ls) {
    i <- setdiff(which(names_seen == l[1]), used)[1]; if (is.na(i)) { cat("  --", basename(f), l[1], l[2], ": R did not run it alone", if (l[1] %in% names(fails)) fails[[l[1]]], "\n"); next }
    used <- c(used, i); n <- n + 1; ln <- sub("line ", "--line=", l[2]); truth <- arrows(seen[[i]][[2]])
    rd <- function(flag) system2(exe, c(shQuote(f), flag, ln), stdout = TRUE)
    mine <- read.delim(text = rd("--arrows"), colClasses = c("character", "character", "numeric", "logical", "numeric", "character", "numeric", "numeric"), na.strings = "NA", quote = "")
    a <- all.equal(truth, mine, check.attributes = FALSE)
    env2 <- new.env(); suppressMessages(eval(parse(text = rd("--flat")), env2))
    b <- all.equal(settle(truth), settle(arrows(get(ls(env2)[1], env2))), check.attributes = FALSE)
    ok <- isTRUE(a) && isTRUE(b); bad <- bad + !ok
    cat(if (ok) "  ok  " else "  BAD ", basename(f), l[1], l[2], nrow(truth), "arrows", if (!isTRUE(a)) c("\n     read:", a), if (!isTRUE(b)) c("\n     flat:", b), "\n")
  }
}
cat(n, "lists compared,", bad, "differ\n"); quit(status = as.integer(bad > 0 || n == 0))
