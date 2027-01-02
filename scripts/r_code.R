# A base package's own R code, read for what rpkg-analyzer does not give: the names the
# package offers in a release. The analyser lists the functions written `name <- function`.
# When max() became a primitive, or prop.table an alias, it left that list and is still in R.

# The files R reads as code, and the analyser with it: those in R/ and in its folder for a
# platform whose name begins with a letter or a digit. mac and aqua are of old releases.
R_FILE <- "^R/((unix|windows|mac|aqua)/)?[A-Za-z0-9][^/]*\\.[RrSsq]$"

# R 0.49 and 0.60.0 to 0.61.3 name R code after its function, with no extension
# (R/abline), and 0.49 keeps it in funs/. In a package folder where no file has the
# extension, move the files to R/ and add it.
# @return the names R gave the files, named by their new ones; none in any other release.
name_r_files <- function(dir) {
  folder <- if (dir.exists(file.path(dir, "funs"))) "funs" else "R"
  files <- list.files(file.path(dir, folder), recursive = TRUE)
  if (!length(files) || any(grepl(R_FILE, file.path("R", files)))) return(character())
  if (folder == "funs") file.rename(file.path(dir, "funs"), file.path(dir, "R"))
  to <- file.path("R", paste0(files, ".R"))
  file.rename(file.path(dir, "R", files), file.path(dir, to))
  stats::setNames(file.path(folder, files), to)
}

# parse(), also for code that only old versions of R could read: strings with an escape R
# does not know ("\$"), and comparisons in a chain (0 <= x <= n), both errors in today's R.
parse_r_code <- function(text) {
  if (!validUTF8(text)) text <- iconv(text, "latin1", "UTF-8")
  text <- gsub("\r\n?", "\n", text)
  read <- function() tryCatch(parse(text = text, keep.source = FALSE), error = function(e) e)
  got <- read()
  if (!inherits(got, "error")) return(got)
  text <- .double_unknown_escapes(text)
  while (inherits(got <- read(), "error")) {
    text <- .break_comparison(text, conditionMessage(got))
    if (is.null(text)) stop(got)
  }
  got
}

# Double the backslash of each escape in a string that today's R does not know. Comments
# and names in backticks are matched too, so that a quote inside one starts no string.
.double_unknown_escapes <- function(text) {
  tokens <- gregexpr("(?s)#[^\n]*+|\"(?:[^\"\\\\]++|\\\\.)*+\"|'(?:[^'\\\\]++|\\\\.)*+'|`[^`]*+`", text, perl = TRUE)
  token <- regmatches(text, tokens)[[1L]]
  string <- grepl("^[\"']", token)
  escapes <- gregexpr("(?s)\\\\.", token[string], perl = TRUE)
  regmatches(token[string], escapes) <- lapply(regmatches(token[string], escapes), function(x) {
    ifelse(grepl("^\\\\[0-7abfnrtvxuU\\\\\"'` \n]$", x), x, paste0("\\", x))
  })
  regmatches(text, tokens) <- list(token)
  text
}

# `text` with the comparison parse() stopped at turned into a sum, which changes what the
# code computes and not which names it assigns. NULL when it stopped at something else.
.break_comparison <- function(text, message) {
  at <- as.integer(regmatches(message, regexec("^<text>:([0-9]+):([0-9]+):", message))[[1L]][-1L])
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  # At the end of code that is not finished, it stops after the last line.
  if (length(at) != 2L || at[1L] > length(lines)) return(NULL)
  rest <- substring(lines[at[1L]], at[2L])
  sum <- sub("^(==|!=|<=|>=|<|>)", "+", rest)
  if (sum == rest) return(NULL)
  lines[at[1L]] <- paste0(substr(lines[at[1L]], 1L, at[2L] - 1L), sum)
  paste(lines, collapse = "\n")
}

# The environments that R's own code names when it means the package it is in.
PACKAGE_ENVIRONMENTS <- list(quote(.BaseNamespaceEnv), quote(topenv()), quote(baseenv()))

#' The names some code assigns where it runs, functions or not: with `<-`, `=`, `->` and
#' assign(), in chains, and inside if(), for() and braces. Both branches of an if() count,
#' because R has one of them on each platform, unless its condition is TRUE or FALSE. What
#' is assigned inside a function, inside local(), or into another environment does not
#' count, but assign() into the package's own environment does. rm() takes a name away.
#'
#' A generic that setGeneric("name") makes counts wherever the call is: methods makes its
#' own in functions that it runs while R is built, show() in 1.5.1 for one.
assigned_names <- function(code) {
  found <- new.env()
  found$names <- character()
  add <- function(name) found$names <- union(found$names, name)
  # The variable an assignment changes: x in names(x$y) <- z.
  target <- function(e) {
    while (is.call(e)) e <- e[[2L]]
    as.character(e)
  }
  # `here` is FALSE inside local(), where `<-` does not reach the package.
  walk <- function(e, here) {
    if (!is.call(e)) return(invisible(NULL))
    into <- function(i, here) for (j in i) if (is.call(e[[j]])) walk(e[[j]], here)
    rest <- seq_along(e)[-1L]
    f <- if (is.name(e[[1L]])) as.character(e[[1L]]) else ""
    if (f %in% c("function", "quote", "bquote", "expression", "substitute", "~", "with", "within")) {
      # Code that is not run, or not here.
    } else if (f %in% c("<-", "=")) {
      into(3L, here)
      if (here) add(target(e[[2L]]))
    } else if (f == "if" && is.logical(e[[2L]])) {
      into(if (e[[2L]]) 3L else rest[-(1:2)], here)
    } else if (f == "for") {
      if (here) add(as.character(e[[2L]]))
      into(3:4, here)
    } else if (f %in% c("local", "evalq")) {
      m <- match.call(if (f == "local") local else evalq, e)
      own <- if (is.null(m$envir)) f == "evalq" && here else list(m$envir) %in% PACKAGE_ENVIRONMENTS
      walk(m$expr, own)
    } else if (f == "assign") {
      into(rest, here)
      m <- match.call(assign, e)
      env <- if (is.null(m$envir)) m$pos else m$envir
      own <- if (is.null(env) || identical(env, quote(environment()))) here else list(env) %in% PACKAGE_ENVIRONMENTS
      if (own && is.character(m$x)) add(m$x)
    } else if (f %in% c("rm", "remove") && is.null(names(e))) {
      if (here) found$names <- setdiff(found$names, vapply(as.list(e)[-1L], as.character, ""))
    } else {
      into(rest, here)
    }
    invisible(NULL)
  }
  generics <- function(e) {
    if (is.call(e) && length(e) > 1L && identical(e[[1L]], quote(setGeneric)) && is.character(e[[2L]])) {
      add(e[[2L]])
    }
    for (i in seq_along(e)) if (is.call(e[[i]]) || is.pairlist(e[[i]])) generics(e[[i]])
  }
  for (e in as.list(code)) {
    walk(e, TRUE)
    if ("setGeneric" %in% all.names(e)) generics(e)
  }
  found$names
}

# Whether the code holds a function as the analyser looks for one: `name <- function`,
# at the top level.
defines_function <- function(code) {
  is_call_to <- function(e, f) is.call(e) && is.name(e[[1L]]) && as.character(e[[1L]]) %in% f
  any(vapply(as.list(code), function(e) is_call_to(e, c("<-", "=")) && is_call_to(e[[3L]], "function"), NA))
}

#' R's primitives, from the lines of src/main/names.c. Each entry of its table is
#' {"name", c_function, code, eval, arity, ...}. `eval` is three digits, XYZ, and a Y of 1
#' says that the function is only reached through .Internal(); the others are primitives.
#' It is so in every release since 0.49. Entries for one platform count, as R code does.
primitive_names <- function(lines) {
  text <- gsub("(?s)/\\*.*?\\*/", "", paste(lines, collapse = "\n"), perl = TRUE)
  text <- gsub("(?s)#if 0\\b.*?#endif", "", text, perl = TRUE)
  table <- regmatches(text, regexec("(?s)R_FunTab\\[\\]\\s*=\\s*\\{(.*?)\n\\};", text, perl = TRUE))[[1L]][2L]
  start <- "\\{\\s*\"((?:[^\"\\\\]|\\\\.)*)\"\\s*,"
  entry <- paste0(start, "\\s*\\w+\\s*,[^,]*,\\s*([0-9]+)\\s*,")
  matches <- function(pattern) regmatches(table, gregexpr(pattern, table, perl = TRUE))[[1L]]
  found <- if (!is.na(table)) matches(entry)
  if (!length(found) || length(found) != length(matches(start))) {
    stop("could not read the table of functions in src/main/names.c", call. = FALSE)
  }
  eval <- as.integer(sub(paste0(entry, "$"), "\\2", found, perl = TRUE))
  sub(paste0(entry, "$"), "\\1", found, perl = TRUE)[eval %/% 10L %% 10L != 1L]
}

# What the NAMESPACE in `dir` declares: the names export() lists and the
# exportPattern() expressions. NULL when there is no NAMESPACE, and then R
# exports everything (base, and every package before R 1.7).
.declared_exports <- function(dir) {
  ns_file <- file.path(dir, "NAMESPACE")
  if (!file.exists(ns_file)) return(NULL)
  x <- parse_namespace(paste(readLines(ns_file, warn = FALSE), collapse = "\n"))$exports
  pattern <- startsWith(x, "pattern:")
  list(names = unique(x[!pattern]), patterns = sub("^pattern:", "", x[pattern]))
}

# Which of `names` any of `patterns` matches. A pattern R cannot compile matches
# nothing.
.matches_any <- function(names, patterns) {
  hit <- logical(length(names))
  for (p in patterns) {
    hit <- hit | tryCatch(suppressWarnings(grepl(p, names)), error = function(e) FALSE)
  }
  hit
}

#' Read the R code of a package folder as package_dir() makes it.
#'
#' With a NAMESPACE a package offers the names in export(), its own or another package's,
#' and those of its own that an exportPattern() matches. Without one it offers every name
#' it assigns, and base also R's primitives.
#' @return list(offered, lines, functions, patterns): the names, sorted; whether there is any
#'   code, comments aside; whether it holds a function the analyser should find; and the
#'   exportPattern() expressions, NULL without a NAMESPACE.
read_r_code <- function(dir, package) {
  files <- file.path("R", list.files(file.path(dir, "R"), recursive = TRUE))
  code <- lapply(sort(grep(R_FILE, files, value = TRUE), method = "radix"), function(file) {
    path <- file.path(dir, file)
    tryCatch(as.list(parse_r_code(rawToChar(readBin(path, "raw", file.size(path))))), error = function(e) {
      stop(sprintf("could not read %s: %s", file, conditionMessage(e)), call. = FALSE)
    })
  })
  code <- unlist(code, recursive = FALSE)
  names <- assigned_names(code)
  declared <- .declared_exports(dir)
  offered <- if (!is.null(declared)) {
    c(declared$names, names[.matches_any(names, declared$patterns)])
  } else if (identical(package, "base")) {
    names_c <- file.path(dir, "src", "main", "names.c")
    c(names, primitive_names(if (file.exists(names_c)) readLines(names_c, warn = FALSE)))
  } else {
    names
  }
  list(offered = sort(unique(offered), method = "radix"), lines = length(code) > 0L,
       functions = defines_function(code), patterns = declared$patterns)
}

# Stop when the analyser did not see a package's R code: its zeros would read as facts.
check_r_code_seen <- function(metrics, code) {
  if (code$lines && !isTRUE(metrics$loc_r > 0L)) {
    stop("rpkg-analyzer counted no lines in its R code", call. = FALSE)
  }
  if (code$functions && !any(attr(metrics, "functions")$lang %in% "r")) {
    stop("rpkg-analyzer found no function in its R code", call. = FALSE)
  }
}

# Stop when the analyser cannot say what a package with a NAMESPACE exports. It gives no number
# when it cannot read a pattern (a back reference, \b), and no number means no NAMESPACE.
check_exports_known <- function(metrics, code) {
  if (is.null(code$patterns) || !is.na(metrics$n_exports %||% NA)) return(invisible())
  patterns <- if (length(code$patterns)) {
    sprintf(", with exportPattern(%s)", paste(encodeString(code$patterns, quote = '"'), collapse = ", "))
  }
  stop("rpkg-analyzer cannot say what the NAMESPACE exports", patterns, call. = FALSE)
}
