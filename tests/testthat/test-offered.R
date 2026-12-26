# What a package offers in a release: the names a user of it finds, functions or not.

names_in <- function(...) assigned_names(parse_r_code(paste(c(...), collapse = "\n")))

test_that("a name assigned at the top level counts however it is written", {
  expect_setequal(names_in("a <- function() 1", "b = 2", "3 -> d", "\"e<-\" <- function(x, value) x",
                           "`f g` <- NULL", "'h' <- 1"),
                  c("a", "b", "d", "e<-", "f g", "h"))
  expect_setequal(names_in("colours <- colors <- function() 1", "p <- (q <- 2)", "{ r <- 1; s <- 2 }"),
                  c("colours", "colors", "p", "q", "r", "s"))
  expect_setequal(names_in("assign(\"a\", 1)", "assign(x = 'b', value = c <- 2)"), c("a", "b", "c"))
  # Changing a part of an object leaves it assigned here.
  expect_setequal(names_in("environment(f) <- environment()", "x$y$z <- 1", "names(k[[1]]) <- 'n'"),
                  c("f", "x", "k"))
  expect_setequal(names_in("for (n in 1:3) last <- n"), c("n", "last"))
  expect_identical(names_in(""), character())
})

test_that("names inside if() count on every platform, and not where the code never runs", {
  expect_setequal(names_in("if(.Platform$OS.type == 'windows') { a <- 1 } else { b <- 2 }"), c("a", "b"))
  expect_setequal(names_in("if(FALSE) a <- 1 else b <- 2", "if(TRUE) d <- 1 else e <- 2", "if(FALSE) { g <- 1 }"),
                  c("b", "d"))
})

test_that("what is assigned somewhere else is not a name of the package", {
  expect_setequal(names_in("a <- function(x) { inner <- x; inner }", "b <- local({ hidden <- 1; hidden })"),
                  c("a", "b"))
  expect_setequal(names_in("assign('max', function(...) NULL, envir = .ArgsEnv)", "assign('n', 1, .Env)",
                           "assign('end', 1, env = .CompletionEnv)", "assign('p', 1, pos = 2)",
                           "evalq(count <- 0, .TkRoot$env)", "with(e, w <- 1)", "q <- quote(z <- 1)"),
                  "q")
  # An argument's name is no assignment, but an assignment in an argument is one.
  expect_setequal(names_in("f(x = 1, y <- 2)"), "y")
  expect_setequal(names_in("a <- 1; b <- 2; d <- 3", "rm(a)", "rm('b')", "rm(list = 'd')"), "d")
})

test_that("local() code that assigns to the package's own environment counts", {
  expect_setequal(names_in("local({ x <- 1; assign('a', x, envir = .BaseNamespaceEnv) })",
                           "local({ assign('b', 1, envir = topenv()); assign('no', 1) })",
                           "assign('d', 1, envir = environment())"),
                  c("a", "b", "d"))
})

test_that("code today's R cannot parse is read as old R read it", {
  # Escapes R once passed over, and comparisons in a chain.
  expect_setequal(names_in("a <- function(x) sub(\"\\\\.R$ \\(x\\) \\$\", '', x)", "b <- function(n) 0 <= n <= 3 != TRUE",
                           "# it's \\( here", "d <- '\\. \"'"), c("a", "b", "d"))
  expect_setequal(names_in("a <- 1\r\nb <- function() {\r\n  2\r\n}\r"), c("a", "b"))
  latin1 <- rawToChar(as.raw(c(0x61, 0x3c, 0x2d, 0x22, 0xe9, 0x22)))          # a<-"<e acute>"
  expect_identical(names_in(latin1), "a")
  expect_error(parse_r_code("a <- function( {"), "unexpected")
})

test_that("a generic function counts wherever the code makes it", {
  # methods 1.5.1 has show() only from here, a function it runs while R is built.
  expect_setequal(names_in(".InitShowMethods <- function(envir) {",
                           "  if(TRUE) setGeneric('show', function(object) standardGeneric('show'), where = envir)",
                           "  setGeneric(f)", "  hidden <- 1", "}", "setGeneric(\"AIC\")"),
                  c(".InitShowMethods", "show", "AIC"))
})

test_that("it is known whether the code defines a function as the analyser looks for one", {
  has <- function(code) defines_function(parse_r_code(code))
  expect_true(has("x <- 1; a <- function() 1"))
  expect_true(has("'a' = function() 1"))
  expect_false(has("a <- 1; b <- local(function() 1); c <- d <- function() 1; if(x) e <- function() 1"))
  expect_false(has(""))
})

NAMES_C <- c("/* eval: XYZ {\"no\", do_no, 0, 1, 1, PP}, */", "attribute_hidden FUNTAB R_FunTab[] =", "{",
  "{\"if\",\t\tdo_if,\t\t0,\t200,\t-1,\t{PP_IF,\t     PREC_FN,\t  1}},",
  "{\"{\",\t\tdo_begin,\t0,\t200,\t-1,\tPP_CURLY,\t0},",
  "{\"break\",\tdo_break,\tCTXT_BREAK,0,\t-1,\tPP_BREAK,\t0},",
  "{\"names<-\",\tdo_x,\t\t0,\t1,\t2,\t{PP_FUNCALL, PREC_LEFT, 1}},",
  "{\"warning\",\tdo_warning,\t0,\t101,\t1,\tPP_FUNCALL,\t0},",
  "{\"cat\",\t\tdo_cat,\t\t0,\t111,\t6,\t{PP_FUNCALL, PREC_FN,\t0}},",
  "{\"eapply\",\tdo_eapply,\t0,\t10,\t4,\tPP_FUNCALL},", "{\"get\", do_get, 1, 211, 4, PP_FUNCALL},",
  "#if 0", "{\"never\", do_never, 0, 1, 1, PP_FUNCALL},", "#endif",
  "#ifdef Win32", "{\"shell\", do_shell, 0, 1, 1, PP_FUNCALL},", "#endif",
  "/* {\"old\", do_old, 0, 1, 1, PP_FUNCALL}, */", "{NULL,\t\tNULL,\t\t0,\t0,\t0,\t{0}},", "};",
  "static struct { const char *name; int x; } more[] = {{\"after\", do_after, 0, 1, 1}};")

test_that("a primitive is an entry of names.c whose eval column has no 1 in the tens", {
  expect_setequal(primitive_names(NAMES_C), c("if", "{", "break", "names<-", "warning", "shell"))
  expect_error(primitive_names("int main(void) { return 0; }"), "names.c")
  # An entry in a form this does not know stops it, rather than going missing.
  expect_error(primitive_names(sub("0,\t101", "0,\tEVAL", NAMES_C)), "names.c")
})

# A package folder with this R code, NAMESPACE and names.c.
package_folder <- function(code, namespace = NULL, names_c = NULL, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(dir, "R", "unix"), recursive = TRUE)
  dir.create(file.path(dir, "src", "main"), recursive = TRUE)
  writeLines(code, file.path(dir, "R", "code.R"))
  writeLines("on_unix <- function() 1", file.path(dir, "R", "unix", "more.r"))
  writeLines("not R code (", file.path(dir, "R", "notes.txt"))
  if (!is.null(namespace)) writeLines(namespace, file.path(dir, "NAMESPACE"))
  if (!is.null(names_c)) writeLines(names_c, file.path(dir, "src", "main", "names.c"))
  dir
}

test_that("without a NAMESPACE a package offers all it assigns, and base its primitives too", {
  offered <- function(dir, package) read_r_code(dir, package)$offered
  code <- c("max2 <- function(...) 1", "pi2 <- 3")
  expect_identical(offered(package_folder(code, names_c = NAMES_C), "stats"), c("max2", "on_unix", "pi2"))
  expect_identical(offered(package_folder(code, names_c = NAMES_C), "base"),
                   sort(c("max2", "on_unix", "pi2", "if", "{", "break", "names<-", "warning", "shell"), method = "radix"))
  expect_error(offered(package_folder(code), "base"), "names.c")
})

test_that("with a NAMESPACE a package offers what it exports, its own or not", {
  dir <- package_folder(c("tkadd <- function() 1", "tk_colours <- 'red'", "hidden <- 1"),
                        c("export(show, dist)", "exportPattern('^tk')", "importFrom(stats, dist)"))
  expect_identical(read_r_code(dir, "tcltk")$offered, c("dist", "show", "tk_colours", "tkadd"))
})

test_that("a pattern is the string R reads, one R cannot compile is passed over, and a name counts once", {
  offered <- function(...) read_r_code(package_folder(c(".__C__a <- 1", ".__T__b <- 2", "x__C__ <- 3"), c(...)), "methods")$offered
  expect_identical(offered('exportPattern("^\\\\.__C__", "^\\\\.__T__")', "export(e, .__C__a)", "export(e)"),
                   c(".__C__a", ".__T__b", "e"))
  expect_identical(expect_silent(offered('exportPattern("(")', 'exportPattern("^x")')), "x__C__")
})

test_that("R code is what ends in one of the five endings R reads", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "R"))
  files <- c("a.R", "b.r", "c.S", "d.s", "e.q", "f.Rd", "g.Q", "h.txt", "sysdata.rda")
  for (f in files) writeLines(paste0(substr(f, 1, 1), "_ <- 1"), file.path(dir, "R", f))
  expect_identical(read_r_code(dir, "p")$offered, c("a_", "b_", "c_", "d_", "e_"))
  # One such file is enough to say that this release has endings.
  for (f in c("b.r", "c.S", "d.s", "e.q")) {
    one <- withr::local_tempdir()
    dir.create(file.path(one, "R"))
    file.create(file.path(one, "R", c(f, "README")))
    expect_identical(name_r_files(one), character(), info = f)
    expect_setequal(list.files(file.path(one, "R")), c(f, "README"))
  }
})

test_that("R code lies in R/ or in its folder for a platform, and its name begins with a letter or a digit", {
  dir <- withr::local_tempdir()
  files <- c("a.R", "2d.R", "unix/u.R", "windows/w.R", "mac/m.R", "aqua/q.R",
             ".hidden.R", "_draft.R", "unix/.u.R", "old/o.R", "unix/old/p.R")
  for (d in unique(dirname(file.path(dir, "R", files)))) dir.create(d, recursive = TRUE)
  for (i in seq_along(files)) writeLines(sprintf("x%02d <- 1", i), file.path(dir, "R", files[i]))
  expect_identical(read_r_code(dir, "p")$offered, sprintf("x%02d", 1:6))
})

test_that("R code that cannot be read names its file", {
  expect_error(read_r_code(package_folder("a <- function( {"), "stats"), "R/code.R")
})
