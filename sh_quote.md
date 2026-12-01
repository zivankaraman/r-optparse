Here's a version that works on Linux, macOS and Windows:

``` r
sh_quote <- function(path, type = if (.Platform$OS.type == "windows") "cmd" else "sh") {
  path <- as.character(path)
  type <- match.arg(type, c("sh", "cmd"))

  # Characters that are safe to leave unquoted in each shell
  safe <- if (type == "cmd") {
    "^[A-Za-z0-9_.:/\\\\+@,-]+$"      # backslash and colon are normal in Windows paths
  } else {
    "^[A-Za-z0-9_.:/+@%,=-]+$"
  }

  # Empty strings and NA need quoting/handling too
  needs_quote <- is.na(path) | !grepl(safe, path, perl = TRUE)

  quoted <- path
  idx <- which(needs_quote & !is.na(path))
  if (length(idx)) {
    quoted[idx] <- if (type == "cmd") {
      shQuote(path[idx], type = "cmd")           # "..." with embedded " escaped
    } else {
      # double quotes, escaping the four characters still special inside them
      paste0('"', gsub('([\\\\"$`])', "\\\\\\1", path[idx], perl = TRUE), '"')
    }
  }
  quoted
}
```

Examples:

``` r
sh_quote("/usr/bin/R")             # /usr/bin/R
sh_quote("/home/me/My Documents")  # "/home/me/My Documents"
sh_quote("C:\\Program Files\\R", type = "cmd")  # "C:\Program Files\R"
sh_quote("C:\\Temp\\data.csv", type = "cmd")    # C:\Temp\data.csv
sh_quote("it's $HOME")             # "it's \$HOME"
sh_quote("")                       # ""
```

Notes on the design:

- **Vectorised**: it takes a character vector and quotes each element independently.
- **Allow-list approach**: anything outside a conservative set of safe characters gets quoted. This is safer than trying to list every special character (spaces, `&`, `;`, `(`, `*`, `?`, `'`, `!`, non-ASCII, and so on).
- **Unix**: inside double quotes the shell still interprets `$`, `` ` ``, `\` and `"`, so those are backslash-escaped. If you don't need double quotes specifically, single quotes (what `shQuote()` uses on Unix) are more robust, so you could swap that branch for `shQuote(path[idx], "sh")`.
- **Windows**: I delegate to `shQuote(type = "cmd")`. Note that `cmd.exe` still expands `%VAR%` inside double quotes, and no quoting fully prevents this. That's rarely an issue for plain file paths.
- **Tilde**: a leading `~` is treated as unsafe, so it gets quoted and the shell won't expand it. Call `path.expand()` first if you want that.
- **Detection**: the `type` default is picked from `.Platform$OS.type`, so you can override it, for example when building a command for a remote machine.

Here's the function with Roxygen documentation:

``` r
#' Quote file paths for the shell only when necessary
#'
#' Wraps each path in double quotes only if it contains characters that a
#' shell would interpret specially (spaces, `&`, `;`, `(`, `*`, `$`, quotes,
#' non-ASCII characters, and so on). Paths made up exclusively of "safe"
#' characters are returned unchanged, which keeps constructed command lines
#' readable. Unlike [base::shQuote()], which always quotes, this is meant for
#' building commands passed to [system()], [system2()] and similar functions.
#'
#' @details
#' The function uses an allow-list: a path is left unquoted only if every
#' character is a letter, digit, or one of the following.
#'
#' * `type = "sh"`: `_ . : / + @ \% , = -`
#' * `type = "cmd"`: `_ . : / \\ + @ , -`
#'
#' Everything else triggers quoting.
#'
#' For `type = "sh"`, the path is enclosed in double quotes and the four
#' characters that remain special inside them (`\\`, `"`, `$` and the
#' backtick) are escaped with a backslash. For `type = "cmd"`, quoting is
#' delegated to `shQuote(type = "cmd")`. Note that `cmd.exe` expands
#' `\%VAR\%` even inside double quotes, so no quoting can fully protect paths
#' containing percent signs on Windows.
#'
#' A leading `~` is not treated as safe, so a quoted path will not be
#' tilde-expanded by the shell. Use [base::path.expand()] beforehand if you
#' want expansion.
#'
#' @param path A character vector of file paths. Each element is processed
#'   independently. `NA` values are returned as `NA`.
#' @param type The quoting convention to use: `"sh"` (Bourne-style shells such
#'   as bash and zsh, used on Linux and macOS) or `"cmd"` (Windows
#'   `cmd.exe`). Defaults to `"cmd"` on Windows and `"sh"` elsewhere. Override
#'   it when building a command for a different platform, for example a
#'   remote machine.
#'
#' @return A character vector the same length as `path`, with paths that
#'   needed it enclosed in double quotes. Empty strings are returned as `""`
#'   (a pair of double quotes).
#'
#' @seealso [base::shQuote()], [base::system()], [base::path.expand()]
#'
#' @examples
#' sh_quote("/usr/bin/R")
#' sh_quote("/home/me/My Documents")
#' sh_quote("it's $HOME")
#' sh_quote("C:/Program Files/R", type = "cmd")
#' sh_quote(c("plain.txt", "with space.txt", NA, ""))
#'
#' @export
sh_quote <- function(path, type = if (.Platform$OS.type == "windows") "cmd" else "sh") {
  path <- as.character(path)
  type <- match.arg(type, c("sh", "cmd"))

  # Characters that are safe to leave unquoted in each shell
  safe <- if (type == "cmd") {
    "^[A-Za-z0-9_.:/\\\\+@,-]+$"      # backslash and colon are normal in Windows paths
  } else {
    "^[A-Za-z0-9_.:/+@%,=-]+$"
  }

  # Empty strings and NA need quoting/handling too
  needs_quote <- is.na(path) | !grepl(safe, path, perl = TRUE)

  quoted <- path
  idx <- which(needs_quote & !is.na(path))
  if (length(idx)) {
    quoted[idx] <- if (type == "cmd") {
      shQuote(path[idx], type = "cmd")
    } else {
      paste0('"', gsub('([\\\\"$`])', "\\\\\\1", path[idx], perl = TRUE), '"')
    }
  }
  quoted
}
```

A few Roxygen details worth knowing:

- `%` is a comment character in Rd files, so it is written as `\%` in the prose. Roxygen escapes `%` in `@examples` automatically.
- Backslashes in the prose are doubled (`\\`) so they render as a single `\` in the help page.
- The examples use forward slashes in the Windows path, since they work in `cmd.exe` and avoid escaping issues in the Rd file.
- Backticks and `[fn()]` links assume Roxygen's Markdown mode. Add `Roxygen: list(markdown = TRUE)` to your `DESCRIPTION` if it isn't enabled already.
- If you'd rather not export the function, drop `@export` and add `@keywords internal`.

Here are the Roxygen docs. I've had to infer what `command_args()` and `littler_script_path()` do from their names, so please check the wording about them.

``` r
#' Get the file name of the running script
#'
#' Determines the path of the script currently being executed by `Rscript`
#' (or `R --file=`), or, failing that, by littler (`r`). It is intended to be
#' called from inside a script, for example to locate files relative to it or
#' to print a usage message.
#'
#' @details
#' The command-line arguments are obtained from `command_args()`, a wrapper
#' around [base::commandArgs()]. Everything from the first `--args` onwards
#' is discarded, so that user-supplied arguments such as a script option
#' `--file=foo` cannot be mistaken for the interpreter's own `--file=`
#' argument. The first remaining argument of the form `--file=<path>` is
#' used, with the `--file=` prefix removed.
#'
#' If no such argument is present (as is the case when a script is run through
#' littler, or when R is used interactively), the function falls back to
#' `littler_script_path()`.
#'
#' The path is returned as it was passed to the interpreter, so it may be
#' relative to the working directory at launch time. Use
#' [base::normalizePath()] if you need an absolute path. Note also that
#' R may encode spaces in the `--file=` argument (as `~+~`); this function
#' does not decode them.
#'
#' @return A character string with the script path, or `NA_character_` if it
#'   cannot be determined (for example in an interactive session, assuming
#'   `littler_script_path()` returns `NA` in that case).
#'
#' @seealso [base::commandArgs()], [base::normalizePath()]
#'
#' @examples
#' \dontrun{
#' # In a file "myscript.R" run with: Rscript myscript.R --verbose
#' script <- get_Rscript_filename()
#' script_dir <- dirname(normalizePath(script))
#' }
#'
#' # In an interactive session there is typically no script
#' get_Rscript_filename()
#'
#' @keywords internal
get_Rscript_filename <- function() {
    args <- command_args()
    args_idx <- match("--args", args)
    if (!is.na(args_idx)) {
        args <- args[seq_len(args_idx - 1L)]
    }
    prog <- sub("--file=", "", grep("^--file=", args, value = TRUE)[1L])
    if (is.na(prog)) {
        prog <- littler_script_path()
    }
    prog
}
```

Some notes:

- **Assumptions to verify:** I assumed `command_args()` wraps `commandArgs()` and that `littler_script_path()` returns `NA` (or similar) outside of littler. If it errors or returns `""` instead, adjust the `@return` section and the last example.
- **`@keywords internal`:** I assumed this is a helper. Replace it with `@export` if it is part of your public API. If you only want it documented for developers, use `@noRd` instead.
- **Unanchored `sub()`:** the code uses `sub("--file=", "", ...)` without a `^` anchor. It works because `grep()` has already restricted the matches to strings starting with `--file=`, but `sub("^--file=", "", ...)` would be slightly more precise.
- **The last example:** it is outside `\dontrun{}`, so it runs during `R CMD check` and prints `NA` there. If you'd rather not have that, move it inside `\dontrun{}` or remove it.
