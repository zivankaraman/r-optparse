# Copyright (c) 2008-2010 Allen Day
# Copyright (c) 2011-2026 Trevor L. Davis <trevor.l.davis@gmail.com>
#
#  This file is free software: you may copy, redistribute and/or modify it
#  under the terms of the GNU General Public License as published by the
#  Free Software Foundation, either version 2 of the License, or (at your
#  option) any later version.
#
#  This file is distributed in the hope that it will be useful, but
#  WITHOUT ANY WARRANTY; without even the implied warranty of
#  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
#  General Public License for more details.
#
#  You should have received a copy of the GNU General Public License
#  along with this program.  If not, see <http://www.gnu.org/licenses/>.

COL_LONG_NAME <- 1L
COL_SHORT_NAME <- 2L
COL_ACTION <- 3L
COL_MODE <- 4L
COL_DESCRIPTION <- 5L
COL_DEST <- 6L

# Fork of `getopt::getopt()` adapted for {optparse}
getopt <- function(
	spec = NULL,
	opt = NULL,
	command = get_Rscript_filename(),
	operand = "after--only",
	defaults = list(),
	constants = list()
) {
	operand <- match.arg(operand, c("after--only", "strict"))

	dashdash <- match("--", opt, nomatch = NA_integer_)
	if (!is.na(dashdash)) {
		dashdash_operands <- opt[seq_len(length(opt) - dashdash) + dashdash]
		opt <- opt[seq_len(dashdash - 1L)]
	} else {
		dashdash_operands <- NULL
	}
	inline_operands <- NULL

	opt <- normalize_opt(opt, spec)

	result <- defaults

	i <- 1L

	while (i <= length(opt)) {
		optstring <- opt[i]

		if (is_long_flag(optstring)) {
			optstring <- substring(optstring, 3)
			if (grepl("=", optstring)) {
				kv <- strsplit(optstring, "=")[[1L]]
				this_flag <- kv[1L]
				this_argument <- paste(kv[-1L], collapse = "=")
			} else {
				this_flag <- optstring
				this_argument <- NA
			}

			rowmatch <- get_rowmatch(spec, long = this_flag)

			# if we have an argument embedded via '='
			if (!is.na(this_argument)) {
				long_name <- spec[rowmatch, COL_LONG_NAME]
				action <- spec[rowmatch, COL_ACTION]
				dest_name <- spec[rowmatch, COL_DEST]
				# if we can't accept the argument, bail out
				if (
					action %in%
						c("append_const", "count", "store_const", "store_false", "store_true")
				) {
					bad_option_error_stop(paste0(
						'long flag "',
						this_flag,
						'" accepts no arguments'
					))
				} else if (action == "append") {
					result[[dest_name]] <- c(result[[dest_name]], this_argument)
					i <- i + 1L
					next
				} else {
					result[[dest_name]] <- this_argument
					i <- i + 1L
					next
				}
			}
		} else if (is_short_flag(optstring)) {
			this_flag <- substring(optstring, 2L)
			rowmatch <- get_rowmatch(spec, short = this_flag)
		} else if (operand == "strict") {
			inline_operands <- c(inline_operands, optstring)
			i <- i + 1L
			next
		} else {
			bad_option_error_stop(paste0('"', optstring, '" is not a valid option'))
		}

		long_name <- spec[rowmatch, COL_LONG_NAME]
		action <- spec[rowmatch, COL_ACTION]
		dest_name <- spec[rowmatch, COL_DEST]

		if (action == "store_const") {
			result[[dest_name]] <- constants[[long_name]]
			i <- i + 1L
			next
		} else if (action == "append_const") {
			result[[dest_name]] <- c(result[[dest_name]], constants[[long_name]])
			i <- i + 1L
			next
		} else if (action == "count") {
			result[[dest_name]] <- (result[[dest_name]] %||% 0L) + 1L
			i <- i + 1L
			next
		} else if (action %in% c("store_true", "store_false")) {
			result[[dest_name]] <- action != "store_false"
			i <- i + 1L
			next
		} else {
			# append or store: peek ahead for argument
			if (length(opt) > i) {
				peek_optstring <- opt[i + 1L]

				if (
					!is_long_flag(peek_optstring) &&
						(is_negative_number(peek_optstring) || !is_short_flag(peek_optstring))
				) {
					if (action == "append") {
						result[[dest_name]] <- c(result[[dest_name]], peek_optstring)
					} else {
						result[[dest_name]] <- peek_optstring
					}
					i <- i + 2L
					next
				}
			}
			if (action %in% c("store", "append")) {
				flag_kind <- ifelse(is_long_flag(opt[i]), "long", "short")
				bad_option_error_stop(paste0(
					flag_kind,
					' flag "',
					this_flag,
					'" requires an argument'
				))
			}
		}
	}

	for (j in seq_len(nrow(spec))) {
		dest_name <- spec[j, COL_DEST]
		if (is.character(result[[dest_name]])) {
			mode <- spec[j, COL_MODE]
			val <- result[[dest_name]]
			tryCatch(
				storage.mode(result[[dest_name]]) <- mode,
				warning = function(w) {
					warning(paste(mode, "expected, got", dQuote(val)))
				}
			)
			if (any(is.na(result[[dest_name]]) & !is.na(val))) {
				warning(paste(
					mode,
					"expected, got",
					paste(dQuote(val[is.na(result[[dest_name]]) & !is.na(val)]), collapse = ", ")
				))
			}
		}
	}
	structure(result, class = "getopt", operand = c(inline_operands, dashdash_operands))
}

getoperand <- function(x) {
	stopifnot(inherits(x, "getopt"))
	attr(x, "operand")
}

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
#' get_Rscript_filename() # returns NA
#'
#' @export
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

command_args <- function() commandArgs()

is_interactive <- function() interactive()

littler_script_path <- function() Sys.getenv("LITTLER_SCRIPT_PATH", unset = NA_character_)

is_negative_number <- function(x) {
	regexpr("^-[0-9]*\\.?[0-9]+([eE][-+]?[0-9]+)?$", x) > 0L
}

is_long_flag <- function(x) {
	startsWith(x, "--") && nchar(x) > 2L
}

is_short_flag <- function(x) {
	startsWith(x, "-") && !startsWith(x, "--") && nchar(x) == 2L
}

is_bundle <- function(o) {
	startsWith(o, "-") && !startsWith(o, "--") && nchar(o) > 2L
}

expand_bundle <- function(o) {
	paste0("-", strsplit(substring(o, 2L), "")[[1L]])
}

prev_takes_argument <- function(prev, spec) {
	if (is_long_flag(prev) && !grepl("=", prev, fixed = TRUE)) {
		rowmatch <- tryCatch(get_rowmatch(spec, long = substring(prev, 3L)), error = function(e) {
			NA_integer_
		})
	} else if (is_short_flag(prev)) {
		rowmatch <- tryCatch(get_rowmatch(spec, short = substring(prev, 2L)), error = function(e) {
			NA_integer_
		})
	} else {
		return(FALSE)
	}
	actions <- c("append", "store")
	!is.na(rowmatch) && spec[rowmatch, COL_ACTION] %in% actions
}

normalize_opt <- function(opt, spec) {
	result <- character(0L)
	for (o in opt) {
		if (!is_bundle(o)) {
			result <- c(result, o)
		} else if (!is_negative_number(o)) {
			result <- c(result, expand_bundle(o))
		} else if (length(result) > 0L && prev_takes_argument(result[length(result)], spec)) {
			result <- c(result, o)
		} else {
			result <- c(result, expand_bundle(o))
		}
	}
	result
}

`%||%` <- function(x, y) if (is.null(x)) y else x

get_rowmatch <- function(spec, long = NULL, short = NULL) {
	if (!is.null(long)) {
		rowmatch <- grep(long, spec[, COL_LONG_NAME], fixed = TRUE)
		if (length(rowmatch) == 0L) {
			bad_option_error_stop(paste0('long flag "', long, '" is invalid'))
		} else if (length(rowmatch) > 1L) {
			rowmatch <- which(long == spec[, COL_LONG_NAME])
			if (length(rowmatch) == 0L) {
				ambiguous_option_error_stop(paste0('long flag "', long, '" is ambiguous'))
			}
		}
	} else {
		rowmatch <- grep(short, spec[, COL_SHORT_NAME], fixed = TRUE)
		if (length(rowmatch) == 0L) {
			bad_option_error_stop(paste0('short flag "', short, '" is invalid'))
		}
	}
	rowmatch
}

na_omit <- function(x) {
	Filter(Negate(is.na), x)
}

sort_list <- function(unsorted_list) {
	for (ii in seq(along = unsorted_list)) {
		if (is.list(unsorted_list[[ii]])) {
			unsorted_list[[ii]] <- sort_list(unsorted_list[[ii]])
		}
	}
	unsorted_list[sort(names(unsorted_list))]
}
