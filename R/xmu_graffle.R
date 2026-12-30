# ==============================================================================
# Native OmniGraffle (.graffle) SEM diagram emitter for umx
# Pure base R (zero new DESCRIPTION dependencies).
# Internal helpers routed through xmu_dot_maker() when
# umx_set_plot_format("graffle") is active.
# ==============================================================================

#' Escape special XML characters for Apple Property List output (internal)
#'
#' @param text Character scalar to escape.
#' @return XML-escaped character scalar.
#' @noRd
xmu_xml_escape <- function(text) {
	text = as.character(text)
	text = gsub("&", "&amp;", text, fixed = TRUE)
	text = gsub("<", "&lt;", text, fixed = TRUE)
	text = gsub(">", "&gt;", text, fixed = TRUE)
	return(text)
}

#' Mark an R list as an XML plist array rather than dict (internal)
#'
#' @param x A list or atomic vector to serialize as `<array>`.
#' @return List with class `"xmu_plist_array"`.
#' @noRd
xmu_plist_array <- function(x) {
	if (!is.list(x)) {
		x = as.list(x)
	}
	class(x) = "xmu_plist_array"
	return(x)
}

#' Mark an R list as an XML plist dict (internal)
#'
#' @param x A named list (may be empty) to serialize as `<dict>`.
#' @return List with class `"xmu_plist_dict"`.
#' @noRd
xmu_plist_dict <- function(x = list()) {
	class(x) = "xmu_plist_dict"
	return(x)
}

#' Serialize an R object to Apple XML Property List 1.0 text (internal)
#'
#' @param obj R object (named list -> dict, unnamed/array list -> array,
#'   character -> string, integer -> integer, double -> real, logical -> true/false).
#' @param indent Integer indentation level in tabs.
#' @return Character scalar containing XML fragment.
#' @noRd
xmu_plist_serialize <- function(obj, indent = 0L) {
	pad = paste(rep("\t", indent), collapse = "")

	if (is.logical(obj) && length(obj) == 1L) {
		if (isTRUE(obj)) {
			return(paste0(pad, "<true/>"))
		} else {
			return(paste0(pad, "<false/>"))
		}
	}
	if (is.integer(obj) && length(obj) == 1L) {
		return(paste0(pad, "<integer>", as.character(obj), "</integer>"))
	}
	if (is.numeric(obj) && length(obj) == 1L) {
		numStr = formatC(obj, digits = 12, format = "fg", flag = "")
		if (!grepl("[.eE]", numStr)) {
			numStr = paste0(numStr, ".0")
		}
		return(paste0(pad, "<real>", numStr, "</real>"))
	}
	if (is.character(obj) && length(obj) == 1L) {
		return(paste0(pad, "<string>", xmu_xml_escape(obj), "</string>"))
	}

	isArray = inherits(obj, "xmu_plist_array")
	isDict  = inherits(obj, "xmu_plist_dict")
	if (!isArray && !isDict) {
		if (is.list(obj)) {
			nms = names(obj)
			if (!is.null(nms) && length(nms) == length(obj) && all(nzchar(nms))) {
				isDict = TRUE
			} else {
				isArray = TRUE
			}
		} else {
			obj = as.list(obj)
			isArray = TRUE
		}
	}

	if (isDict) {
		if (length(obj) == 0L) {
			return(paste0(pad, "<dict/>"))
		}
		nms = names(obj)
		ord = order(nms)
		parts = character(length(ord) * 2L + 2L)
		parts[1L] = paste0(pad, "<dict>")
		pos = 2L
		for (idx in ord) {
			parts[pos] = paste0(pad, "\t<key>", xmu_xml_escape(nms[idx]), "</key>")
			parts[pos + 1L] = xmu_plist_serialize(obj[[idx]], indent = indent + 1L)
			pos = pos + 2L
		}
		parts[length(parts)] = paste0(pad, "</dict>")
		return(paste(parts, collapse = "\n"))
	}

	# Array
	if (length(obj) == 0L) {
		return(paste0(pad, "<array/>"))
	}
	parts = character(length(obj) + 2L)
	parts[1L] = paste0(pad, "<array>")
	for (i in seq_along(obj)) {
		parts[i + 1L] = xmu_plist_serialize(obj[[i]], indent = indent + 1L)
	}
	parts[length(parts)] = paste0(pad, "</array>")
	return(paste(parts, collapse = "\n"))
}

#' Wrap serialized object in Apple XML Plist 1.0 document header (internal)
#'
#' @param obj Top-level plist dict.
#' @return Complete UTF-8 XML plist string.
#' @noRd
xmu_plist_to_xml <- function(obj) {
	header = paste(
		'<?xml version="1.0" encoding="UTF-8"?>',
		'<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">',
		'<plist version="1.0">',
		sep = "\n"
	)
	body = xmu_plist_serialize(obj, indent = 0L)
	return(paste0(header, "\n", body, "\n</plist>\n"))
}

#' Format a path estimate label with APA stripped leading zeros (internal)
#'
#' @param label Raw label string from DOT.
#' @param strip_zero Logical; whether to strip leading `"0."` to `"."`.
#' @return Formatted display label string.
#' @noRd
xmu_graffle_format_label <- function(label, strip_zero = TRUE) {
	if (is.null(label) || is.na(label) || !nzchar(label)) {
		return("")
	}
	out = as.character(label)
	# Unescape literal \n from DOT strings into real newline
	out = gsub("\\\\n", "\n", out)
	if (isTRUE(strip_zero)) {
		# Replace standalone or bracketed 0.xx / -0.xx with .xx / -.xx
		out = gsub("(^|[^0-9.])(-?)0\\.", "\\1\\2.", out, perl = TRUE)
	}
	return(out)
}

#' Parse leading numeric estimate from a DOT edge label (internal)
#'
#' Handles raw decimals (`"0.04"`, `"-0.18"`, `".05"`), fixed-prefix labels
#' (`"@1"`), multiline CI strings (`"0.90\\n[0.64, 1.00]"`), and already-stripped
#' umx labels (`"05"` or `"0"`).
#'
#' @param label Raw label string from DOT.
#' @return Numeric scalar, or `NA_real_` if non-numeric.
#' @noRd
xmu_graffle_parse_num <- function(label) {
	if (is.null(label) || is.na(label) || !nzchar(label)) {
		return(NA_real_)
	}
	txt = trimws(as.character(label))
	# Take first line if multiline CI
	txt = sub("(\\\\n|\n).*$", "", txt)
	txt = sub("^@", "", txt)
	# Extract first numeric token
	m = regexpr("^-?[0-9]*\\.?[0-9]+", txt, perl = TRUE)
	if (m[1L] < 1L) {
		return(NA_real_)
	}
	tok = regmatches(txt, m)
	# Legacy umx strip_zero produces "05" or "-01" (leading zero without dot)
	if (grepl("^-?0[0-9]+$", tok)) {
		sgn = ifelse(startsWith(tok, "-"), -1, 1)
		digitsOnly = sub("^-?", "", tok)
		return(sgn * as.numeric(paste0("0.", digitsOnly)))
	}
	val = suppressWarnings(as.numeric(tok))
	return(val)
}

#' Check whether an edge represents a near-zero estimate for dashed styling (internal)
#'
#' @param label Raw label string.
#' @param numVal Parsed numeric value.
#' @param style Explicit DOT style (`"solid"` or `"dashed"`).
#' @param threshold Numeric threshold below which estimates dash (default 0.05).
#' @return Logical scalar.
#' @noRd
xmu_graffle_is_near_zero <- function(label, numVal, style = "solid", threshold = 0.05) {
	if (identical(style, "dashed")) {
		return(TRUE)
	}
	if (!is.na(label) && startsWith(trimws(label), "@")) {
		# Fixed non-zero parameters like @1 stay solid; fixed @0 dashes
		return(!is.na(numVal) && abs(numVal) < threshold)
	}
	if (!is.na(numVal) && abs(numVal) < threshold) {
		return(TRUE)
	}
	return(FALSE)
}

#' Parse a DOT edge color name or hex string into sRGB `[0, 1]` (internal)
#'
#' Maps standard umx selection-step colors (`"red"`, `"green"`, `"blue"`) to
#' readable publication tones and falls back to `grDevices::col2rgb()` for any
#' other R color name or `#RRGGBB` hex code.
#'
#' @param colName Character scalar color name or hex string, or `NA`.
#' @return Length-3 numeric vector `c(r, g, b)` in `[0, 1]`, or `NULL`.
#' @noRd
xmu_graffle_parse_color <- function(colName) {
	if (is.null(colName) || length(colName) == 0L || is.na(colName)) {
		return(NULL)
	}
	key = tolower(trimws(as.character(colName[1L])))
	if (!nzchar(key) || identical(key, "na")) {
		return(NULL)
	}
	if (identical(key, "red"))   { return(c(0.84, 0.15, 0.16)) }
	if (identical(key, "green")) { return(c(0.14, 0.58, 0.24)) }
	if (identical(key, "blue"))  { return(c(0.12, 0.40, 0.78)) }
	val = tryCatch(as.numeric(grDevices::col2rgb(key)[, 1L]) / 255.0, error = function(e) NULL)
	if (is.null(val) || length(val) != 3L || any(!is.finite(val))) {
		return(NULL)
	}
	return(val)
}

#' Split a string on a delimiter outside double quotes (internal)
#'
#' @param text Character scalar.
#' @param delim Single-character delimiter (default `";"`).
#' @return Character vector of trimmed non-empty tokens.
#' @noRd
xmu_split_unquoted <- function(text, delim = ";") {
	chars = strsplit(text, "", fixed = TRUE)[[1L]]
	n = length(chars)
	if (n == 0L) {
		return(character(0))
	}
	out = character(0)
	inQuote = FALSE
	escaped = FALSE
	startIdx = 1L
	for (i in seq_len(n)) {
		ch = chars[i]
		if (escaped) {
			escaped = FALSE
			next
		}
		if (ch == "\\" && inQuote) {
			escaped = TRUE
			next
		}
		if (ch == '"') {
			inQuote = !inQuote
			next
		}
		if (!inQuote && ch == delim) {
			piece = trimws(substr(text, startIdx, i - 1L))
			if (nzchar(piece)) {
				out = c(out, piece)
			}
			startIdx = i + 1L
		}
	}
	if (startIdx <= n) {
		piece = trimws(substr(text, startIdx, n))
		if (nzchar(piece)) {
			out = c(out, piece)
		}
	}
	return(out)
}

#' Extract a DOT attribute value from an attribute bracket string (internal)
#'
#' @param attrStr Content inside `[...]`.
#' @param key Attribute name (e.g. `"label"`, `"dir"`, `"shape"`).
#' @return Character scalar or `NA_character_`.
#' @noRd
xmu_dot_get_attr <- function(attrStr, key) {
	if (is.na(attrStr) || !nzchar(attrStr)) {
		return(NA_character_)
	}
	# Quoted value first
	patQ = paste0("(?<![A-Za-z0-9_])", key, "\\s*=\\s*\"([^\"]*)\"")
	mQ = regexec(patQ, attrStr, perl = TRUE)
	hitQ = regmatches(attrStr, mQ)[[1L]]
	if (length(hitQ) >= 2L) {
		return(hitQ[2L])
	}
	# Unquoted token
	patU = paste0("(?<![A-Za-z0-9_])", key, "\\s*=\\s*([^,\\s\\]]+)")
	mU = regexec(patU, attrStr, perl = TRUE)
	hitU = regmatches(attrStr, mU)[[1L]]
	if (length(hitU) >= 2L) {
		return(hitU[2L])
	}
	return(NA_character_)
}

#' Clean a DOT node identifier (strip quotes and optional port suffix) (internal)
#'
#' @param rawId Raw token from DOT statement.
#' @return List with `id` and `port` (`NA_character_` if absent).
#' @noRd
xmu_dot_clean_node_ref <- function(rawId) {
	tok = trimws(rawId)
	port = NA_character_
	if (startsWith(tok, '"')) {
		# Quoted id possibly followed by :port
		m = regexec('^"([^"]+)"(?::([a-zA-Z_]+))?$', tok, perl = TRUE)
		hit = regmatches(tok, m)[[1L]]
		if (length(hit) >= 2L) {
			id = hit[2L]
			if (length(hit) >= 3L && nzchar(hit[3L])) {
				port = hit[3L]
			}
			return(list(id = id, port = port))
		}
	}
	if (grepl(":", tok, fixed = TRUE)) {
		parts = strsplit(tok, ":", fixed = TRUE)[[1L]]
		id = gsub('^"|"$', "", parts[1L])
		port = parts[2L]
	} else {
		id = gsub('^"|"$', "", tok)
	}
	return(list(id = id, port = port))
}

#' Parse a umx Graphviz DOT digraph string into structured nodes, edges, and ranks (internal)
#'
#' Supports the full subset of DOT emitted by `umxPlot*()` and `xmu_dot_*()`
#' helpers: `shape = circle|square|box|ellipse|triangle`, `{rank=min|same|max; ...}`
#' with semicolon- or space-separated lists, directed and `dir=both` edges,
#' self-loop variances, `headport`/`tailport`, and inline rank clauses.
#'
#' @param digraph Character scalar containing DOT source.
#' @return Named list with `title`, `nodes` (`data.frame`), `edges` (`data.frame`),
#'   and `ranks` (`list(min = ..., same = list(...), max = ...)`).
#' @noRd
xmu_dot_parse <- function(digraph) {
	if (length(digraph) > 1L) {
		digraph = paste(digraph, collapse = "\n")
	}
	# Strip line comments (# or //) outside quotes
	lines = strsplit(digraph, "\n", fixed = TRUE)[[1L]]
	cleanLines = character(length(lines))
	for (i in seq_along(lines)) {
		ln = lines[i]
		# Remove full-line # or // comments
		if (grepl("^\\s*(#|//)", ln, perl = TRUE)) {
			cleanLines[i] = ""
		} else {
			# Strip trailing // comments outside quotes
			cleanLines[i] = sub("(?<!:)//[^\"']*$", "", ln, perl = TRUE)
		}
	}
	txt = paste(cleanLines, collapse = "\n")

	# Extract graph body inside outermost { ... }
	openIdx = regexpr("\\{", txt)
	closePos = gregexpr("\\}", txt)[[1L]]
	closeIdx = closePos[length(closePos)]
	if (openIdx[1L] > 0L && closeIdx > openIdx[1L]) {
		body = substr(txt, openIdx[1L] + 1L, closeIdx - 1L)
	} else {
		body = txt
	}

	# Extract all { rank = ... ; ... } blocks first (handles inline placement after ;)
	ranks = list(min = character(0), same = list(), max = character(0))
	rankPat = "\\{\\s*rank\\s*=\\s*(min|same|max)\\s*;([^}]*)\\}"
	rankHits = gregexpr(rankPat, body, perl = TRUE)
	rankMatches = regmatches(body, rankHits)[[1L]]
	if (length(rankMatches) > 0L) {
		for (rmStr in rankMatches) {
			m = regexec(rankPat, rmStr, perl = TRUE)
			cap = regmatches(rmStr, m)[[1L]]
			if (length(cap) >= 3L) {
				rType = cap[2L]
				rBody = trimws(cap[3L])
				# Split on semicolons or whitespace, preserving quoted tokens
				rawTokens = regmatches(rBody, gregexpr('"[^"]+"|[^;\\s]+', rBody, perl = TRUE))[[1L]]
				cleanTokens = character(length(rawTokens))
				for (k in seq_along(rawTokens)) {
					cleanTokens[k] = gsub('^"|"$', "", rawTokens[k])
				}
				cleanTokens = cleanTokens[nzchar(cleanTokens)]
				if (rType == "min") {
					ranks$min = unique(c(ranks$min, cleanTokens))
				} else if (rType == "max") {
					ranks$max = unique(c(ranks$max, cleanTokens))
				} else if (rType == "same") {
					ranks$same[[length(ranks$same) + 1L]] = cleanTokens
				}
			}
		}
		body = gsub(rankPat, "", body, perl = TRUE)
	}

	# Split remaining statements on ';' outside quotes
	stmts = xmu_split_unquoted(body, delim = ";")

	graphTitle = "SEM Diagram"
	nodeIds    = character(0)
	nodeLabels = character(0)
	nodeShapes = character(0)

	edgeFrom     = character(0)
	edgeTo       = character(0)
	edgeLabel    = character(0)
	edgeDir      = character(0)
	edgeStyle    = character(0)
	edgeColor    = character(0)
	edgeHeadPort = character(0)
	edgeTailPort = character(0)

	addOrUpdateNode = function(id, label = NA_character_, shape = NA_character_) {
		idx = match(id, nodeIds)
		if (is.na(idx)) {
			nodeIds    <<- c(nodeIds, id)
			nodeLabels <<- c(nodeLabels, ifelse(is.na(label), id, label))
			nodeShapes <<- c(nodeShapes, ifelse(is.na(shape), "circle", shape))
		} else {
			if (!is.na(label)) {
				nodeLabels[idx] <<- label
			}
			if (!is.na(shape)) {
				nodeShapes[idx] <<- shape
			}
		}
	}

	for (st in stmts) {
		st = trimws(st)
		if (!nzchar(st)) {
			next
		}
		# Graph-level assignments like label="CP2fac" or splines="FALSE"
		if (grepl("^[A-Za-z_][A-Za-z0-9_]*\\s*=", st, perl = TRUE) && !grepl("->", st, fixed = TRUE)) {
			if (grepl("^label\\s*=", st, perl = TRUE)) {
				val = xmu_dot_get_attr(st, "label")
				if (!is.na(val) && nzchar(val)) {
					graphTitle = val
				}
			}
			next
		}
		# Skip default graph/node/edge attribute statements
		if (grepl("^(graph|node|edge)\\s*\\[", st, perl = TRUE)) {
			next
		}

		# Edge statement: from -> to [attrs]
		if (grepl("->", st, fixed = TRUE)) {
			m = regexec('^(.+?)->\\s*([^\\[]+?)(?:\\[(.*)\\])?$', st, perl = TRUE)
			cap = regmatches(st, m)[[1L]]
			if (length(cap) >= 3L) {
				fromRef = xmu_dot_clean_node_ref(cap[2L])
				toRef   = xmu_dot_clean_node_ref(cap[3L])
				attrStr = ifelse(length(cap) >= 4L, cap[4L], "")

				lbl   = xmu_dot_get_attr(attrStr, "label")
				dirV  = xmu_dot_get_attr(attrStr, "dir")
				styV  = xmu_dot_get_attr(attrStr, "style")
				colV  = xmu_dot_get_attr(attrStr, "color")
				hPort = xmu_dot_get_attr(attrStr, "headport")
				tPort = xmu_dot_get_attr(attrStr, "tailport")

				if (is.na(lbl))   { lbl = "" }
				if (is.na(dirV))  { dirV = "forward" }
				if (is.na(styV))  { styV = "solid" }
				if (is.na(hPort) && !is.na(toRef$port))   { hPort = toRef$port }
				if (is.na(tPort) && !is.na(fromRef$port)) { tPort = fromRef$port }

				addOrUpdateNode(fromRef$id)
				addOrUpdateNode(toRef$id)

				edgeFrom     = c(edgeFrom, fromRef$id)
				edgeTo       = c(edgeTo, toRef$id)
				edgeLabel    = c(edgeLabel, lbl)
				edgeDir      = c(edgeDir, tolower(dirV))
				edgeStyle    = c(edgeStyle, tolower(styV))
				edgeColor    = c(edgeColor, ifelse(is.na(colV) || !nzchar(trimws(colV)), NA_character_, tolower(trimws(colV))))
				edgeHeadPort = c(edgeHeadPort, ifelse(is.na(hPort), NA_character_, tolower(hPort)))
				edgeTailPort = c(edgeTailPort, ifelse(is.na(tPort), NA_character_, tolower(tPort)))
			}
			next
		}

		# Node declaration: id [shape = square ...]
		mNode = regexec('^("[^"]+"|[^\\s\\[]+)\\s*(?:\\[(.*)\\])?$', st, perl = TRUE)
		capN = regmatches(st, mNode)[[1L]]
		if (length(capN) >= 2L) {
			nRef = xmu_dot_clean_node_ref(capN[2L])
			attrStr = ifelse(length(capN) >= 3L, capN[3L], "")
			shV = xmu_dot_get_attr(attrStr, "shape")
			lbV = xmu_dot_get_attr(attrStr, "label")
			if (!is.na(shV)) {
				shV = tolower(shV)
				if (shV %in% c("box", "rect", "rectangle", "square")) {
					shV = "square"
				} else if (shV %in% c("triangle", "invtriangle")) {
					shV = "triangle"
				} else if (shV %in% c("plaintext", "plain", "none")) {
					shV = "plaintext"
				} else {
					shV = "circle"
				}
			}
			addOrUpdateNode(nRef$id, label = lbV, shape = shV)
		}
	}

	# Assign rankGroup to each node
	nNodes = length(nodeIds)
	rankGroup = rep(NA_character_, nNodes)
	sameAll = unique(unlist(ranks$same))
	for (i in seq_len(nNodes)) {
		nid = nodeIds[i]
		if (nid %in% ranks$min) {
			rankGroup[i] = "min"
		} else if (nid %in% ranks$max) {
			rankGroup[i] = "max"
		} else if (nid %in% sameAll) {
			rankGroup[i] = "same"
		}
	}

	nodesDf = data.frame(
		id        = nodeIds,
		label     = nodeLabels,
		shape     = nodeShapes,
		rankGroup = rankGroup,
		stringsAsFactors = FALSE
	)

	nEdges = length(edgeFrom)
	numVals = rep(NA_real_, nEdges)
	for (i in seq_len(nEdges)) {
		numVals[i] = xmu_graffle_parse_num(edgeLabel[i])
	}

	edgesDf = data.frame(
		from       = edgeFrom,
		to         = edgeTo,
		label      = edgeLabel,
		dir        = edgeDir,
		style      = edgeStyle,
		color      = edgeColor,
		headport   = edgeHeadPort,
		tailport   = edgeTailPort,
		isSelfLoop = (edgeFrom == edgeTo),
		isCov      = (edgeDir == "both" & edgeFrom != edgeTo),
		isUndir    = (edgeDir == "none" & edgeFrom != edgeTo),
		numVal     = numVals,
		stringsAsFactors = FALSE
	)

	return(list(
		title = graphTitle,
		nodes = nodesDf,
		edges = edgesDf,
		ranks = ranks
	))
}

#' Estimate rendered text width for sizing manifest rectangles or labels (internal)
#'
#' @param text Character scalar (may contain newlines).
#' @param sizePt Numeric font size in points.
#' @return List with `w` and `h` in points.
#' @noRd
xmu_graffle_text_size <- function(text, sizePt = 11.0) {
	if (is.null(text) || is.na(text) || !nzchar(text)) {
		return(list(w = 24.0, h = sizePt + 8.0))
	}
	lines = strsplit(as.character(text), "\n", fixed = TRUE)[[1L]]
	maxChars = 0L
	for (ln in lines) {
		nc = nchar(ln)
		if (nc > maxChars) {
			maxChars = nc
		}
	}
	w = max(26.0, maxChars * sizePt * 0.62 + 10.0)
	h = length(lines) * (sizePt * 1.25) + 7.0
	return(list(w = w, h = h))
}

#' Assign deterministic aligned tiered (x, y) layout for structured SEM/twin models (internal)
#'
#' Handles 2-, 3-, and 4-tier hierarchies (RAM/CFA, ACE, ACEv, IP, CP, DoC)
#' with aligned horizontal rows, centered factors, and arched A/C/E satellites.
#'
#' @param graph Parsed graph list from `xmu_dot_parse()`.
#' @return List with augmented `nodes` (`x, y, w, h, tier`), `canvasW`, `canvasH`, `strategy`.
#' @noRd
xmu_layout_tiered <- function(graph) {
	nodes = graph$nodes
	edges = graph$edges
	nNodes = nrow(nodes)
	if (nNodes == 0L) {
		return(list(nodes = nodes, canvasW = 600, canvasH = 400, strategy = "tiered"))
	}

	dirEdges = edges[!edges$isSelfLoop & !edges$isCov & !edges$isUndir, , drop = FALSE]

	# Classify nodes into semantic tiers:
	#   "top"      : rankGroup == "min" (e.g. a_cp*, ai/ci/ei, a1..ap, g)
	#   "factor"   : circle not in min/max that points to manifests or receives from min
	#   "manifest" : shape == "square"
	#   "bottom"   : rankGroup == "max" (e.g. as/cs/es specifics, c/e in ACE)
	#   "means"    : shape == "triangle" ("one")
	role = rep(NA_character_, nNodes)
	manifestIds = nodes$id[nodes$shape == "square"]
	minIds = nodes$id[!is.na(nodes$rankGroup) & nodes$rankGroup == "min"]
	maxIds = nodes$id[!is.na(nodes$rankGroup) & nodes$rankGroup == "max"]

	for (i in seq_len(nNodes)) {
		nid = nodes$id[i]
		if (nodes$shape[i] == "triangle") {
			role[i] = "means"
		} else if (nodes$shape[i] == "plaintext") {
			role[i] = "resid"
		} else if (nodes$shape[i] == "square") {
			role[i] = "manifest"
		} else if (nid %in% minIds) {
			role[i] = "top"
		} else if (nid %in% maxIds) {
			role[i] = "bottom"
		} else {
			# Unranked circle: check directed edges
			outTargets = dirEdges$to[dirEdges$from == nid]
			inSources  = dirEdges$from[dirEdges$to == nid]
			if (any(outTargets %in% manifestIds) || any(inSources %in% minIds)) {
				role[i] = "factor"
			} else if (any(inSources %in% manifestIds)) {
				role[i] = "bottom"
			} else {
				role[i] = "top"
			}
		}
	}

	hasTop    = any(role == "top")
	hasFactor = any(role == "factor")
	hasMan    = any(role == "manifest")
	hasBottom = any(role == "bottom")
	hasMeans  = any(role == "means")

	# Check if top/bottom nodes are single-target satellites (e.g. CP a_cp/c_cp/e_cp, CP/IP as/cs/es)
	topIds    = nodes$id[role == "top"]
	facIds    = nodes$id[role == "factor"]
	manIds    = nodes$id[role == "manifest"]
	botIds    = nodes$id[role == "bottom"]
	meansIds  = nodes$id[role == "means"]
	residIds  = nodes$id[role == "resid"]
	hasResid  = length(residIds) > 0L

	# Compute causal depth for manifests when manifest-to-manifest directed edges exist
	manDepth = rep(0L, length(manIds))
	manDirEdges = dirEdges[dirEdges$from %in% manIds & dirEdges$to %in% manIds, , drop = FALSE]
	if (length(manIds) > 1L && nrow(manDirEdges) > 0L) {
		nM = length(manIds)
		for (iter in seq_len(min(nM, 12L))) {
			changed = FALSE
			for (e in seq_len(nrow(manDirEdges))) {
				u = match(manDirEdges$from[e], manIds)
				v = match(manDirEdges$to[e], manIds)
				if (!is.na(u) && !is.na(v) && u != v && manDepth[v] <= manDepth[u]) {
					manDepth[v] = manDepth[u] + 1L
					changed = TRUE
				}
			}
			if (!changed) { break }
		}
		ordM = order(manDepth, seq_len(nM))
		manIds = manIds[ordM]
		manDepth = manDepth[ordM]
	}
	hasCausalManTiers = (length(manIds) > 1L && max(manDepth) > 0L)

	topSatParent = rep(NA_character_, length(topIds))
	if (hasTop && hasFactor) {
		for (k in seq_along(topIds)) {
			outs = unique(dirEdges$to[dirEdges$from == topIds[k]])
			if (length(outs) == 1L && outs[1L] %in% facIds) {
				topSatParent[k] = outs[1L]
			}
		}
	}
	isTopSatellite = (length(topIds) > 0L && all(!is.na(topSatParent)))

	botSatParent = rep(NA_character_, length(botIds))
	if (hasBottom && hasMan) {
		for (k in seq_along(botIds)) {
			outs = unique(dirEdges$to[dirEdges$from == botIds[k]])
			ins  = unique(dirEdges$from[dirEdges$to == botIds[k]])
			targets = unique(c(outs, ins))
			targets = targets[targets %in% manIds]
			if (length(targets) == 1L) {
				botSatParent[k] = targets[1L]
			}
		}
	}
	isBotSatellite = (length(botIds) > 0L && all(!is.na(botSatParent)))

	# Square manifest proportions (56x56) when labels fit; widen only for longer variable names
	manH = 56.0
	manW = 56.0
	for (mid in manIds) {
		est = xmu_graffle_text_size(nodes$label[match(mid, nodes$id)], sizePt = 12.5)
		if (est$w + 18.0 > manW) {
			manW = min(155.0, est$w + 18.0)
		}
	}
	colStep = max(manW + 64.0, ifelse(isBotSatellite, 165.0, ifelse(hasCausalManTiers, 170.0, 130.0)))

	# Determine row y-coordinates top-to-bottom with headroom for top arcs/self-loops
	hasTopLoops = any(edges$isSelfLoop & (edges$from %in% topIds | (!is.na(edges$headport) & edges$headport == "n")))
	hasTopCovs  = any((edges$isCov | edges$isUndir) & edges$from %in% topIds & edges$to %in% topIds)
	yCur = 64.0 + ifelse(hasTopLoops || hasTopCovs, 46.0, 0.0)

	yTop    = NA_real_
	yFactor = NA_real_
	yMan    = NA_real_
	yBottom = NA_real_

	if (hasTop) {
		yTop = yCur
		yCur = yCur + ifelse(isTopSatellite, 118.0, 165.0)
	}
	if (hasFactor) {
		yFactor = yCur
		yCur = yCur + 190.0
	}
	manRowStep = 145.0
	if (hasMan) {
		yMan = yCur
		nManRows = if (hasCausalManTiers) (max(manDepth) + 1L) else 1L
		yCur = yCur + (nManRows - 1L) * manRowStep + ifelse(isBotSatellite, 130.0, 155.0)
	}
	if (hasBottom) {
		yBottom = yCur
	}

	cx = rep(0.0, nNodes)
	cy = rep(0.0, nNodes)
	nw = rep(46.0, nNodes)
	nh = rep(46.0, nNodes)
	tierNum = rep(2L, nNodes)

	marginX = 95.0
	nMan = length(manIds)
	if (nMan > 0L) {
		if (hasCausalManTiers) {
			uniqueD = sort(unique(manDepth))
			maxRowN = max(as.integer(table(manDepth)))
			centerX = marginX + (maxRowN - 1L) * colStep / 2.0
			for (dIdx in seq_along(uniqueD)) {
				dVal = uniqueD[dIdx]
				rowM = manIds[manDepth == dVal]
				nR = length(rowM)
				xs = centerX + (seq_len(nR) - (nR + 1.0) / 2.0) * colStep
				# Offset single-node middle mediator horizontally if a skip edge connects across it
				if (nR == 1L && dIdx > 1L && dIdx < length(uniqueD)) {
					hasSkip = any(manDepth[match(manDirEdges$from, manIds)] < dVal & manDepth[match(manDirEdges$to, manIds)] > dVal)
					if (hasSkip) {
						xs[1L] = xs[1L] + colStep * 0.55
					}
				}
				for (k in seq_len(nR)) {
					idx = match(rowM[k], nodes$id)
					cx[idx] = xs[k]
					cy[idx] = yMan + (dIdx - 1L) * manRowStep
					nw[idx] = manW
					nh[idx] = manH
					tierNum[idx] = 2L + dIdx
				}
			}
			manIdxAll = match(manIds, nodes$id)
			xMinMan = min(cx[manIdxAll])
			xMaxMan = max(cx[manIdxAll])
		} else {
			for (k in seq_len(nMan)) {
				idx = match(manIds[k], nodes$id)
				cx[idx] = marginX + (k - 1L) * colStep
				cy[idx] = yMan
				nw[idx] = manW
				nh[idx] = manH
				tierNum[idx] = 3L
			}
			xMinMan = marginX
			xMaxMan = marginX + (nMan - 1L) * colStep
		}
	} else {
		xMinMan = marginX
		xMaxMan = marginX + max(1L, nNodes - 1L) * 140.0
	}

	# Place intermediate factor row
	nFac = length(facIds)
	if (nFac > 0L) {
		facDiam = 74.0
		# Compute loading centroid for each factor; if factors overlap closely, space cleanly across manifest span
		facXs = numeric(nFac)
		for (k in seq_len(nFac)) {
			fid = facIds[k]
			children = dirEdges$to[dirEdges$from == fid & dirEdges$to %in% manIds]
			if (length(children) > 0L) {
				childXs = cx[match(children, nodes$id)]
				facXs[k] = mean(childXs)
			} else {
				facXs[k] = (xMinMan + xMaxMan) / 2.0
			}
		}
		minFacGap = ifelse(isTopSatellite, 280.0, 150.0)
		if (nFac == 1L) {
			facXs[1L] = (xMinMan + xMaxMan) / 2.0
		} else if (max(facXs) - min(facXs) < (nFac - 1L) * minFacGap * 0.65) {
			# Common factors share all manifests (classic CP): align symmetrically!
			if (nFac == 2L && nMan == 5L) {
				facXs = c(cx[match(manIds[2L], nodes$id)], cx[match(manIds[4L], nodes$id)])
			} else if (nFac == 2L && nMan >= 3L) {
				midX = (xMinMan + xMaxMan) / 2.0
				halfSpan = max(minFacGap / 2.0, (xMaxMan - xMinMan) * 0.30)
				facXs = c(midX - halfSpan, midX + halfSpan)
			} else {
				spanW = max(xMaxMan - xMinMan, (nFac - 1L) * minFacGap)
				midX = (xMinMan + xMaxMan) / 2.0
				facXs = seq(midX - spanW / 2.0, midX + spanW / 2.0, length.out = nFac)
			}
		}
		for (k in seq_len(nFac)) {
			idx = match(facIds[k], nodes$id)
			cx[idx] = facXs[k]
			cy[idx] = yFactor
			nw[idx] = facDiam
			nh[idx] = facDiam
			tierNum[idx] = 2L
		}
	}

	# Place top tier
	if (hasTop) {
		if (isTopSatellite) {
			# Group satellites around each parent factor with subtle arch
			satDiam = 46.0
			for (fid in facIds) {
				sats = topIds[topSatParent == fid]
				nSat = length(sats)
				if (nSat == 0L) {
					next
				}
				pIdx = match(fid, nodes$id)
				px = cx[pIdx]
				satStep = ifelse(nSat <= 3L, 88.0, 68.0)
				xs = px + (seq_len(nSat) - (nSat + 1.0) / 2.0) * satStep
				for (j in seq_len(nSat)) {
					idx = match(sats[j], nodes$id)
					cx[idx] = xs[j]
					# Arch center satellite(s) slightly upward so rays fan cleanly
					distFromMid = abs(j - (nSat + 1.0) / 2.0)
					archLift = ifelse(nSat >= 3L && distFromMid < 0.6, 16.0, 0.0)
					cy[idx] = yTop - archLift
					nw[idx] = satDiam
					nh[idx] = satDiam
					tierNum[idx] = 1L
				}
			}
		} else {
			# Even horizontal distribution across manifest span (ACE, IP, RAM)
			nTop = length(topIds)
			topDiam = ifelse(nTop <= 3L, 60.0, 48.0)
			if (nTop == 1L) {
				topXs = (xMinMan + xMaxMan) / 2.0
			} else {
				spanW = max(xMaxMan - xMinMan, (nTop - 1L) * 110.0)
				midX = (xMinMan + xMaxMan) / 2.0
				topXs = seq(midX - spanW / 2.0, midX + spanW / 2.0, length.out = nTop)
			}
			for (k in seq_len(nTop)) {
				idx = match(topIds[k], nodes$id)
				cx[idx] = topXs[k]
				cy[idx] = yTop
				nw[idx] = topDiam
				nh[idx] = topDiam
				tierNum[idx] = 1L
			}
		}
	}

	# Place bottom tier
	if (hasBottom) {
		if (isBotSatellite) {
			satDiam = 40.0
			for (mid in manIds) {
				sats = botIds[botSatParent == mid]
				nSat = length(sats)
				if (nSat == 0L) {
					next
				}
				pIdx = match(mid, nodes$id)
				px = cx[pIdx]
				satStep = ifelse(nSat <= 3L, 48.0, 42.0)
				xs = px + (seq_len(nSat) - (nSat + 1.0) / 2.0) * satStep
				for (j in seq_len(nSat)) {
					idx = match(sats[j], nodes$id)
					cx[idx] = xs[j]
					distFromMid = abs(j - (nSat + 1.0) / 2.0)
					archDrop = ifelse(nSat >= 3L && distFromMid < 0.6, 18.0, 0.0)
					cy[idx] = yBottom + archDrop
					nw[idx] = satDiam
					nh[idx] = satDiam
					tierNum[idx] = 4L
				}
			}
		} else {
			nBot = length(botIds)
			botDiam = ifelse(nBot <= 4L, 50.0, 44.0)
			if (nBot == 1L) {
				botXs = (xMinMan + xMaxMan) / 2.0
			} else {
				spanW = max(xMaxMan - xMinMan, (nBot - 1L) * 95.0)
				midX = (xMinMan + xMaxMan) / 2.0
				botXs = seq(midX - spanW / 2.0, midX + spanW / 2.0, length.out = nBot)
			}
			for (k in seq_len(nBot)) {
				idx = match(botIds[k], nodes$id)
				cx[idx] = botXs[k]
				cy[idx] = yBottom
				nw[idx] = botDiam
				nh[idx] = botDiam
				tierNum[idx] = 4L
			}
		}
	}

	# Place means triangle ("one") centered above manifests for pure manifest path models,
	# or cleanly to top-right when latent tiers occupy the space above manifests
	if (hasMeans) {
		nMeans = length(meansIds)
		if (!hasTop && !hasFactor && hasMan) {
			midX = (xMinMan + xMaxMan) / 2.0
			for (k in seq_len(nMeans)) {
				idx = match(meansIds[k], nodes$id)
				cx[idx] = midX + (k - (nMeans + 1.0) / 2.0) * 70.0
				cy[idx] = yMan - 155.0
				nw[idx] = 52.0
				nh[idx] = 46.0
				tierNum[idx] = 1L
			}
		} else {
			for (k in seq_len(nMeans)) {
				idx = match(meansIds[k], nodes$id)
				cx[idx] = max(cx[!(role %in% c("means", "resid"))]) + 115.0 + (k - 1L) * 70.0
				cy[idx] = ifelse(!is.na(yFactor), yFactor, ifelse(!is.na(yTop), yTop, yMan - 120.0))
				nw[idx] = 52.0
				nh[idx] = 46.0
				tierNum[idx] = 2L
			}
		}
	}

	# Place resid = "line" plaintext stubs snugly below manifests or above top latents
	if (hasResid) {
		for (rid in residIds) {
			idx = match(rid, nodes$id)
			est = xmu_graffle_text_size(nodes$label[idx], sizePt = 10.5)
			nw[idx] = max(28.0, est$w)
			nh[idx] = max(20.0, est$h)
			outs = unique(dirEdges$to[dirEdges$from == rid])
			ins  = unique(dirEdges$from[dirEdges$to == rid])
			targets = unique(c(outs, ins))
			targets = targets[!(targets %in% residIds)]
			if (length(targets) >= 1L) {
				pIdx = match(targets[1L], nodes$id)
				pRole = role[pIdx]
				cx[idx] = cx[pIdx]
				parentHasDown = any(dirEdges$from == targets[1L] & cy[match(dirEdges$to, nodes$id)] > cy[pIdx] + 10.0)
				if (pRole == "top" || (pRole == "factor" && !hasTop)) {
					cy[idx] = cy[pIdx] - nh[pIdx] / 2.0 - 38.0 - nh[idx] / 2.0
					tierNum[idx] = 0L
				} else if (pRole == "manifest" && parentHasDown) {
					# Upper causal manifest: place residual stub on open West/East side so it clears downward arrows
					sameRowMask = (role == "manifest" & abs(cy - cy[pIdx]) < 25.0 & seq_len(nNodes) != pIdx)
					hasLeft  = any(sameRowMask & cx < cx[pIdx])
					hasRight = any(sameRowMask & cx > cx[pIdx])
					if (!hasLeft) {
						cx[idx] = cx[pIdx] - nw[pIdx] / 2.0 - 38.0 - nw[idx] / 2.0
						cy[idx] = cy[pIdx]
						tierNum[idx] = tierNum[pIdx]
					} else if (!hasRight) {
						cx[idx] = cx[pIdx] + nw[pIdx] / 2.0 + 38.0 + nw[idx] / 2.0
						cy[idx] = cy[pIdx]
						tierNum[idx] = tierNum[pIdx]
					} else {
						cy[idx] = cy[pIdx] + nh[pIdx] / 2.0 + 38.0 + nh[idx] / 2.0
						tierNum[idx] = tierNum[pIdx] + 1L
					}
				} else {
					cy[idx] = cy[pIdx] + nh[pIdx] / 2.0 + 38.0 + nh[idx] / 2.0
					tierNum[idx] = tierNum[pIdx] + 1L
				}
			} else {
				cx[idx] = marginX
				cy[idx] = ifelse(!is.na(yMan), yMan + 85.0, yCur)
				tierNum[idx] = 4L
			}
		}
	}

	# Shift all nodes so minimum left/top margin is clean
	minLeft = min(cx - nw / 2.0)
	if (minLeft < 55.0) {
		cx = cx + (55.0 - minLeft)
	}
	minTop = min(cy - nh / 2.0)
	reqTop = ifelse(hasTopLoops || hasTopCovs, 75.0, 38.0)
	if (minTop < reqTop) {
		cy = cy + (reqTop - minTop)
	}

	# Add footroom for bottom self-loops or bottom covariances/undirected arcs
	botLoopMask = edges$isSelfLoop & (edges$from %in% c(manIds, botIds) | (!is.na(edges$headport) & edges$headport == "s"))
	hasBotLoops = any(botLoopMask)
	maxBotLoops = if (hasBotLoops) max(as.integer(table(edges$from[botLoopMask]))) else 0L
	hasBotCovs  = any((edges$isCov | edges$isUndir) & (edges$from %in% c(manIds, botIds)) & (edges$to %in% c(manIds, botIds)))
	extraBot = ifelse(hasBotLoops || hasBotCovs, 95.0 + 38.0 * max(0L, maxBotLoops - 1L), 45.0)

	nodes$x    = cx
	nodes$y    = cy
	nodes$w    = nw
	nodes$h    = nh
	nodes$tier = tierNum

	canvasW = max(cx + nw / 2.0) + 60.0
	canvasH = max(cy + nh / 2.0) + extraBot

	return(list(
		nodes    = nodes,
		canvasW  = canvasW,
		canvasH  = canvasH,
		strategy = "tiered"
	))
}

#' Pure-R topological BFS layered fallback layout for arbitrary graphs (internal)
#'
#' Used when a graph is non-tiered and `DiagrammeRsvg` is unavailable.
#'
#' @param graph Parsed graph list from `xmu_dot_parse()`.
#' @return List with `nodes` (`x, y, w, h, tier`), `canvasW`, `canvasH`, `strategy`.
#' @noRd
xmu_layout_bfs <- function(graph) {
	nodes = graph$nodes
	edges = graph$edges
	nNodes = nrow(nodes)
	dirEdges = edges[!edges$isSelfLoop & !edges$isCov & !edges$isUndir, , drop = FALSE]

	layer = rep(1L, nNodes)
	# Relax longest path up to nNodes iterations (handles cycles safely via cap)
	for (iter in seq_len(min(nNodes, 12L))) {
		changed = FALSE
		for (e in seq_len(nrow(dirEdges))) {
			u = match(dirEdges$from[e], nodes$id)
			v = match(dirEdges$to[e], nodes$id)
			if (!is.na(u) && !is.na(v) && u != v) {
				if (layer[v] <= layer[u] && layer[u] < 8L) {
					layer[v] = layer[u] + 1L
					changed = TRUE
				}
			}
		}
		if (!changed) {
			break
		}
	}

	cx = numeric(nNodes)
	cy = numeric(nNodes)
	nw = ifelse(nodes$shape == "square", 110.0, 56.0)
	nh = ifelse(nodes$shape == "square", 48.0, 56.0)

	uniqueLayers = sort(unique(layer))
	rowStep = 165.0
	colStep = 155.0
	maxPerRow = 1L
	for (ly in uniqueLayers) {
		cnt = sum(layer == ly)
		if (cnt > maxPerRow) {
			maxPerRow = cnt
		}
	}
	centerX = 85.0 + (maxPerRow - 1L) * colStep / 2.0

	for (rIdx in seq_along(uniqueLayers)) {
		ly = uniqueLayers[rIdx]
		members = which(layer == ly)
		nMem = length(members)
		xs = centerX + (seq_len(nMem) - (nMem + 1.0) / 2.0) * colStep
		for (k in seq_len(nMem)) {
			cx[members[k]] = xs[k]
			cy[members[k]] = 85.0 + (rIdx - 1L) * rowStep
		}
	}

	nodes$x    = cx
	nodes$y    = cy
	nodes$w    = nw
	nodes$h    = nh
	nodes$tier = layer

	return(list(
		nodes    = nodes,
		canvasW  = max(cx + nw / 2.0) + 70.0,
		canvasH  = max(cy + nh / 2.0) + 95.0,
		strategy = "bfs"
	))
}

#' Extract node (x, y) centers from Graphviz SVG and snap onto clean rows (internal)
#'
#' Strategy B fallback for arbitrary RAM/LISREL models: delegates topology
#' placement to `DiagrammeRsvg::export_svg(DiagrammeR::grViz(...))`, snaps
#' near-equal `y` coordinates into exact horizontal rows, and discards all
#' Graphviz splines and floating text.
#'
#' @param graph Parsed graph list from `xmu_dot_parse()`.
#' @param digraph Raw DOT string.
#' @return List with `nodes` (`x, y, w, h, tier`), `canvasW`, `canvasH`, `strategy`.
#' @noRd
xmu_layout_from_dot <- function(graph, digraph) {
	if (!requireNamespace("DiagrammeRsvg", quietly = TRUE) ||
		!requireNamespace("DiagrammeR", quietly = TRUE)) {
		return(xmu_layout_bfs(graph))
	}

	svgText = tryCatch({
		tmpGv = tempfile(fileext = ".gv")
		on.exit(unlink(tmpGv), add = TRUE)
		cat(digraph, file = tmpGv)
		DiagrammeRsvg::export_svg(DiagrammeR::grViz(tmpGv))
	}, error = function(e) NULL)

	if (is.null(svgText) || !nzchar(svgText)) {
		return(xmu_layout_bfs(graph))
	}

	nodes = graph$nodes
	nNodes = nrow(nodes)
	rawX = rep(NA_real_, nNodes)
	rawY = rep(NA_real_, nNodes)

	# Parse <g ... class="node"> ... <title>ID</title> ... <ellipse cx="..." cy="..."> or <polygon points="...">
	gBlocks = strsplit(svgText, '<g ', fixed = TRUE)[[1L]]
	for (blk in gBlocks) {
		if (!grepl('class="node"', blk, fixed = TRUE)) {
			next
		}
		mTitle = regexec("<title>([^<]+)</title>", blk, perl = TRUE)
		hitT = regmatches(blk, mTitle)[[1L]]
		if (length(hitT) < 2L) {
			next
		}
		nid = hitT[2L]
		idx = match(nid, nodes$id)
		if (is.na(idx)) {
			next
		}
		# Try ellipse first
		mEll = regexec('<ellipse[^>]*cx="([^"]+)"[^>]*cy="([^"]+)"', blk, perl = TRUE)
		hitE = regmatches(blk, mEll)[[1L]]
		if (length(hitE) >= 3L) {
			rawX[idx] = as.numeric(hitE[2L])
			rawY[idx] = as.numeric(hitE[3L])
			next
		}
		# Try polygon points
		mPoly = regexec('<polygon[^>]*points="([^"]+)"', blk, perl = TRUE)
		hitP = regmatches(blk, mPoly)[[1L]]
		if (length(hitP) >= 2L) {
			pairs = strsplit(trimws(hitP[2L]), "\\s+", perl = TRUE)[[1L]]
			pxs = numeric(0)
			pys = numeric(0)
			for (pr in pairs) {
				xy = strsplit(pr, ",", fixed = TRUE)[[1L]]
				if (length(xy) == 2L) {
					pxs = c(pxs, as.numeric(xy[1L]))
					pys = c(pys, as.numeric(xy[2L]))
				}
			}
			if (length(pxs) > 0L) {
				rawX[idx] = mean(range(pxs))
				rawY[idx] = mean(range(pys))
			}
		}
	}

	if (any(is.na(rawX)) || any(is.na(rawY))) {
		return(xmu_layout_bfs(graph))
	}

	# Normalize coordinates into positive OmniGraffle point space
	rawX = rawX - min(rawX)
	rawY = rawY - min(rawY)

	# Snap near-equal y coordinates into crisp horizontal rows
	ordY = order(rawY)
	rowCluster = integer(nNodes)
	curRow = 1L
	rowCluster[ordY[1L]] = curRow
	yTol = max(22.0, (max(rawY) - min(rawY)) * 0.08)
	if (nNodes > 1L) {
		for (k in 2:nNodes) {
			if (rawY[ordY[k]] - rawY[ordY[k - 1L]] > yTol) {
				curRow = curRow + 1L
			}
			rowCluster[ordY[k]] = curRow
		}
	}

	rowStep = 165.0
	colStep = 155.0
	cx = numeric(nNodes)
	cy = 85.0 + (rowCluster - 1L) * rowStep
	nw = ifelse(nodes$shape == "square", 110.0, ifelse(nodes$shape == "triangle", 52.0, 58.0))
	nh = ifelse(nodes$shape == "square", 48.0, ifelse(nodes$shape == "triangle", 46.0, 58.0))

	# Scale x cleanly and enforce non-overlapping spacing within each snapped row
	spanRawX = max(rawX) - min(rawX)
	if (spanRawX > 1e-6) {
		maxRowCount = max(table(rowCluster))
		targetSpan = max(spanRawX * 1.15, (maxRowCount - 1L) * colStep)
		cx = 90.0 + (rawX / spanRawX) * targetSpan
	} else {
		cx = rep(200.0, nNodes)
	}

	for (r in sort(unique(rowCluster))) {
		members = which(rowCluster == r)
		if (length(members) > 1L) {
			members = members[order(cx[members])]
			for (k in 2:length(members)) {
				prevIdx = members[k - 1L]
				curIdx  = members[k]
				minGap = (nw[prevIdx] + nw[curIdx]) / 2.0 + 36.0
				if (cx[curIdx] - cx[prevIdx] < minGap) {
					cx[curIdx] = cx[prevIdx] + minGap
				}
			}
		}
	}

	nodes$x    = cx
	nodes$y    = cy
	nodes$w    = nw
	nodes$h    = nh
	nodes$tier = rowCluster

	return(list(
		nodes    = nodes,
		canvasW  = max(cx + nw / 2.0) + 75.0,
		canvasH  = max(cy + nh / 2.0) + 95.0,
		strategy = "graphviz_oracle"
	))
}

#' Dispatch between deterministic tiered layout and Graphviz-oracle fallback (internal)
#'
#' @param graph Parsed graph list from `xmu_dot_parse()`.
#' @param model Optional `OpenMx` model (used as hint if available).
#' @param digraph Raw DOT string (used only by Strategy B fallback).
#' @return Layout list with `nodes`, `canvasW`, `canvasH`, `strategy`.
#' @noRd
xmu_graph_layout <- function(graph, model = NULL, digraph = NULL) {
	nodes = graph$nodes
	edges = graph$edges
	dirEdges = edges[!edges$isSelfLoop & !edges$isCov & !edges$isUndir, , drop = FALSE]

	# Decide whether Strategy A (tiered) applies cleanly:
	# - Known twin/factor model classes always use tiered layout
	# - Or any graph with manifests and at most 2 latent-to-latent chain depth
	isTwinClass = !is.null(model) && any(inherits(model, c(
		"MxModelCP", "MxModelIP", "MxModelACE", "MxModelACEv",
		"MxModelACEcov", "MxModelDoC", "MxModelSimplex"
	)))

	useTiered = isTwinClass
	if (!useTiered && nrow(nodes) > 0L) {
		# Check longest directed chain among non-manifest, non-ranked nodes
		unrankedCircles = nodes$id[nodes$shape == "circle" & is.na(nodes$rankGroup)]
		internalEdges = dirEdges[dirEdges$from %in% unrankedCircles & dirEdges$to %in% unrankedCircles, , drop = FALSE]
		if (nrow(internalEdges) == 0L) {
			useTiered = TRUE
		}
	}

	if (useTiered) {
		return(xmu_layout_tiered(graph))
	}
	return(xmu_layout_from_dot(graph, digraph))
}

#' Compute intersection of a ray from circle center (cx, cy) to (tx, ty) (internal)
#'
#' @param cx Circle center x.
#' @param cy Circle center y.
#' @param r Circle radius.
#' @param tx Target x.
#' @param ty Target y.
#' @return Numeric length-2 vector `c(x, y)`.
#' @noRd
xmu_circle_edge_pt <- function(cx, cy, r, tx, ty) {
	dx = tx - cx
	dy = ty - cy
	d = sqrt(dx * dx + dy * dy)
	if (d < 1e-9) {
		return(c(cx, cy))
	}
	return(c(cx + r * dx / d, cy + r * dy / d))
}

#' Compute intersection of a ray from rectangle center (cx, cy) to (tx, ty) (internal)
#'
#' @param cx Rectangle center x.
#' @param cy Rectangle center y.
#' @param w Rectangle width.
#' @param h Rectangle height.
#' @param tx Target x.
#' @param ty Target y.
#' @return Numeric length-2 vector `c(x, y)`.
#' @noRd
xmu_rect_edge_pt <- function(cx, cy, w, h, tx, ty) {
	dx = tx - cx
	dy = ty - cy
	if (abs(dx) < 1e-9 && abs(dy) < 1e-9) {
		return(c(cx, cy))
	}
	sx = if (abs(dx) > 1e-9) (w / 2.0) / abs(dx) else Inf
	sy = if (abs(dy) > 1e-9) (h / 2.0) / abs(dy) else Inf
	s = min(sx, sy)
	return(c(cx + s * dx, cy + s * dy))
}

#' Check whether two axis-aligned boxes overlap with padding (internal)
#'
#' @param b1 Numeric vector `c(x, y, w, h)`.
#' @param b2 Numeric vector `c(x, y, w, h)`.
#' @param pad Padding in points.
#' @return Logical scalar.
#' @noRd
xmu_boxes_overlap <- function(b1, b2, pad = 4.0) {
	return(!(
		b1[1L] + b1[3L] + pad <= b2[1L] ||
		b2[1L] + b2[3L] + pad <= b1[1L] ||
		b1[2L] + b1[4L] + pad <= b2[2L] ||
		b2[2L] + b2[4L] + pad <= b1[2L]
	))
}

#' Minimum Euclidean distance from point (px, py) to segment (x1, y1)-(x2, y2) (internal)
#'
#' @param px Point x.
#' @param py Point y.
#' @param x1 Segment start x.
#' @param y1 Segment start y.
#' @param x2 Segment end x.
#' @param y2 Segment end y.
#' @return Numeric distance in points.
#' @noRd
xmu_pt_to_seg_dist <- function(px, py, x1, y1, x2, y2) {
	vx = x2 - x1
	vy = y2 - y1
	wx = px - x1
	wy = py - y1
	c1 = wx * vx + wy * vy
	if (c1 <= 0.0) {
		return(sqrt((px - x1)^2 + (py - y1)^2))
	}
	c2 = vx * vx + vy * vy
	if (c2 <= c1) {
		return(sqrt((px - x2)^2 + (py - y2)^2))
	}
	t = c1 / c2
	return(sqrt((px - (x1 + t * vx))^2 + (py - (y1 + t * vy))^2))
}

#' Compute edge geometry (anchors, covariance arcs, self-loops) and collision-free label positions (internal)
#'
#' @param nodes Node `data.frame` with `x, y, w, h, tier, shape`.
#' @param edges Edge `data.frame` from `xmu_dot_parse()`.
#' @param strip_zero Logical; whether to apply APA stripped leading zeros.
#' @return Augmented `edges` list with exact endpoints, curve midpoints, magnets,
#'   display labels, and optimized `labelPos` in `[0.20, 0.80]`.
#' @noRd
xmu_place_edges_and_labels <- function(nodes, edges, strip_zero = TRUE) {
	nEdges = nrow(edges)
	if (nEdges == 0L) {
		return(list(edges = edges, pointsList = list(), labelBoxes = list(), collisions = 0L))
	}

	dispLabel  = character(nEdges)
	headMagnet = rep(NA_integer_, nEdges)
	tailMagnet = rep(NA_integer_, nEdges)
	lineType   = rep(0L, nEdges) # 0 = straight, 1 = curved
	labelPos   = rep(0.5, nEdges)
	pointsList = vector("list", nEdges)

	minTier = min(nodes$tier)
	maxTier = max(nodes$tier)

	# Track self-loops per node and per (node, side), plus parallel curved arcs per node pair
	nodeLoopCount = list()
	selfLoopCount = list()
	pairArcCount  = list()
	hasUndirCol   = "isUndir" %in% names(edges)

	getSideCount = function(nid, side) {
		val = selfLoopCount[[paste0(nid, "_", side)]]
		if (is.null(val)) 0L else val
	}

	# Check whether a cardinal side ("e", "w", "n", "s") is clear for a self-loop
	isSideOpen = function(tIdx, side, allowCovShare = FALSE) {
		tn = nodes[tIdx, ]
		if (getSideCount(tn$id, side) > 0L) {
			return(FALSE)
		}
		if (side == "e" || side == "w") {
			for (k in seq_len(nrow(nodes))) {
				if (k == tIdx) { next }
				if (abs(nodes$y[k] - tn$y) < max(tn$h, nodes$h[k]) * 0.8) {
					if (side == "e" && nodes$x[k] > tn$x) { return(FALSE) }
					if (side == "w" && nodes$x[k] < tn$x) { return(FALSE) }
				}
			}
			return(TRUE)
		}
		# North or South: verify no non-self-loop edge enters that side
		for (e in seq_len(nEdges)) {
			if (edges$isSelfLoop[e]) { next }
			uIdx = match(edges$from[e], nodes$id)
			vIdx = match(edges$to[e], nodes$id)
			if (is.na(uIdx) || is.na(vIdx)) { next }
			eUndir = hasUndirCol && isTRUE(edges$isUndir[e])
			if (uIdx == tIdx || vIdx == tIdx) {
				otherIdx = ifelse(uIdx == tIdx, vIdx, uIdx)
				onode = nodes[otherIdx, ]
				if (side == "n" && onode$y < tn$y - 10.0) { return(FALSE) }
				if (side == "s" && onode$y > tn$y + 10.0) { return(FALSE) }
				if (!allowCovShare && abs(onode$y - tn$y) < 25.0) {
					if (side == "s" && (edges$isCov[e] || eUndir) && !(tn$tier == minTier && tn$shape != "square")) {
						return(FALSE)
					}
				}
			}
		}
		return(TRUE)
	}

	# Build 5-point rounded bulb/teardrop self-loop waypoints along a cardinal side
	buildLoopGeom = function(tn, side, loopSlot) {
		isHoriz   = side %in% c("e", "w")
		baseDepth = ifelse(isHoriz, 46.0, 40.0)
		loopDepth = baseDepth + 38.0 * (loopSlot - 1L)
		bellyW    = 24.0 + 12.0 * (loopSlot - 1L)
		if (side == "s") {
			anchor = c(tn$x, tn$y + tn$h / 2.0)
			u = c(0.0, 1.0); p = c(-1.0, 0.0); mag = 1L
		} else if (side == "n") {
			anchor = c(tn$x, tn$y - tn$h / 2.0)
			u = c(0.0, -1.0); p = c(1.0, 0.0); mag = 2L
		} else if (side == "e") {
			anchor = c(tn$x + tn$w / 2.0, tn$y)
			u = c(1.0, 0.0); p = c(0.0, 1.0); mag = 3L
		} else {
			anchor = c(tn$x - tn$w / 2.0, tn$y)
			u = c(-1.0, 0.0); p = c(0.0, -1.0); mag = 4L
		}
		p1 = anchor
		p2 = anchor + 0.62 * loopDepth * u + bellyW * p
		p3 = anchor + loopDepth * u
		p4 = anchor + 0.62 * loopDepth * u - bellyW * p
		p5 = anchor
		return(list(pts = list(p1, p2, p3, p4, p5), mag = mag))
	}

	# Pass 1a: place all self-loops first so covariance arcs know exact per-side loop counts
	for (i in seq_len(nEdges)) {
		dispLabel[i] = xmu_graffle_format_label(edges$label[i], strip_zero = strip_zero)
		if (!edges$isSelfLoop[i]) { next }
		tIdx = match(edges$from[i], nodes$id)
		tn = nodes[tIdx, ]
		lineType[i] = 1L

		# Primary loop side from explicit headport or tier position
		hp = if (!is.na(edges$headport[i])) tolower(edges$headport[i]) else NA_character_
		if (!is.na(hp) && hp %in% c("n", "s", "e", "w")) {
			primarySide = hp
		} else {
			primarySide = ifelse(tn$tier == minTier && tn$shape == "circle", "n", "s")
		}

		nIdx = if (is.null(nodeLoopCount[[tn$id]])) 1L else nodeLoopCount[[tn$id]] + 1L
		nodeLoopCount[[tn$id]] = nIdx

		if (nIdx == 1L && isSideOpen(tIdx, primarySide, allowCovShare = TRUE)) {
			side = primarySide
		} else {
			# Rotate self-loop 90 degrees away when primary side is occupied (by another loop or vertical edge)
			cands = if (primarySide %in% c("s", "n")) {
				c("e", "w", ifelse(primarySide == "s", "n", "s"))
			} else {
				c("s", "n", ifelse(primarySide == "e", "w", "e"))
			}
			side = primarySide
			for (cand in cands) {
				if (isSideOpen(tIdx, cand, allowCovShare = (nIdx == 1L))) {
					side = cand
					break
				}
			}
		}

		loopKey = paste0(tn$id, "_", side)
		loopSlot = getSideCount(tn$id, side) + 1L
		selfLoopCount[[loopKey]] = loopSlot

		lg = buildLoopGeom(tn, side, loopSlot)
		if (tn$shape == "square" || tn$shape == "circle") {
			tailMagnet[i] = lg$mag
			headMagnet[i] = lg$mag
		}
		pointsList[[i]] = lg$pts
		labelPos[i] = 0.5
	}

	# Pass 1b: compute anchor points and curve waypoints for non-self-loop edges
	for (i in seq_len(nEdges)) {
		if (edges$isSelfLoop[i]) { next }
		tIdx = match(edges$from[i], nodes$id)
		hIdx = match(edges$to[i], nodes$id)
		tn = nodes[tIdx, ]
		hn = nodes[hIdx, ]
		isUndirEdge = hasUndirCol && isTRUE(edges$isUndir[i])

		if (edges$isCov[i] || isUndirEdge) {
			lineType[i] = 1L
			pairKey = paste(sort(c(tn$id, hn$id)), collapse = "::")
			arcSlot = if (is.null(pairArcCount[[pairKey]])) 1L else pairArcCount[[pairKey]] + 1L
			pairArcCount[[pairKey]] = arcSlot

			sameRow = abs(tn$y - hn$y) < 25.0
			if (sameRow) {
				# Check if two adjacent same-row manifests have downward causal edges below them
				xLo = min(tn$x, hn$x)
				xHi = max(tn$x, hn$x)
				hasBetween = any(abs(nodes$y - tn$y) < 25.0 & nodes$x > xLo + 1.0 & nodes$x < xHi - 1.0)
				pairHasDown = any(!edges$isSelfLoop & !edges$isCov & !(hasUndirCol & edges$isUndir) &
					(edges$from %in% c(tn$id, hn$id)) & nodes$y[match(edges$to, nodes$id)] > tn$y + 10.0)
				if (!hasBetween && pairHasDown && tn$shape == "square" && hn$shape == "square") {
					# Connect directly across open corridor with gentle bow (no hardcoded magnets so drag/rotate re-routes cleanly)
					if (tn$x < hn$x) {
						p1 = c(tn$x + tn$w / 2.0, tn$y)
						p2 = c(hn$x - hn$w / 2.0, hn$y)
					} else {
						p1 = c(tn$x - tn$w / 2.0, tn$y)
						p2 = c(hn$x + hn$w / 2.0, hn$y)
					}
					bowDir = ifelse(arcSlot %% 2L == 1L, -1.0, 1.0)
					bowAmp = 22.0 + 24.0 * floor((arcSlot - 1L) / 2.0)
					midPt = c((p1[1L] + p2[1L]) / 2.0, (p1[2L] + p2[2L]) / 2.0 + bowDir * bowAmp)
					pointsList[[i]] = list(p1, midPt, p2)
					labelPos[i] = 0.5
					next
				}
				# Top row arches up; bottom/manifest rows arch down
				goUp = (tn$tier == minTier && tn$shape != "square")
				span = abs(hn$x - tn$x)
				arcH = 32.0 + 0.14 * span + 38.0 * (arcSlot - 1L)
				if (goUp) {
					y1 = tn$y - tn$h / 2.0
					y2 = hn$y - hn$h / 2.0
					endLoops = max(getSideCount(tn$id, "n"), getSideCount(hn$id, "n"))
					extraClear = ifelse(endLoops == 0L, 0.0, 34.0 + 38.0 * (endLoops - 1L))
					yApex = min(y1, y2) - arcH - extraClear
					topStubMask = nodes$shape == "plaintext" & nodes$y < min(tn$y, hn$y) & (nodes$id %in% c(edges$from[edges$to %in% c(tn$id, hn$id)], edges$to[edges$from %in% c(tn$id, hn$id)]))
					if (any(topStubMask)) {
						minStubTop = min(nodes$y[topStubMask] - nodes$h[topStubMask] / 2.0)
						yApex = min(yApex, minStubTop - 32.0 - 38.0 * (arcSlot - 1L))
					}
					if (tn$shape == "square" || tn$shape == "circle") { tailMagnet[i] = 2L }
					if (hn$shape == "square" || hn$shape == "circle") { headMagnet[i] = 2L }
				} else {
					y1 = tn$y + tn$h / 2.0
					y2 = hn$y + hn$h / 2.0
					# Clear below only South-facing self-loops or plaintext residual stubs on manifest rows
					endLoops = max(getSideCount(tn$id, "s"), getSideCount(hn$id, "s"))
					extraClear = ifelse(endLoops == 0L, 0.0, 34.0 + 38.0 * (endLoops - 1L))
					yApex = max(y1, y2) + arcH + extraClear
					botStubMask = nodes$shape == "plaintext" & nodes$y > max(tn$y, hn$y) & (nodes$id %in% c(edges$from[edges$to %in% c(tn$id, hn$id)], edges$to[edges$from %in% c(tn$id, hn$id)]))
					if (any(botStubMask)) {
						maxStubBot = max(nodes$y[botStubMask] + nodes$h[botStubMask] / 2.0)
						yApex = max(yApex, maxStubBot + 32.0 + 38.0 * (arcSlot - 1L))
					}
					if (tn$shape == "square" || tn$shape == "circle") { tailMagnet[i] = 1L }
					if (hn$shape == "square" || hn$shape == "circle") { headMagnet[i] = 1L }
				}
				pointsList[[i]] = list(
					c(tn$x, y1),
					c((tn$x + hn$x) / 2.0, yApex),
					c(hn$x, y2)
				)
			} else {
				# Cross-row covariance or undirected selection path: perpendicular bow
				p1 = c(tn$x, tn$y)
				p2 = c(hn$x, hn$y)
				if (tn$shape == "circle") {
					p1 = xmu_circle_edge_pt(tn$x, tn$y, tn$w / 2.0, hn$x, hn$y)
				}
				if (hn$shape == "circle") {
					p2 = xmu_circle_edge_pt(hn$x, hn$y, hn$w / 2.0, tn$x, tn$y)
				}
				dx = p2[1L] - p1[1L]
				dy = p2[2L] - p1[2L]
				len = max(1.0, sqrt(dx * dx + dy * dy))
				nx = -dy / len
				ny =  dx / len
				bowSign = ifelse(arcSlot %% 2L == 1L, 1.0, -1.0)
				bowAmp  = 26.0 + 24.0 * floor((arcSlot - 1L) / 2.0)
				mid = c((p1[1L] + p2[1L]) / 2.0 + bowSign * bowAmp * nx, (p1[2L] + p2[2L]) / 2.0 + bowSign * bowAmp * ny)
				pointsList[[i]] = list(p1, mid, p2)
			}
			labelPos[i] = 0.5
			next
		}

		# Straight directed path (single-headed SEM arrows are always straight lines)
		# Leave headMagnet/tailMagnet NA so OmniGraffle slides endpoints smoothly on drag/rotate
		lineType[i] = 0L
		if (tn$shape == "circle") {
			tp = xmu_circle_edge_pt(tn$x, tn$y, tn$w / 2.0, hn$x, hn$y)
			tx = tp[1L]
			ty = tp[2L]
		} else if (tn$shape == "square" || tn$shape == "plaintext") {
			tp = xmu_rect_edge_pt(tn$x, tn$y, tn$w, tn$h, hn$x, hn$y)
			tx = tp[1L]
			ty = tp[2L]
		} else {
			tx = tn$x
			ty = tn$y + tn$h / 2.0
		}

		if (hn$shape == "circle") {
			hp = xmu_circle_edge_pt(hn$x, hn$y, hn$w / 2.0, tx, ty)
			hx = hp[1L]
			hy = hp[2L]
		} else if (hn$shape == "square" || hn$shape == "plaintext") {
			hp = xmu_rect_edge_pt(hn$x, hn$y, hn$w, hn$h, tx, ty)
			hx = hp[1L]
			hy = hp[2L]
		} else {
			hx = hn$x
			hy = hn$y - hn$h / 2.0
		}

		pointsList[[i]] = list(c(tx, ty), c(hx, hy))
	}

	# Pass 2: 1D clearance optimization for straight-edge label positions
	nodeBoxes = vector("list", nrow(nodes))
	for (k in seq_len(nrow(nodes))) {
		nodeBoxes[[k]] = c(nodes$x[k] - nodes$w[k] / 2.0, nodes$y[k] - nodes$h[k] / 2.0, nodes$w[k], nodes$h[k])
	}

	placedBoxes = list()
	labelBoxes  = vector("list", nEdges)
	straightIdx = which(lineType == 0L)

	# Record curved edge label boxes first (at apex Position = 0.5)
	for (i in seq_len(nEdges)) {
		if (lineType[i] == 1L && nzchar(dispLabel[i])) {
			pts = pointsList[[i]]
			apex = pts[[ceiling(length(pts) / 2.0)]]
			sz = xmu_graffle_text_size(dispLabel[i], sizePt = 10.5)
			bx = c(apex[1L] - sz$w / 2.0, apex[2L] - sz$h / 2.0, sz$w, sz$h)
			placedBoxes[[length(placedBoxes) + 1L]] = bx
			labelBoxes[[i]] = bx
		}
	}

	# Sort straight edges longest-first so long cross-loadings pick cleanest slots first
	if (length(straightIdx) > 0L) {
		segLens = numeric(length(straightIdx))
		for (k in seq_along(straightIdx)) {
			pts = pointsList[[straightIdx[k]]]
			segLens[k] = sqrt((pts[[2L]][1L] - pts[[1L]][1L])^2 + (pts[[2L]][2L] - pts[[1L]][2L])^2)
		}
		straightOrd = straightIdx[order(segLens, decreasing = TRUE)]
		candGrid = seq(0.22, 0.78, by = 0.02)

		for (ei in straightOrd) {
			if (!nzchar(dispLabel[ei])) {
				next
			}
			pts = pointsList[[ei]]
			p1 = pts[[1L]]
			p2 = pts[[2L]]
			sz = xmu_graffle_text_size(dispLabel[ei], sizePt = 11.0)

			bestScore = -1e9
			bestP = 0.48
			bestBox = NULL

			for (p in candGrid) {
				lx = p1[1L] + p * (p2[1L] - p1[1L])
				ly = p1[2L] + p * (p2[2L] - p1[2L])
				candBox = c(lx - sz$w / 2.0, ly - sz$h / 2.0, sz$w, sz$h)

				# Count overlaps (prefer 0 strictly)
				pen = 0.0
				for (pb in placedBoxes) {
					if (xmu_boxes_overlap(candBox, pb, pad = 4.0)) {
						pen = pen + 1000.0
					}
				}
				for (nb in nodeBoxes) {
					if (xmu_boxes_overlap(candBox, nb, pad = 2.0)) {
						pen = pen + 500.0
					}
				}

				# Clearance to all other straight segments
				minSegDist = 200.0
				for (oj in straightIdx) {
					if (oj == ei) {
						next
					}
					opts = pointsList[[oj]]
					d = xmu_pt_to_seg_dist(lx, ly, opts[[1L]][1L], opts[[1L]][2L], opts[[2L]][1L], opts[[2L]][2L])
					if (d < minSegDist) {
						minSegDist = d
					}
				}

				score = minSegDist - 14.0 * abs(p - 0.46) - pen
				if (score > bestScore) {
					bestScore = score
					bestP = p
					bestBox = candBox
				}
			}

			labelPos[ei] = bestP
			labelBoxes[[ei]] = bestBox
			placedBoxes[[length(placedBoxes) + 1L]] = bestBox
		}
	}

	# Count any remaining label-label collisions for diagnostics/tests
	nCol = 0L
	validBoxes = list()
	for (i in seq_len(nEdges)) {
		if (!is.null(labelBoxes[[i]])) {
			validBoxes[[length(validBoxes) + 1L]] = labelBoxes[[i]]
		}
	}
	if (length(validBoxes) >= 2L) {
		for (i in seq_len(length(validBoxes) - 1L)) {
			for (j in (i + 1L):length(validBoxes)) {
				if (xmu_boxes_overlap(validBoxes[[i]], validBoxes[[j]], pad = 1.0)) {
					nCol = nCol + 1L
				}
			}
		}
	}

	edges$dispLabel  = dispLabel
	edges$headMagnet = headMagnet
	edges$tailMagnet = tailMagnet
	edges$lineType   = lineType
	edges$labelPos   = labelPos

	return(list(
		edges      = edges,
		pointsList = pointsList,
		labelBoxes = labelBoxes,
		collisions = nCol
	))
}

#' Split standard umx latent/ACE node names into base + subscript for RTF (internal)
#'
#' Preserves manifest names verbatim (`shape == "square"`). Formats standard ACE
#' and common-factor circle names like `a_cp1`, `as1`, `common1`, `a1`.
#'
#' @param label Node label string.
#' @param shape Node shape (`"circle"`, `"square"`, `"triangle"`).
#' @param subscripts Logical; whether to apply subscript splitting.
#' @return List with `base` and `sub` (`NULL` if no subscript).
#' @noRd
xmu_graffle_split_sub <- function(label, shape = "circle", subscripts = TRUE) {
	if (!isTRUE(subscripts) || shape != "circle") {
		return(list(base = label, sub = NULL))
	}
	# a_cp1 -> A_c1, c_cp2 -> C_c2, e_cp1 -> E_c1
	mCp = regexec("^([aceACE])_cp([0-9]+)$", label, perl = TRUE)
	hitCp = regmatches(label, mCp)[[1L]]
	if (length(hitCp) >= 3L) {
		return(list(base = toupper(hitCp[2L]), sub = paste0("c", hitCp[3L])))
	}
	# as1, cs2, es3 -> a_s1, c_s2, e_s3
	mSp = regexec("^([aceACE])s([0-9]+)$", label, perl = TRUE)
	hitSp = regmatches(label, mSp)[[1L]]
	if (length(hitSp) >= 3L) {
		return(list(base = tolower(hitSp[2L]), sub = paste0("s", hitSp[3L])))
	}
	# common1 -> common_1, a1 -> a_1, ai1 -> a_i1
	mGen = regexec("^([A-Za-z]+?)([0-9]+)$", label, perl = TRUE)
	hitGen = regmatches(label, mGen)[[1L]]
	if (length(hitGen) >= 3L && nchar(hitGen[2L]) <= 8L) {
		return(list(base = hitGen[2L], sub = hitGen[3L]))
	}
	return(list(base = label, sub = NULL))
}

#' Build a Cocoa RTF string compatible with OmniGraffle 7 (internal)
#'
#' @param text Main text (may contain `\n`).
#' @param sizePt Font size in points.
#' @param bold Logical; whether bold.
#' @param sub Optional subscript string (`NULL` for none).
#' @param font Font family name (default `"HelveticaNeue"`).
#' @param gray Grayscale level in `[0, 1]` (`0` = black, `0.45` = muted gray).
#' @param rgb Optional length-3 sRGB numeric vector in `[0, 1]` (overrides `gray`).
#' @return RTF character scalar.
#' @noRd
xmu_graffle_rtf <- function(text, sizePt = 12.0, bold = FALSE, sub = NULL, font = "HelveticaNeue", gray = 0.0, rgb = NULL) {
	escapeRtf = function(s) {
		s = gsub("\\\\", "\\\\\\\\", s)
		s = gsub("\\{", "\\\\{", s)
		s = gsub("\\}", "\\\\}", s)
		s = gsub("\n", "\\\\\n", s, fixed = TRUE)
		return(s)
	}

	fs = as.integer(round(sizePt * 2.0))
	btag = ifelse(isTRUE(bold), "\\b", "")

	if (!is.null(rgb) && length(rgb) == 3L && all(is.finite(rgb))) {
		r255 = as.integer(round(rgb[1L] * 255.0))
		g255 = as.integer(round(rgb[2L] * 255.0))
		b255 = as.integer(round(rgb[3L] * 255.0))
		r100 = as.integer(round(rgb[1L] * 100000.0))
		g100 = as.integer(round(rgb[2L] * 100000.0))
		b100 = as.integer(round(rgb[3L] * 100000.0))
		colortbl = paste0("{\\colortbl;\\red255\\green255\\blue255;\\red", r255, "\\green", g255, "\\blue", b255, ";}")
		expColortbl = paste0("{\\*\\expandedcolortbl;;\\csgenericrgb\\c", r100, "\\c", g100, "\\c", b100, ";}")
		cf = "\\cf2"
	} else if (gray <= 0.001) {
		colortbl = "{\\colortbl;\\red255\\green255\\blue255;}"
		expColortbl = "{\\*\\expandedcolortbl;;}"
		cf = "\\cf0"
	} else {
		cval = as.integer(round(gray * 255.0))
		c100 = as.integer(round(gray * 100000.0))
		colortbl = paste0("{\\colortbl;\\red255\\green255\\blue255;\\red", cval, "\\green", cval, "\\blue", cval, ";}")
		expColortbl = paste0("{\\*\\expandedcolortbl;;\\csgenericrgb\\c", c100, "\\c", c100, "\\c", c100, ";}")
		cf = "\\cf2"
	}

	txtEsc = escapeRtf(text)
	if (is.null(sub) || !nzchar(sub)) {
		body = paste0("\\f0", btag, "\\fs", fs, " ", cf, " ", txtEsc)
	} else {
		subFs = as.integer(round(max(8.0, sizePt - 2.5) * 2.0))
		bReset = ifelse(isTRUE(bold), "\\b0", "")
		body = paste0("\\f0", btag, "\\fs", fs, " ", cf, " ", txtEsc, bReset, "\\fs", subFs, " \\sub ", escapeRtf(sub))
	}

	paste0(
		"{\\rtf1\\ansi\\ansicpg1252\\cocoartf2761\n",
		"\\cocoatextscaling0\\cocoaplatform0",
		"{\\fonttbl\\f0\\fnil\\fcharset0 ", font, ";}\n",
		colortbl, "\n",
		expColortbl, "\n",
		"\\pard\\tx560\\tx1120\\tx1680\\tx2240\\tx2800\\tx3360\\tx3920\\tx4480",
		"\\tx5040\\tx5600\\tx6160\\tx6720\\pardirnatural\\qc\\partightenfactor0\n\n",
		body, "}"
	)
}

#' Write laid-out SEM nodes and edges as a native OmniGraffle 7+ zipped `.graffle` file (internal)
#'
#' Produces a modern zipped `data.plist` (`GraphDocumentVersion = 16`,
#' `FileType = "zipped"`, `graffleDocumentFormatKey = 3`) so OmniGraffle 7+
#' opens the diagram without a format-upgrade dialog. Nodes that carry
#' self-loops or dedicated `resid = "line"` plaintext stubs are grouped with
#' those variance graphics and tagged `AbsoluteRotation = TRUE` so dragging or
#' rotating a variable moves its variance cleanly while keeping text upright.
#'
#' @param layout Layout list from `xmu_graph_layout()`.
#' @param edgeGeom Edge geometry list from `xmu_place_edges_and_labels()`.
#' @param file Output path (should end in `.graffle`).
#' @param sheetTitle Canvas title string.
#' @param style Visual style preset: `"bw"` (publication monochrome, default) or `"tinted"` (subtle ACE tints).
#' @param subscripts Logical; whether to subscript standard ACE/factor circle names.
#' @param dashThreshold Numeric cutoff below which paths render dashed & muted gray (default `0.05`).
#' @return Invisibly returns the normalized output file path.
#' @noRd
xmu_graffle_write <- function(layout, edgeGeom, file, sheetTitle = "SEM Diagram",
	style = c("bw", "tinted"), subscripts = TRUE, dashThreshold = 0.05) {
	style = match.arg(style)
	nodes = layout$nodes
	edges = edgeGeom$edges
	pointsList = edgeGeom$pointsList
	labelBoxes = edgeGeom$labelBoxes

	# Shift coordinates if West/North self-loops or labels approach the left/top canvas edge
	minX = if (nrow(nodes) > 0L) min(nodes$x - nodes$w / 2.0) else 28.0
	minY = if (nrow(nodes) > 0L) min(nodes$y - nodes$h / 2.0) else 28.0
	for (i in seq_len(nrow(edges))) {
		for (pt in pointsList[[i]]) {
			if (pt[1L] < minX) { minX = pt[1L] }
			if (pt[2L] < minY) { minY = pt[2L] }
		}
		bx = labelBoxes[[i]]
		if (!is.null(bx)) {
			if (bx[1L] < minX) { minX = bx[1L] }
			if (bx[2L] < minY) { minY = bx[2L] }
		}
	}
	shiftX = if (minX < 28.0) (28.0 - minX) else 0.0
	shiftY = if (minY < 28.0) (28.0 - minY) else 0.0
	if (shiftX > 0.0 || shiftY > 0.0) {
		nodes$x = nodes$x + shiftX
		nodes$y = nodes$y + shiftY
		for (i in seq_len(nrow(edges))) {
			for (k in seq_along(pointsList[[i]])) {
				pointsList[[i]][[k]] = pointsList[[i]][[k]] + c(shiftX, shiftY)
			}
			if (!is.null(labelBoxes[[i]])) {
				labelBoxes[[i]][1L] = labelBoxes[[i]][1L] + shiftX
				labelBoxes[[i]][2L] = labelBoxes[[i]][2L] + shiftY
			}
		}
		layout$canvasW = layout$canvasW + shiftX
		layout$canvasH = layout$canvasH + shiftY
	}

	ptStr = function(pt) {
		sprintf("{%.4f, %.4f}", pt[1L], pt[2L])
	}
	boundsStr = function(x, y, w, h) {
		sprintf("{{%.4f, %.4f}, {%.4f, %.4f}}", x, y, w, h)
	}
	ggCol = function(w) {
		xmu_plist_dict(list(space = "gg22", w = as.character(w)))
	}
	rgbCol = function(r, g, b) {
		xmu_plist_dict(list(space = "srgb", r = as.numeric(r), g = as.numeric(g), b = as.numeric(b)))
	}

	getNodeColors = function(nid, shape) {
		if (style == "bw") {
			return(list(fill = ggCol(1), stroke = ggCol(0)))
		}
		if (shape == "square") {
			return(list(fill = ggCol(1), stroke = ggCol(0.1)))
		}
		ch = tolower(substr(nid, 1L, 1L))
		if (grepl("^[a](_cp|s|i|[0-9]|$)", tolower(nid))) {
			return(list(fill = rgbCol(0.92, 0.95, 0.99), stroke = rgbCol(0.18, 0.36, 0.58)))
		}
		if (grepl("^[c](_cp|s|i|[0-9]|$)", tolower(nid))) {
			return(list(fill = rgbCol(0.92, 0.98, 0.94), stroke = rgbCol(0.16, 0.48, 0.32)))
		}
		if (grepl("^[e](_cp|s|i|[0-9]|$)", tolower(nid))) {
			return(list(fill = rgbCol(0.99, 0.95, 0.91), stroke = rgbCol(0.65, 0.38, 0.14)))
		}
		return(list(fill = rgbCol(0.96, 0.96, 0.98), stroke = ggCol(0.15)))
	}

	nextId = 10L
	allocId = function() {
		idVal = nextId
		nextId <<- nextId + 1L
		return(idVal)
	}

	# 1. Build node graphics
	nNodes = nrow(nodes)
	nodeOgIds = integer(nNodes)
	nodeGraphics = vector("list", nNodes)

	for (i in seq_len(nNodes)) {
		nid = allocId()
		nodeOgIds[i] = nid
		nd = nodes[i, ]
		cols = getNodeColors(nd$id, nd$shape)
		isBigCircle = (nd$shape == "circle" && nd$w >= 68.0)
		fontPt = ifelse(nd$shape == "square", 12.5, ifelse(isBigCircle, 12.5, 11.5))
		isBold = isBigCircle || grepl("^[aceACE]_cp[0-9]+$", nd$id)
		strokeW = ifelse(isBigCircle, 1.5, 1.25)
		sp = xmu_graffle_split_sub(nd$label, shape = nd$shape, subscripts = subscripts)

		g = list(
			AbsoluteRotation = TRUE,
			Bounds = boundsStr(nd$x - nd$w / 2.0, nd$y - nd$h / 2.0, nd$w, nd$h),
			Class = "ShapedGraphic",
			FontInfo = xmu_plist_dict(list(Color = ggCol(0), Font = "HelveticaNeue", Size = fontPt)),
			ID = nid,
			Style = xmu_plist_dict(list(
				fill = xmu_plist_dict(list(Color = cols$fill)),
				shadow = xmu_plist_dict(list(Draws = "NO")),
				stroke = xmu_plist_dict(list(Color = cols$stroke, Width = strokeW))
			)),
			Text = xmu_plist_dict(list(
				Text = xmu_graffle_rtf(sp$base, sizePt = fontPt, bold = isBold, sub = sp$sub),
				TextAlongPathGlyphAnchor = "center"
			))
		)

		# Attach cardinal magnets only when an incident edge explicitly pins a magnet (self-loops or same-row arches)
		needsMags = nrow(edges) > 0L && any(
			(!is.na(edges$tailMagnet) & edges$from == nd$id) |
			(!is.na(edges$headMagnet) & edges$to == nd$id)
		)

		if (nd$shape == "plaintext") {
			g$FitText = "YES"
			g$Flow = "Resize"
			g$Wrap = "NO"
			g$FontInfo = xmu_plist_dict(list(Color = ggCol(0), Font = "HelveticaNeue", Size = 10.5))
			g$Style = xmu_plist_dict(list(
				fill = xmu_plist_dict(list(Draws = "NO")),
				shadow = xmu_plist_dict(list(Draws = "NO")),
				stroke = xmu_plist_dict(list(Draws = "NO"))
			))
			g$Text = xmu_plist_dict(list(
				Pad = 2L,
				Text = xmu_graffle_rtf(nd$label, sizePt = 10.5, bold = FALSE),
				TextAlongPathGlyphAnchor = "center",
				VerticalPad = 1L
			))
		} else if (nd$shape == "circle") {
			g$Shape = "Circle"
			if (needsMags) {
				g$Magnets = xmu_plist_array(c("{0, 1}", "{0, -1}", "{1, 0}", "{-1, 0}"))
			}
		} else if (nd$shape == "triangle") {
			g$Shape = "VerticalTriangle"
		} else {
			# Rectangle (default Shape in OmniGraffle)
			if (needsMags) {
				g$Magnets = xmu_plist_array(c("{0, 1}", "{0, -1}", "{1, 0}", "{-1, 0}"))
			}
		}

		nodeGraphics[[i]] = xmu_plist_dict(g)
	}

	# 2. Build line graphics and attached opaque-white line labels
	nEdges = nrow(edges)
	lineGraphics  = vector("list", nEdges)
	edgeLabelObjs = vector("list", nEdges)

	for (i in seq_len(nEdges)) {
		lid = allocId()
		ed = edges[i, ]
		tIdx = match(ed$from, nodes$id)
		hIdx = match(ed$to, nodes$id)
		pts = pointsList[[i]]

		edgeRgb = if ("color" %in% names(ed)) xmu_graffle_parse_color(ed$color) else NULL
		isExplicitColored = !is.null(edgeRgb)
		isNearZero = if (isExplicitColored) identical(ed$style, "dashed") else xmu_graffle_is_near_zero(ed$label, ed$numVal, style = ed$style, threshold = dashThreshold)
		strokeW = if (identical(ed$dir, "none")) 1.4 else ifelse(isNearZero, 0.9, ifelse(style == "tinted" && !is.na(ed$numVal) && abs(ed$numVal) >= 0.50, 1.45, 1.1))
		strokeColor = if (isExplicitColored) rgbCol(edgeRgb[1L], edgeRgb[2L], edgeRgb[3L]) else if (isNearZero) ggCol(0.55) else ggCol(0)

		strokeList = list(
			Color = strokeColor,
			Legacy = FALSE,
			Width = strokeW
		)
		if (ed$dir == "both") {
			strokeList$HeadArrow = "FilledArrow"
			strokeList$TailArrow = "FilledArrow"
		} else if (ed$dir == "back") {
			strokeList$TailArrow = "FilledArrow"
		} else if (ed$dir != "none") {
			strokeList$HeadArrow = "FilledArrow"
		}
		if (ed$lineType == 1L) {
			strokeList$LineType = 1L
		}
		if (isNearZero) {
			strokeList$Pattern = 1L
		}

		tailDict = list(ID = nodeOgIds[tIdx])
		if (!is.na(ed$tailMagnet)) {
			tailDict$Info = as.integer(ed$tailMagnet)
		}
		headDict = list(ID = nodeOgIds[hIdx])
		if (!is.na(ed$headMagnet)) {
			headDict$Info = as.integer(ed$headMagnet)
		}

		ptStrings = character(length(pts))
		for (k in seq_along(pts)) {
			ptStrings[k] = ptStr(pts[[k]])
		}

		if (length(pts) == 2L) {
			lpElements = xmu_plist_array(list(
				xmu_plist_dict(list(element = "MOVETO", point = ptStrings[1L])),
				xmu_plist_dict(list(element = "LINETO", point = ptStrings[2L]))
			))
		} else if (length(pts) == 3L) {
			# Smooth 3-point curve (start -> apex -> end)
			p1 = pts[[1L]]
			pM = pts[[2L]]
			p2 = pts[[3L]]
			c1 = c((p1[1L] + pM[1L]) / 2.0, pM[2L])
			c2 = c((pM[1L] + p2[1L]) / 2.0, pM[2L])
			lpElements = xmu_plist_array(list(
				xmu_plist_dict(list(element = "MOVETO", point = ptStr(p1))),
				xmu_plist_dict(list(element = "CURVETO", control1 = ptStr(p1), control2 = ptStr(c1), point = ptStr(pM))),
				xmu_plist_dict(list(element = "CURVETO", control1 = ptStr(c2), control2 = ptStr(p2), point = ptStr(p2)))
			))
		} else {
			# Smooth C1 Catmull-Rom cubic Bezier chain through multi-point rounded loops
			mPts = length(pts)
			elList = vector("list", mPts)
			elList[[1L]] = xmu_plist_dict(list(element = "MOVETO", point = ptStr(pts[[1L]])))
			for (k in seq_len(mPts - 1L)) {
				pPrev = if (k == 1L) pts[[1L]] else pts[[k - 1L]]
				pCur  = pts[[k]]
				pNext = pts[[k + 1L]]
				pN2   = if (k + 1L == mPts) pts[[mPts]] else pts[[k + 2L]]
				c1 = pCur  + (pNext - pPrev) / 6.0
				c2 = pNext - (pN2   - pCur)  / 6.0
				elList[[k + 1L]] = xmu_plist_dict(list(
					element = "CURVETO",
					control1 = ptStr(c1),
					control2 = ptStr(c2),
					point = ptStr(pNext)
				))
			}
			lpElements = xmu_plist_array(elList)
		}

		lineGraphics[[i]] = xmu_plist_dict(list(
			AllowLabelDrop = FALSE,
			Class = "LineGraphic",
			FontInfo = xmu_plist_dict(list(Color = ggCol(0), Font = "HelveticaNeue", Size = 11.0)),
			Head = xmu_plist_dict(headDict),
			ID = lid,
			LogicalPath = xmu_plist_dict(list(elements = lpElements)),
			Points = xmu_plist_array(ptStrings),
			Style = xmu_plist_dict(list(
				fill = xmu_plist_dict(list(Draws = "NO")),
				shadow = xmu_plist_dict(list(Draws = "NO")),
				stroke = xmu_plist_dict(strokeList)
			)),
			Tail = xmu_plist_dict(tailDict)
		))

		# Line-attached opaque-white label
		if (nzchar(ed$dispLabel)) {
			lblId = allocId()
			lblPt = ifelse(ed$lineType == 1L, 10.5, 11.0)
			lblGray = ifelse(isNearZero, 0.45, 0.0)
			lblFontColor = if (isExplicitColored) rgbCol(edgeRgb[1L], edgeRgb[2L], edgeRgb[3L]) else ggCol(lblGray)
			bx = labelBoxes[[i]]
			if (is.null(bx)) {
				midPt = pts[[ceiling(length(pts) / 2.0)]]
				sz = xmu_graffle_text_size(ed$dispLabel, sizePt = lblPt)
				bx = c(midPt[1L] - sz$w / 2.0, midPt[2L] - sz$h / 2.0, sz$w, sz$h)
			}
			lblObj = xmu_plist_dict(list(
				AbsoluteRotation = TRUE,
				Bounds = boundsStr(bx[1L], bx[2L], bx[3L], bx[4L]),
				Class = "ShapedGraphic",
				FitText = "YES",
				Flow = "Resize",
				FontInfo = xmu_plist_dict(list(Color = lblFontColor, Font = "HelveticaNeue", Size = lblPt)),
				ID = lblId,
				Line = xmu_plist_dict(list(
					ID = lid,
					Position = as.numeric(ed$labelPos),
					RotationType = 0L
				)),
				Style = xmu_plist_dict(list(
					fill = xmu_plist_dict(list(Color = ggCol(1))),
					shadow = xmu_plist_dict(list(Draws = "NO")),
					stroke = xmu_plist_dict(list(Draws = "NO"))
				)),
				Text = xmu_plist_dict(list(
					Pad = 2L,
					Text = xmu_graffle_rtf(ed$dispLabel, sizePt = lblPt, bold = FALSE, gray = lblGray, rgb = edgeRgb),
					TextAlongPathGlyphAnchor = "center",
					VerticalPad = 1L
				)),
				Wrap = "NO"
			))
			edgeLabelObjs[[i]] = lblObj
		}
	}

	# Ensure canvas bounds enclose all nodes, curve waypoints, and label boxes
	maxX = layout$canvasW
	maxY = layout$canvasH
	for (i in seq_len(nEdges)) {
		for (pt in pointsList[[i]]) {
			if (pt[1L] + 35.0 > maxX) { maxX = pt[1L] + 35.0 }
			if (pt[2L] + 35.0 > maxY) { maxY = pt[2L] + 35.0 }
		}
		bx = labelBoxes[[i]]
		if (!is.null(bx)) {
			if (bx[1L] + bx[3L] + 30.0 > maxX) { maxX = bx[1L] + bx[3L] + 30.0 }
			if (bx[2L] + bx[4L] + 30.0 > maxY) { maxY = bx[2L] + bx[4L] + 30.0 }
		}
	}

	# Group each node with its self-loops (and any dedicated degree-1 plaintext residual stub)
	# so dragging/rotating a variable carries its variance graphics while keeping text upright
	residParentOfNode = rep(NA_integer_, nNodes)
	edgeGroupOwner    = rep(NA_integer_, nEdges)
	for (e in seq_len(nEdges)) {
		if (isTRUE(edges$isSelfLoop[e])) {
			edgeGroupOwner[e] = match(edges$from[e], nodes$id)
		}
	}
	for (r in seq_len(nNodes)) {
		if (nodes$shape[r] != "plaintext") {
			next
		}
		inc = which(edges$from == nodes$id[r] | edges$to == nodes$id[r])
		if (length(inc) == 1L && !isTRUE(edges$isSelfLoop[inc])) {
			pId = ifelse(edges$from[inc] == nodes$id[r], edges$to[inc], edges$from[inc])
			pIdx = match(pId, nodes$id)
			if (!is.na(pIdx) && nodes$shape[pIdx] != "plaintext") {
				residParentOfNode[r] = pIdx
				edgeGroupOwner[inc]  = pIdx
			}
		}
	}

	topLabels = list()
	topLines  = list()
	for (e in seq_len(nEdges)) {
		if (is.na(edgeGroupOwner[e])) {
			topLines[[length(topLines) + 1L]] = lineGraphics[[e]]
			if (!is.null(edgeLabelObjs[[e]])) {
				topLabels[[length(topLabels) + 1L]] = edgeLabelObjs[[e]]
			}
		}
	}

	topNodesOrGroups = list()
	for (i in seq_len(nNodes)) {
		if (!is.na(residParentOfNode[i])) {
			next
		}
		ownedEdges = which(edgeGroupOwner == i)
		ownedResid = which(residParentOfNode == i)
		if (length(ownedEdges) > 0L || length(ownedResid) > 0L) {
			grpLbls  = list()
			grpLines = list()
			for (e in ownedEdges) {
				grpLines[[length(grpLines) + 1L]] = lineGraphics[[e]]
				if (!is.null(edgeLabelObjs[[e]])) {
					grpLbls[[length(grpLbls) + 1L]] = edgeLabelObjs[[e]]
				}
			}
			grpResid = list()
			for (r in ownedResid) {
				grpResid[[length(grpResid) + 1L]] = nodeGraphics[[r]]
			}
			# Front-to-back inside Group: loop labels -> resid text -> node shape -> variance lines
			grpChildren = c(grpLbls, grpResid, list(nodeGraphics[[i]]), grpLines)
			grpObj = xmu_plist_dict(list(
				Class = "Group",
				Graphics = xmu_plist_array(grpChildren),
				ID = allocId(),
				Style = xmu_plist_dict(list(
					fill = xmu_plist_dict(list(Draws = "NO")),
					shadow = xmu_plist_dict(list(Draws = "NO")),
					stroke = xmu_plist_dict(list(Draws = "NO"))
				))
			))
			topNodesOrGroups[[length(topNodesOrGroups) + 1L]] = grpObj
		} else {
			topNodesOrGroups[[length(topNodesOrGroups) + 1L]] = nodeGraphics[[i]]
		}
	}

	# Front-to-back z-order in OmniGraffle: external labels -> nodes/groups -> external lines
	allGraphics = c(topLabels, topNodesOrGroups, topLines)
	W = round(maxX)
	H = round(maxY)

	sheetDict = xmu_plist_dict(list(
		ActiveLayerIndex = 0L,
		AutoAdjust = 0L,
		AutosizingMargin = 0L,
		BackgroundGraphic = xmu_plist_dict(list(
			Bounds = boundsStr(0.0, 0.0, W, H),
			Class = "GraffleShapes.CanvasBackgroundGraphic",
			ID = 0L,
			Style = xmu_plist_dict(list(
				shadow = xmu_plist_dict(list(Draws = "NO")),
				stroke = xmu_plist_dict(list(Draws = "NO"))
			)),
			Text = xmu_plist_dict(list(TextAlongPathGlyphAnchor = "center"))
		)),
		BaseZoom = 0L,
		CanvasDimensionsOrigin = "{0, 0}",
		CanvasOrigin = "{0, 0}",
		CanvasSize = sprintf("{%.0f, %.0f}", W, H),
		CanvasSizingMode = 1L,
		ColumnAlign = 1L,
		ColumnSpacing = 36.0,
		DisplayScale = "1 in = 1 in",
		GraphicsList = xmu_plist_array(allGraphics),
		GridInfo = xmu_plist_dict(list(ShowsGrid = "NO", SnapsToGrid = "YES")),
		HPages = 1L,
		KeepToScale = FALSE,
		Layers = xmu_plist_array(list(
			xmu_plist_dict(list(Artboards = FALSE, Lock = FALSE, Name = "Layer 1", Print = TRUE, View = TRUE))
		)),
		LayoutInfo = xmu_plist_dict(list(
			Animate = "NO",
			circoMinDist = 18.0,
			circoSeparation = 0.0,
			layoutEngine = "dot",
			neatoLineLength = 0.2,
			neatoSeparation = 0.0,
			twopiSeparation = 0.0
		)),
		Orientation = 2L,
		PrintOnePage = FALSE,
		RowAlign = 1L,
		RowSpacing = 36.0,
		SheetTitle = sheetTitle,
		UniqueID = 1L,
		VPages = 1L,
		VisibleVoidKey = 1.0
	))

	nowStr = format(Sys.time(), "%Y-%m-%d %H:%M:%S +0000", tz = "UTC")
	docDict = xmu_plist_dict(list(
		ApplicationVersion = xmu_plist_array(c("com.omnigroup.OmniGraffle7", "205.58.4")),
		CreationDate = nowStr,
		Creator = "umx",
		FileType = "zipped",
		GraphDocumentVersion = 16L,
		GuidesLocked = "NO",
		GuidesVisible = "YES",
		ImageCounter = 1L,
		LinksVisible = "NO",
		MagnetsVisible = "NO",
		MasterSheets = xmu_plist_array(list()),
		ModificationDate = nowStr,
		Modifier = "umx",
		MovementHandleVisible = "NO",
		NotesVisible = "NO",
		OriginVisible = "NO",
		PageBreaks = "NO",
		ReadOnly = "NO",
		Sheets = xmu_plist_array(list(sheetDict)),
		SmartAlignmentGuidesActive = "YES",
		SmartDistanceGuidesActive = "YES",
		UseEntirePage = FALSE,
		WindowInfo = xmu_plist_dict(list(
			CurrentSheet = 0L,
			Frame = sprintf("{{60, 80}, {%.0f, %.0f}}", min(1320.0, W + 260.0), min(820.0, H + 160.0)),
			ShowRuler = TRUE,
			Sidebar = TRUE,
			SidebarWidth = 200L,
			Zoom = 1.0
		)),
		compressOnDiskKey = FALSE,
		graffleDocumentFormatKey = 3L
	))

	xmlText = xmu_plist_to_xml(docDict)

	# Package data.plist into a standard ZIP archive (.graffle) using base utils::zip
	outPath = path.expand(file)
	outDir = dirname(outPath)
	if (!dir.exists(outDir)) {
		dir.create(outDir, recursive = TRUE)
	}
	outAbs = file.path(normalizePath(outDir, mustWork = TRUE), basename(outPath))

	tmpDir = tempfile("umx_graffle_")
	dir.create(tmpDir, recursive = TRUE)
	on.exit(unlink(tmpDir, recursive = TRUE), add = TRUE)

	plistPath = file.path(tmpDir, "data.plist")
	con = file(plistPath, open = "wb")
	writeBin(charToRaw(enc2utf8(xmlText)), con)
	close(con)

	if (file.exists(outAbs)) {
		unlink(outAbs)
	}
	oldWd = getwd()
	on.exit(setwd(oldWd), add = TRUE)
	setwd(tmpDir)
	zipStatus = suppressWarnings(utils::zip(zipfile = outAbs, files = "data.plist", flags = "-q"))
	if (!file.exists(outAbs) || zipStatus != 0L) {
		# Fallback to uncompressed XML plist if system zip binary is unavailable
		file.copy(plistPath, outAbs, overwrite = TRUE)
	}

	return(invisible(outAbs))
}

#' Convert a umx DOT digraph to a native OmniGraffle 7+ `.graffle` file (internal)
#'
#' Called by `xmu_dot_maker()` when `umx_set_plot_format(silent = TRUE) == "graffle"`.
#'
#' @param model An `OpenMx` model (used for default filename and layout hints).
#' @param file Output path, `"name"` (writes `<model$name>.graffle`), or `NA`.
#' @param digraph Raw DOT digraph string (prior to legacy dot-stripping regex).
#' @param strip_zero Logical; whether to apply APA stripped leading zeros (`".90"`).
#' @param style Visual style preset (`"bw"` or `"tinted"`).
#' @param subscripts Logical; whether to subscript standard ACE/factor circle labels.
#' @param open Logical; whether to open the file via `umx_open()` when interactive.
#' @return Invisibly returns a list with `file`, `layout`, `edges`, and `collisions`.
#' @keywords internal
#' @seealso [umx_set_plot_format()], [xmu_dot_maker()]
xmu_graffle_maker <- function(model, file, digraph, strip_zero = TRUE,
	style = "bw", subscripts = TRUE, open = TRUE) {
	graph = xmu_dot_parse(digraph)
	if (any(graph$nodes$shape == "plaintext")) {
		ptIdx = which(graph$nodes$shape == "plaintext")
		for (k in ptIdx) {
			graph$nodes$label[k] = xmu_graffle_format_label(graph$nodes$label[k], strip_zero = strip_zero)
		}
	}
	layout = xmu_graph_layout(graph, model = model, digraph = digraph)
	edgeGeom = xmu_place_edges_and_labels(layout$nodes, graph$edges, strip_zero = strip_zero)

	if (is.null(file) || (length(file) == 1L && is.na(file))) {
		return(invisible(list(file = NA_character_, layout = layout, edgeGeom = edgeGeom)))
	}

	if (identical(file, "name")) {
		modelName = if (!is.null(model) && !is.null(model$name) && nzchar(model$name)) {
			model$name
		} else {
			graph$title
		}
		modelName = gsub("[^A-Za-z0-9_.-]+", "_", modelName)
		outFile = paste0(modelName, ".graffle")
	} else {
		outFile = as.character(file)
		if (!grepl("\\.graffle$", outFile, ignore.case = TRUE)) {
			outFile = paste0(outFile, ".graffle")
		}
	}

	sheetTitle = if (!is.null(model) && !is.null(model$name) && nzchar(model$name)) {
		model$name
	} else {
		graph$title
	}

	written = xmu_graffle_write(
		layout = layout,
		edgeGeom = edgeGeom,
		file = outFile,
		sheetTitle = sheetTitle,
		style = style,
		subscripts = subscripts
	)

	if (isTRUE(open) && interactive()) {
		umx_open(written)
	}

	return(invisible(list(
		file       = written,
		layout     = layout,
		edgeGeom   = edgeGeom,
		collisions = edgeGeom$collisions
	)))
}
