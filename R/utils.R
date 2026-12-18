
# SOMAmer sequence IDs: `seq.1234.56` to `1234-56`
get_seq <- function(x) sub("\\.", "-", sub("^seq\\.", "", x))
is_seq  <- getFromNamespace("is_seq", "helpr")

col_palette <- list(
  purple     = "#24135F",
  lightgreen = "#00A499",
  lightgrey  = "#707372",
  magenta    = "#840B55",
  lightblue  = "#006BA6",
  yellow     = "#D69A2D",
  darkgreen  = "#007A53",
  darkblue   = "#1B365D",
  darkgrey   = "#54585A",
  blue       = "#004C97"
)
