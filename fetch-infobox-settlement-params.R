# Fetch the parameter names documented for {{Infobox settlement}} on en.wikipedia.
# Union of the TemplateData block and the "Complete empty syntax" example on
# Template:Infobox settlement/doc. Output: data/infobox_settlement_params_en.rds
library(httr)
library(jsonlite)
library(stringr)

fetch_en_wikitext <- function(title) {
  res <- content(GET("https://en.wikipedia.org/w/api.php", query = list(
    action = "query", format = "json", redirects = 1, prop = "revisions",
    rvprop = "content", rvslots = "main", titles = title)), as = "parsed")
  revs <- res$query$pages[[1]]$revisions
  if (is.null(revs)) stop("No revision found for ", title)
  revs[[1]]$slots$main$`*`
}

doc <- fetch_en_wikitext("Template:Infobox settlement/doc")

td_json   <- str_match(doc, "(?s)<templatedata>(.*?)</templatedata>")[, 2] |> fromJSON()
td_params <- names(td_json$params)

cs_head   <- str_locate(doc, "(?m)^===Complete empty syntax[^\n]*\n")[1, 2]
cs_next   <- str_locate(str_sub(doc, cs_head + 1), "(?m)^==")[1, 1] + cs_head
cs_params <- str_match_all(str_sub(doc, cs_head, cs_next),
                           "(?m)^\\|\\s*([A-Za-z0-9_]+)\\s*=")[[1]][, 2]

# time_zone is not in either list but is used throughout the doc's Examples section.
extra_accepted <- "time_zone"

allowed <- sort(unique(c(td_params, cs_params, extra_accepted)))
saveRDS(allowed, here::here("data", "infobox_settlement_params_en.rds"))
message(length(allowed), " documented parameters (TemplateData: ", length(td_params), ")")
