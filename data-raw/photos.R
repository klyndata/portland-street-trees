# Finds openly licensed photos of every kind of tree in the inventory, from iNaturalist:
#   data/photos.rds   one row per photo: species, taxon shown, image, page, credit, license
#
# Run from the app folder, after prep.R: Rscript data-raw/photos.R
# It asks for one name a second, as iNaturalist requests, so it takes about ten minutes.

API <- "https://api.inaturalist.org/v1"
LICENSES <- c("cc0", "cc-by", "cc-by-sa") # reuse allowed, with credit
MAX_PHOTOS <- 6
FEW_PHOTOS <- 4 # below this, add photos from sightings

# Inventory names iNaturalist does not know, and the closest it has.
SUBSTITUTES <- c(
  "Prunus (cherry species and cultivars)" = "Prunus serrulata",
  "Prunus (plum species and cultivars)" = "Prunus domestica",
  "xCupressocyparis leylandii" = "Cupressus leylandii"
)

main <- function() {
  trees <- readRDS("data/trees.rds")
  kinds <- unique(trees[trees$species != "Unknown", c("species", "latin")])
  kinds$taxon_id <- vapply(as.character(kinds$latin), find_taxon, integer(1))
  photos <- collect_photos(kinds)

  saveRDS(photos, "data/photos.rds")
  missing <- setdiff(as.character(kinds$species), photos$species)
  message(sprintf("%d photos of %d kinds", nrow(photos), length(unique(photos$species))))
  message("No photos: ", paste(missing, collapse = ", "))
}

# The chosen photos of each taxon, then the best-liked sightings where those are few.
collect_photos <- function(kinds) {
  ids <- unique(stats::na.omit(kinds$taxon_id))
  batches <- split(ids, ceiling(seq_along(ids) / 25))
  photos <- do.call(rbind, lapply(batches, taxon_photos))
  few <- ids[tabulate(match(photos$taxon_id, ids), length(ids)) < FEW_PHOTOS]
  photos <- rbind(photos, do.call(rbind, lapply(few, sighting_photos)))
  photos <- photos[!duplicated(photos[c("taxon_id", "page")]), ]

  photos <- merge(kinds[c("species", "taxon_id")], photos, by = "taxon_id", sort = FALSE)
  photos$species <- as.character(photos$species)
  photos <- photos[order(photos$species), setdiff(names(photos), "taxon_id")]
  rank_in_kind <- stats::ave(seq_len(nrow(photos)), photos$species, FUN = seq_along)
  photos[rank_in_kind <= MAX_PHOTOS, ]
}

ask <- function(url) {
  Sys.sleep(1)
  for (attempt in 1:3) {
    answer <- tryCatch(jsonlite::fromJSON(url, simplifyVector = FALSE), error = identity)
    if (!inherits(answer, "error")) {
      return(answer$results)
    }
    Sys.sleep(10 * attempt)
  }
  stop(answer)
}

# "Acer x freemanii" and "Acer \u00d7 freemanii" to "acer freemanii".
plain_name <- function(x) trimws(gsub("\\s+", " ", gsub("(^|\\s)[x\u00d7]\\s", " ", tolower(x))))

# The iNaturalist id for a Latin name; failing that, for its genus.
find_taxon <- function(latin) {
  if (latin %in% names(SUBSTITUTES)) latin <- SUBSTITUTES[[latin]]
  name <- plain_name(sub("( spp\\.| ssp\\.| var\\.|- | ?\\(| ?').*$", "", latin))
  for (query in unique(c(name, sub(" .*", "", name)))) {
    results <- ask(paste0(
      API, "/taxa?is_active=true&per_page=10&q=", utils::URLencode(query, TRUE)
    ))
    for (taxon in results) {
      is_match <- query %in% plain_name(c(taxon$name, taxon$matched_term))
      if (is_match && identical(taxon$iconic_taxon_name, "Plantae")) {
        return(taxon$id)
      }
    }
  }
  NA_integer_
}

taxon_photos <- function(ids) {
  taxa <- ask(paste0(API, "/taxa/", paste(ids, collapse = ",")))
  do.call(rbind, lapply(taxa, function(taxon) {
    photo_rows(taxon$id, taxon$name, lapply(taxon$taxon_photos, `[[`, "photo"))
  }))
}

# One photo from each of the most-liked verified sightings.
sighting_photos <- function(id) {
  sightings <- ask(paste0(
    API, "/observations?quality_grade=research&order_by=votes&per_page=", MAX_PHOTOS,
    "&photo_license=", paste(LICENSES, collapse = ","), "&taxon_id=", id
  ))
  do.call(rbind, lapply(sightings, function(sighting) {
    photo_rows(id, sighting$taxon$name, utils::head(sighting$photos, 1))
  }))
}

# "Ann Lee, some rights reserved (CC BY)" and "no rights reserved, uploaded by Ann Lee" to
# "Ann Lee".
photographer <- function(credit) {
  credit <- sub("^ ?no rights reserved, uploaded by ", "", credit)
  credit <- trimws(sub("(^|,)? ?(some|no|all) rights reserved.*$", "", credit))
  ifelse(nzchar(credit), credit, "Photographer not named")
}

# A row for each photo whose license allows reuse.
photo_rows <- function(taxon_id, taxon, photos) {
  photos <- Filter(function(photo) isTRUE(photo$license_code %in% LICENSES), photos)
  if (!length(photos)) {
    return(NULL)
  }
  field <- function(name) vapply(photos, function(photo) as.character(photo[[name]]), "")
  credit <- gsub("[[:space:]\u00a0]+", " ", sub("^\\(c\\)", "", field("attribution")))
  data.frame(
    taxon_id = taxon_id,
    taxon = taxon,
    image = sub("/square\\.", "/medium.", field("url")),
    page = paste0("https://www.inaturalist.org/photos/", field("id")),
    credit = photographer(credit),
    license = field("license_code")
  )
}

if (sys.nframe() == 0) main()
