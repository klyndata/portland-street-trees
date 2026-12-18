# Photos of one kind of tree: a strip beside a single tree's details, and a popup.

PHOTO_LICENSES <- list(
  "cc0" = c("CC0", "https://creativecommons.org/publicdomain/zero/1.0/"),
  "cc-by" = c("CC BY", "https://creativecommons.org/licenses/by/4.0/"),
  "cc-by-sa" = c("CC BY-SA", "https://creativecommons.org/licenses/by-sa/4.0/")
)

photos_of <- function(db, species) db$photos[db$photos$species == species, ]

external_link <- function(href, ...) {
  tags$a(href = href, target = "_blank", rel = "noopener", ...)
}

# `photo` is one row of db$photos. Its photographer and license go with it.
photo_figure <- function(photo, alt) {
  license <- PHOTO_LICENSES[[photo$license]]
  tags$figure(
    external_link(photo$page, tags$img(src = photo$image, loading = "lazy", alt = alt)),
    tags$figcaption(paste0(photo$credit, ", "), external_link(license[2], license[1]))
  )
}

# Every photo of one species; alt text numbers them.
photo_figures <- function(photos, species) {
  n <- nrow(photos)
  lapply(seq_len(n), function(i) {
    photo_figure(photos[i, ], alt = sprintf("%s, photo %d of %d", species, i, n))
  })
}

# Photos side by side, one in view at a time. shell.js runs the arrows and the count.
photo_strip <- function(photos, species) {
  n <- nrow(photos)
  arrow <- function(icon, title, step, ...) {
    icon_button(icon, title, c(action_attrs("photo", step), ...), class = "photo-arrow")
  }
  div(
    class = "photo-strip-frame",
    div(
      class = "photo-strip", tabindex = "0", role = "group",
      `aria-label` = paste("Photos of", species), photo_figures(photos, species)
    ),
    if (n > 1) {
      tagList(
        arrow("chevron-left", "Previous photo", -1, list(disabled = NA)),
        arrow("chevron-right", "Next photo", 1),
        span(class = "photo-count", sprintf("1 of %d", n))
      )
    }
  )
}

# Photos of a tree's species, with a button to see them larger, and a link to see the tree
# itself. `photos_input` is the input told which species was clicked.
tree_photo <- function(db, tree, photos_input) {
  species <- as.character(tree$species)
  photos <- photos_of(db, species)
  n <- nrow(photos)
  street_view <- sprintf(
    "https://www.google.com/maps/@?api=1&map_action=pano&viewpoint=%.6f,%.6f", tree$lat, tree$lng
  )
  div(
    class = "tree-photo",
    if (n) photo_strip(photos, species),
    note(if (n) {
      "Examples of this species, not this exact tree."
    } else {
      "No openly licensed photos of this species."
    }),
    div(
      class = "tree-photo-links",
      if (n) {
        text_button("See them larger", input_attrs(photos_input, species), class = "link")
      },
      external_link(street_view, "See this spot in Google Street View")
    )
  )
}

# Every photo at once, opened from a species name or from a tree's own photos.
photo_popup <- function(db, species) {
  photos <- photos_of(db, species)
  latin <- as.character(db$trees$latin[match(species, db$trees$species)])

  modalDialog(
    title = tagList(species, tags$em(class = "latin", latin)),
    if (nrow(photos)) {
      div(class = "photos", photo_figures(photos, species))
    } else {
      p("No openly licensed photos found.")
    },
    if (nrow(photos)) {
      note(sprintf(
        "Photos of %s from iNaturalist, not of the trees on this map.",
        paste(unique(photos$taxon), collapse = ", ")
      ))
    },
    footer = modalButton("Close"), size = "l", easyClose = TRUE, fade = FALSE
  )
}
