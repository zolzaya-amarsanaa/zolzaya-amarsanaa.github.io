# Builds a photo gallery from every image in a folder.
# style: "grid", "masonry" or "carousel"
gallery <- function(folder, style = c("grid", "masonry", "carousel"),
                    group = folder) {
  style <- match.arg(style)
  files <- list.files(folder, pattern = "\\.(jpe?g|png|webp)$",
                      ignore.case = TRUE)
  if (length(files) == 0) {
    cat("*Photos coming soon.*\n")
    return(invisible())
  }
  
  cap_file <- file.path(folder, "captions.csv")
  caps <- if (file.exists(cap_file)) read.csv(cap_file, stringsAsFactors = FALSE) else NULL
  get_cap <- function(f) {
    d <- ""
    if (!is.null(caps) && f %in% caps$file) d <- caps$caption[caps$file == f][1]
    gsub('"', "'", d)
  }
  
  cat('<style>
.photo-grid { display: grid; grid-template-columns: repeat(3, 1fr); gap: 10px; }
@media (max-width: 900px) { .photo-grid { grid-template-columns: repeat(2, 1fr); } }
@media (max-width: 500px) { .photo-grid { grid-template-columns: 1fr; } }
.photo-grid > * { margin: 0; }
.photo-grid img { width: 100%; aspect-ratio: 4 / 3; height: auto; object-fit: cover; border-radius: 4px; }
.photo-masonry { column-count: 3; column-gap: 10px; }
.photo-masonry > * { margin: 0 0 10px; break-inside: avoid; }
.photo-masonry img { width: 100%; height: auto; display: block; border-radius: 4px; }
@media (max-width: 900px) { .photo-masonry { column-count: 2; } }
@media (max-width: 500px) { .photo-masonry { column-count: 1; } }
.carousel-item img { height: 70vh; object-fit: contain; background: #111; }
</style>\n\n')
  
  if (style %in% c("grid", "masonry")) {
    cat(sprintf('::: {.photo-%s}\n\n', style))
    for (f in files) {
      cat(sprintf('![](%s/%s){.lightbox group="%s" description="%s"}\n\n',
                  folder, f, group, get_cap(f)))
    }
    cat(':::\n')
  } else {
    id <- paste0("car-", gsub("[^A-Za-z0-9]", "", group))
    items <- character()
    for (i in seq_along(files)) {
      items <- c(items, paste0(
        '<div class="carousel-item', if (i == 1) ' active' else '', '">',
        '<img src="', folder, '/', files[i], '" class="d-block w-100" alt="', get_cap(files[i]), '">',
        '</div>'))
    }
    cat(paste0(
      '<div id="', id, '" class="carousel slide">',
      '<div class="carousel-inner">', paste(items, collapse = ""), '</div>',
      '<button class="carousel-control-prev" type="button" data-bs-target="#', id, '" data-bs-slide="prev">',
      '<span class="carousel-control-prev-icon"></span></button>',
      '<button class="carousel-control-next" type="button" data-bs-target="#', id, '" data-bs-slide="next">',
      '<span class="carousel-control-next-icon"></span></button>',
      '</div>\n'))
  }
}