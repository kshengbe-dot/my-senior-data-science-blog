post_files <- list.files("posts", pattern = "^index[.]qmd$", recursive = TRUE, full.names = TRUE)
for (f in post_files) {
  dir_p <- dirname(f)
  imgs <- list.files(dir_p, pattern = "[.](png|jpg|jpeg|webp|svg)$", ignore.case = TRUE)
  fallback_img <- if (length(imgs) > 0) imgs[1] else "../../profile.jpg"
  txt <- readLines(f, warn = FALSE)
  if (!any(grepl("^\\s*image\\s*:", txt)) && length(txt) >= 3 && txt[1] == "---") {
    end_idx <- which(txt[-1] == "---")[1] + 1
    if (!is.na(end_idx)) {
      txt <- append(txt, sprintf("image: %s", fallback_img), after = end_idx - 1)
      writeLines(txt, f)
      message("Added image to: ", f, " -> ", fallback_img)
    }
  }
}
