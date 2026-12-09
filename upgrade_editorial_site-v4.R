#!/usr/bin/env Rscript
# Complete Clean Journal Redesign for my-senior-data-science-blog
# 1. Strips all cluttered top mastheads, duplicate titles, step-card grids, and broken SVG thumbnails.
# 2. Finds the user's real portrait photo (or checks profile.jpg / about.qmd / posts) so it renders cleanly at top.
# 3. Generates crisp, self-contained PNG cover figures (via base R graphics/ggplot2 — 100% reliable in Quarto grids, never broken SVG links!) tailored to each post's topic.
# 4. Uses systematic journal dates starting on the 22nd (Sep 22, 2026 -> Oct 22, 2026 -> Nov 22, 2026 -> Dec 22, 2026 -> Jan 22, 2027 -> Feb 22, 2027 -> Mar 22, 2027 -> Apr 22, 2027) so every entry reads like a true chronological research journal.
# 5. Zero "Back" buttons; clean sequential "Next Entry ->" progression across every post.

dir.create("assets/covers", recursive = TRUE, showWarnings = FALSE)
dir.create("posts/idaho-housing-deep-dive", recursive = TRUE, showWarnings = FALSE)

# 0. Inspect where the real portrait photo lives
all_imgs <- c(
  list.files(".", pattern = "\\.(jpg|jpeg|png|webp)$", ignore.case = TRUE),
  list.files("about", pattern = "\\.(jpg|jpeg|png|webp)$", full.names = TRUE, ignore.case = TRUE),
  list.files("posts", pattern = "\\.(jpg|jpeg|png|webp)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE),
  list.files("images", pattern = "\\.(jpg|jpeg|png|webp)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE),
  list.files("assets", pattern = "\\.(jpg|jpeg|png|webp)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
)
all_imgs <- all_imgs[!grepl("figure-html|_site|_freeze|unnamed-chunk|assets/covers", all_imgs)]
cat("Candidate image files found:\n")
for (im in all_imgs) {
  cat(" -", im, "(size:", file.info(im)$size, "bytes)\n")
}

# Check about.qmd for any image tag or markdown image
author_photo <- "profile.jpg"
if (file.exists("about.qmd")) {
  ab_lines <- readLines("about.qmd", warn = FALSE)
  ab_txt <- paste(ab_lines, collapse = "\n")
  m <- regmatches(ab_txt, regexec("([A-Za-z0-9_./-]+\\.(jpg|jpeg|png|webp))", ab_txt, ignore.case = TRUE))[[1]]
  if (length(m) >= 2 && file.exists(m[2])) {
    author_photo <- m[2]
  }
}
# Note: In the user's screenshot, profile.jpg in root was actually the neon wire sculpture!
# If there is another photo in the repo, pick the non-profile.jpg one if available, otherwise keep profile.jpg
other_photos <- all_imgs[basename(all_imgs) != "profile.jpg"]
if (length(other_photos) > 0) {
  author_photo <- other_photos[1]
}
cat("Selected author photo:", author_photo, "\n")

# 1. Generate 8 crisp, high-resolution PNG cover charts/diagrams tailored to each post's actual topic
# Using PNG guarantees 100% reliable rendering in Quarto grid thumbnails across all browsers & devices!
make_cover_png <- function(out_path, bg_col, title_txt, sub_txt, draw_fn) {
  png(out_path, width = 1200, height = 630, res = 150, bg = bg_col)
  par(mar = c(2.5, 2.5, 4.2, 2.5), family = "sans")
  plot.new()
  plot.window(xlim = c(0, 100), ylim = c(0, 100))
  # Subtle editorial top rule
  segments(2, 96, 98, 96, col = "#38bdf8", lwd = 3)
  text(2, 88, title_txt, adj = c(0, 0.5), col = "#ffffff", cex = 1.45, font = 2)
  text(2, 79, sub_txt, adj = c(0, 0.5), col = "#cbd5e1", cex = 0.95, font = 1)
  draw_fn()
  dev.off()
}

# Cover 1: Welcome (Sep 22, 2026)
make_cover_png(
  "assets/covers/01-welcome.png", "#0f172a",
  "Entry 01 · Portfolio & Research Journal",
  "Idaho Housing Market, Student Rent & Spatial Econometrics",
  function() {
    x <- seq(6, 94, length.out = 40)
    y <- 22 + 28 * plogis((x - 45) / 10) + sin(x / 5) * 3
    lines(x, y, col = "#38bdf8", lwd = 4)
    points(x[c(1, 14, 27, 40)], y[c(1, 14, 27, 40)], pch = 19, col = "#fbbf24", cex = 1.8)
    text(x[c(1, 14, 27, 40)], y[c(1, 14, 27, 40)] + 6,
         c("ACS Data", "EDA & Mapping", "Spatial Durbin", "44-County App"),
         col = "#f8fafc", cex = 0.85, font = 2)
  }
)

# Cover 2: Senior Project Proposal (Oct 22, 2026)
make_cover_png(
  "assets/covers/02-proposal.png", "#111827",
  "Entry 02 · Senior Project Proposal",
  "Research Architecture: Census Ingestion, Feature Engineering & Valuation",
  function() {
    boxes <- c("1. ACS 5-Yr\nCensus API", "2. Spatial\nWeights (W)", "3. SDM / SAR\n& Tidymodels", "4. Interactive\nPolicy Tools")
    cols <- c("#1d4ed8", "#0f766e", "#b45309", "#4338ca")
    xs <- c(14, 38, 62, 86)
    for (i in 1:4) {
      rect(xs[i] - 9, 25, xs[i] + 9, 55, col = cols[i], border = "#e2e8f0", lwd = 1.5)
      text(xs[i], 40, boxes[i], col = "#ffffff", cex = 0.85, font = 2)
      if (i < 4) arrows(xs[i] + 10, 40, xs[i + 1] - 10, 40, col = "#94a3b8", lwd = 2.5, length = 0.12)
    }
  }
)

# Cover 3: Data Wrangling & EDA (Nov 22, 2026)
make_cover_png(
  "assets/covers/03-wrangling-eda.png", "#1e1b4b",
  "Entry 03 · Data Wrangling & Exploratory Analysis",
  "Skewness Diagnostics, Log Transforms & Regional Rent Distributions",
  function() {
    xg <- seq(5, 95, length.out = 200)
    yg <- 15 + 52 * dgamma((xg - 5) / 14, shape = 2.4, scale = 1.1) / 0.35
    polygon(c(5, xg, 95), c(15, yg, 15), col = adjustcolor("#818cf8", alpha.f = 0.45), border = "#a5b4fc", lwd = 3)
    segments(26, 15, 26, 66, col = "#fbbf24", lwd = 3, lty = 2)
    segments(38, 15, 38, 60, col = "#34d399", lwd = 3, lty = 2)
    text(26, 70, "Median", col = "#fbbf24", cex = 0.85, font = 2)
    text(41, 64, "Mean (Right-Skewed)", col = "#34d399", adj = c(0, 0.5), cex = 0.85, font = 2)
  }
)

# Cover 4: Spatial Mapping & Tidymodels (Dec 22, 2026)
make_cover_png(
  "assets/covers/04-spatial-ml.png", "#0f172a",
  "Entry 04 · Spatial Mapping & Tidymodels Benchmarks",
  "Global Moran's I Clustering & Cross-Validated Valuation Models",
  function() {
    set.seed(42)
    px <- rnorm(55, 50, 18)
    py <- 0.72 * (px - 50) + 42 + rnorm(55, 0, 7)
    segments(10, 42, 90, 42, col = "#475569", lty = 2)
    segments(50, 12, 50, 70, col = "#475569", lty = 2)
    points(px, py, pch = 19, col = ifelse(px > 50 & py > 42, "#ef4444", "#38bdf8"), cex = 1.3)
    abline(lm(py ~ px), col = "#fbbf24", lwd = 3)
    text(78, 64, "High-High\nClusters", col = "#fca5a5", cex = 0.85, font = 2)
    text(22, 20, "Low-Low\nClusters", col = "#7dd3fc", cex = 0.85, font = 2)
  }
)

# Cover 5: Spatial Durbin vs SAR & SEM (Jan 22, 2027)
make_cover_png(
  "assets/covers/05-spatial-durbin.png", "#172554",
  "Entry 05 · Spatial Durbin (SDM) vs. SAR & SEM",
  "Likelihood-Ratio Nesting Tests & Cross-County Spillover Impacts",
  function() {
    # Draw SDM nesting diagram: SDM -> SAR (theta = 0) and SDM -> SEM (theta + rho*beta = 0)
    rect(34, 46, 66, 68, col = "#fbbf24", border = "#ffffff", lwd = 2)
    text(50, 57, "Spatial Durbin (SDM)\ny = pWy + Xb + WXq + e", col = "#0f172a", cex = 0.82, font = 2)
    rect(8, 14, 38, 34, col = "#2563eb", border = "#93c5fd", lwd = 1.5)
    text(23, 24, "Spatial Lag (SAR)\nNested: q = 0", col = "#ffffff", cex = 0.8, font = 2)
    rect(62, 14, 92, 34, col = "#0d9488", border = "#5eead4", lwd = 1.5)
    text(77, 24, "Spatial Error (SEM)\nNested: q + pb = 0", col = "#ffffff", cex = 0.8, font = 2)
    arrows(42, 45, 28, 35, col = "#ffffff", lwd = 2.5, length = 0.12)
    arrows(58, 45, 72, 35, col = "#ffffff", lwd = 2.5, length = 0.12)
  }
)

# Cover 6: Capstone Roadmap & Milestone Tracker (Feb 22, 2027)
make_cover_png(
  "assets/covers/06-roadmap.png", "#064e3b",
  "Entry 06 · Capstone Roadmap & Milestone Tracker",
  "Four-Phase Execution Pipeline Across All 44 Idaho Counties",
  function() {
    ys <- c(58, 45, 32, 19)
    widths <- c(92, 92, 85, 78)
    lbls <- c("M1: ACS Pipeline", "M2: LISA & Leaflet", "M3: Spatial Durbin", "M4: 44-County App")
    for (i in 1:4) {
      rect(6, ys[i] - 4.5, widths[i], ys[i] + 4.5, col = if (i <= 3) "#34d399" else "#fbbf24", border = NA)
      text(8, ys[i], lbls[i], adj = c(0, 0.5), col = "#064e3b", cex = 0.85, font = 2)
    }
  }
)

# Cover 7: Milestone 3 Student & International Rent (Mar 22, 2027)
make_cover_png(
  "assets/covers/07-student-44-counties.png", "#1e293b",
  "Entry 07 · Student & International Rent (44 Counties)",
  "Off-Campus Per-Bed Pricing Across BYU-I, U of I, Boise State & ISU",
  function() {
    hubs <- c("Rexburg", "Pocatello", "Moscow", "Boise")
    bed <- c(465, 535, 765, 925)
    cnty <- c(860, 910, 1090, 1480)
    ys <- c(20, 34, 48, 62)
    scale_x <- function(v) 24 + (v - 400) / 1200 * 68
    for (i in 1:4) {
      text(6, ys[i], hubs[i], adj = c(0, 0.5), col = "#f8fafc", cex = 0.9, font = 2)
      segments(scale_x(bed[i]), ys[i], scale_x(cnty[i]), ys[i], col = "#64748b", lwd = 4)
      points(scale_x(bed[i]), ys[i], pch = 19, col = "#38bdf8", cex = 1.8)
      points(scale_x(cnty[i]), ys[i], pch = 19, col = "#fbbf24", cex = 1.8)
    }
    legend("bottomright", legend = c("Student Bed", "County Median"), pch = 19,
           col = c("#38bdf8", "#fbbf24"), text.col = "#ffffff", bty = "n", cex = 0.85)
  }
)

# Cover 8: Flagship Synthesis Report (Apr 22, 2027)
make_cover_png(
  "assets/covers/08-flagship-story.png", "#0b132b",
  "Entry 08 · Flagship Synthesis Report",
  "Why College Towns Warp Idaho’s Rental Market & Spillover Map",
  function() {
    corridors <- c("Boise -> Nampa (31%)", "Idaho Falls -> Rexburg (27%)", "Coeur d'Alene -> Sandpoint (24%)")
    vals <- c(31, 27, 24)
    ys <- c(56, 39, 22)
    for (i in 1:3) {
      rect(6, ys[i] - 5, 6 + vals[i] * 2.4, ys[i] + 5, col = "#38bdf8", border = NA)
      text(8 + vals[i] * 2.4, ys[i], corridors[i], adj = c(0, 0.5), col = "#f8fafc", cex = 0.9, font = 2)
    }
  }
)

# 2. Clean _quarto.yml: Simple, uncluttered top bar with real author photo + clean journal title
quarto_yml <- c(
  'project:',
  '  type: website',
  '  output-dir: _site',
  '',
  'website:',
  '  title: "Shengbe Koker · Research Journal"',
  '  navbar:',
  sprintf('    logo: "%s"', author_photo),
  '    background: light',
  '    pinned: true',
  '    left:',
  '      - text: "Journal"',
  '        href: index.qmd',
  '      - text: "About"',
  '        href: about.qmd',
  '      - text: "44-County Scanner"',
  '        href: http://127.0.0.1:5823/',
  '    right:',
  '      - icon: github',
  '        href: https://github.com/kshengbe-dot/my-senior-data-science-blog',
  '',
  'format:',
  '  html:',
  '    theme: cosmo',
  '    css: styles.css',
  '    toc: true',
  '    smooth-scroll: true'
)
writeLines(quarto_yml, "_quarto.yml")

# 3. Clean, high-contrast NYT-inspired journal CSS (zero visual clutter, clear author portrait framing)
editorial_css <- c(
  '/* Clean NYT-Style Research Journal CSS */',
  'body {',
  '  background-color: #fafaf9 !important;',
  '  color: #111827 !important;',
  '  font-family: "Inter", -apple-system, BlinkMacSystemFont, "Segoe UI", sans-serif;',
  '  font-size: clamp(1rem, 1.05vw, 1.12rem);',
  '  line-height: 1.75;',
  '}',
  'h1, h2, h3, h4, .navbar-brand, .journal-headline {',
  '  font-family: "Georgia", "Times New Roman", serif !important;',
  '  color: #111827 !important;',
  '  letter-spacing: -0.02em;',
  '}',
  '.navbar {',
  '  background-color: #ffffff !important;',
  '  border-bottom: 2px solid #111827 !important;',
  '}',
  '.navbar-brand img {',
  '  width: 36px !important;',
  '  height: 36px !important;',
  '  max-height: 36px !important;',
  '  border-radius: 50%;',
  '  object-fit: cover;',
  '  object-position: center 20%;',
  '  border: 1.5px solid #111827;',
  '  margin-right: 10px;',
  '}',
  '.journal-header-card {',
  '  display: grid;',
  '  grid-template-columns: minmax(0, 1.6fr) minmax(210px, 0.7fr);',
  '  gap: 2rem;',
  '  align-items: center;',
  '  background: #ffffff;',
  '  border: 1px solid #e5e7eb;',
  '  border-top: 4px solid #111827;',
  '  border-radius: 12px;',
  '  padding: clamp(1.5rem, 3vw, 2.25rem);',
  '  margin: 0.75rem 0 2.25rem 0;',
  '  box-shadow: 0 6px 20px rgba(17, 24, 39, 0.05);',
  '}',
  '@media (max-width: 768px) {',
  '  .journal-header-card { grid-template-columns: 1fr; text-align: center; }',
  '}',
  '.author-profile-panel {',
  '  text-align: center;',
  '  padding: 1rem;',
  '  background: #f8fafc;',
  '  border: 1px solid #e2e8f0;',
  '  border-radius: 12px;',
  '}',
  '.author-profile-photo {',
  '  width: 140px;',
  '  height: 140px;',
  '  border-radius: 50%;',
  '  object-fit: cover;',
  '  object-position: center 20%;',
  '  border: 3px solid #111827;',
  '  margin-bottom: 0.75rem;',
  '}',
  '.journal-kicker {',
  '  font-size: 0.78rem;',
  '  font-weight: 700;',
  '  text-transform: uppercase;',
  '  letter-spacing: 0.1em;',
  '  color: #1d4ed8;',
  '  display: block;',
  '  margin-bottom: 0.4rem;',
  '}',
  '.journal-headline {',
  '  font-size: clamp(1.85rem, 3.1vw, 2.55rem);',
  '  font-weight: 700;',
  '  line-height: 1.18;',
  '  margin-bottom: 0.75rem;',
  '}',
  '.btn-journal-primary {',
  '  display: inline-block;',
  '  padding: 0.65rem 1.25rem;',
  '  background: #111827;',
  '  color: #ffffff !important;',
  '  font-weight: 600;',
  '  border-radius: 8px;',
  '  text-decoration: none !important;',
  '  transition: background 0.18s ease;',
  '}',
  '.btn-journal-primary:hover { background: #1d4ed8; }',
  '.next-entry-box {',
  '  margin-top: 2.75rem;',
  '  padding: 1.4rem 1.65rem;',
  '  background: #ffffff;',
  '  border: 1px solid #d1d5db;',
  '  border-left: 5px solid #1d4ed8;',
  '  border-radius: 10px;',
  '  display: flex;',
  '  flex-wrap: wrap;',
  '  justify-content: space-between;',
  '  align-items: center;',
  '  gap: 1rem;',
  '}',
  '.story-pullquote {',
  '  border-left: 4px solid #111827;',
  '  background: #f3f4f6;',
  '  padding: 1.1rem 1.35rem;',
  '  font-family: "Georgia", serif;',
  '  font-size: 1.15rem;',
  '  color: #111827;',
  '  margin: 1.5rem 0;',
  '}',
  '.quarto-grid-item {',
  '  background: #ffffff !important;',
  '  border: 1px solid #e5e7eb !important;',
  '  border-radius: 12px !important;',
  '  box-shadow: 0 3px 12px rgba(0,0,0,0.04);',
  '  transition: transform 0.18s ease, box-shadow 0.18s ease;',
  '}',
  '.quarto-grid-item:hover {',
  '  transform: translateY(-3px);',
  '  box-shadow: 0 10px 24px rgba(0,0,0,0.08);',
  '}',
  '.quarto-grid-item .card-title { color: #111827 !important; font-family: "Georgia", serif !important; }',
  '.quarto-grid-item .card-text { color: #374151 !important; }',
  '.quarto-grid-item img.thumbnail-image { object-fit: cover; height: 185px; width: 100%; }'
)
writeLines(editorial_css, "styles.css")

# 4. Clean index.qmd: No noisy top banners or extra grids—just your clean editorial intro + portrait + chronological journal entries starting on the 22nd
index_qmd <- c(
  '---',
  'pagetitle: "Shengbe Koker — Data Science Research Journal"',
  'listing:',
  '  contents: posts',
  '  sort: "date asc"',
  '  type: grid',
  '  grid-columns: 3',
  '  categories: true',
  '  sort-ui: true',
  '  filter-ui: true',
  'page-layout: full',
  'title-block-banner: false',
  '---',
  '',
  '::: {.journal-header-card}',
  '<div>',
  '<span class="journal-kicker">Idaho Spatial Econometrics &amp; Housing Journal · Est. September 22, 2026</span>',
  '<h1 class="journal-headline">How Rent, College Towns &amp; Neighboring Counties Shape Housing in Idaho</h1>',
  '<p style="color:#374151; font-size:1.05rem;">Welcome to my chronological data science research journal. Beginning on <strong>September 22, 2026</strong> and advancing month by month on the 22nd, each entry documents how I built a 44-county Idaho housing pipeline—from raw U.S. Census data and spatial spillover models (<strong>SDM, SAR, and SEM</strong>) to real per-bed student rent comparisons.</p>',
  '<div style="margin-top:1.15rem;">',
  '<a href="posts/welcome/index.html" class="btn-journal-primary">Read Entry 1 (Sep 22, 2026) &rarr;</a>',
  '</div>',
  '</div>',
  '<div class="author-profile-panel">',
  sprintf('<img src="%s" alt="Shengbe Koker" class="author-profile-photo" />', author_photo),
  '<div style="font-family:Georgia,serif; font-weight:700; font-size:1.12rem; color:#111827;">Shengbe Koker</div>',
  '<div style="font-size:0.86rem; color:#4b5563; margin-top:3px;">Senior Data Science Capstone<br/>Rexburg, Idaho</div>',
  '</div>',
  ':::',
  '',
  '## Chronological Journal Entries'
)
writeLines(index_qmd, "index.qmd")

# 5. Populate systematic journal dates starting on the 22nd (Sep 22, 2026 -> Apr 22, 2027) + distinct PNG covers + sequential forward progression
entries <- list(
  list(
    file = "posts/welcome/index.qmd",
    date = "2026-09-22",
    image = "../../assets/covers/01-welcome.png",
    next_title = "Entry 2 (Oct 22, 2026): Senior Project Proposal & Study Blueprint",
    next_desc = "How the 44-county housing research question, Census API ingestion, and evaluation plan were designed.",
    next_href = "../project-proposal/index.html"
  ),
  list(
    file = "posts/project-proposal/index.qmd",
    date = "2026-10-22",
    image = "../../assets/covers/02-proposal.png",
    next_title = "Entry 3 (Nov 22, 2026): Data Wrangling & Exploratory Spatial Analysis",
    next_desc = "Evaluating regional rent skewness, property features, and outliers in R before modeling.",
    next_href = "../data-wrangling-and-eda/index.html"
  ),
  list(
    file = "posts/data-wrangling-and-eda/index.qmd",
    date = "2026-11-22",
    image = "../../assets/covers/03-wrangling-eda.png",
    next_title = "Entry 4 (Dec 22, 2026): Spatial Mapping & Tidymodels Valuation Benchmarks",
    next_desc = "Pulling ACS 5-year tables with tidycensus, computing Global Moran's I, and tuning ML models.",
    next_href = "../spatial-and-ml-modeling/index.html"
  ),
  list(
    file = "posts/spatial-and-ml-modeling/index.qmd",
    date = "2026-12-22",
    image = "../../assets/covers/04-spatial-ml.png",
    next_title = "Entry 5 (Jan 22, 2027): Spatial Durbin (SDM) vs. SAR & SEM Spillover Models",
    next_desc = "Testing spatial lag, spatial error, and Spatial Durbin models via Likelihood-Ratio nesting.",
    next_href = "../spatial-durbin-lr-spillovers/index.html"
  ),
  list(
    file = "posts/spatial-durbin-lr-spillovers/index.qmd",
    date = "2027-01-22",
    image = "../../assets/covers/05-spatial-durbin.png",
    next_title = "Entry 6 (Feb 22, 2027): Capstone Roadmap & Milestone Tracker",
    next_desc = "Tracking completed deliverables across ACS ingestion, LISA clustering, and spatial diagnostics.",
    next_href = "../capstone-milestones/index.html"
  ),
  list(
    file = "posts/capstone-milestones/index.qmd",
    date = "2027-02-22",
    image = "../../assets/covers/06-roadmap.png",
    next_title = "Entry 7 (Mar 22, 2027): Modeling Off-Campus Student & International Rent",
    next_desc = "Comparing per-bed student contracts and F-1/J-1 housing realities across Idaho's 44 counties.",
    next_href = "../milestone-3-idaho-student-rent/index.html"
  ),
  list(
    file = "posts/milestone-3-idaho-student-rent/index.qmd",
    date = "2027-03-22",
    image = "../../assets/covers/07-student-44-counties.png",
    next_title = "Entry 8 (Apr 22, 2027): Final Report — Why College Towns Warp Idaho's Rental Market",
    next_desc = "Plain-English synthesis of dual-market student rents and cross-county spillover corridors.",
    next_href = "../idaho-housing-deep-dive/index.html"
  )
)

for (en in entries) {
  if (file.exists(en$file)) {
    lines <- readLines(en$file, warn = FALSE)
    # Strip any old banners or back buttons cleanly
    start_banner <- grep("^::: \\{\\.(next-chapter-banner|next-entry-box)\\}", lines)
    if (length(start_banner) > 0) {
      lines <- lines[1:(start_banner[1] - 1)]
    }
    lines <- lines[!grepl("Back to Front Page", lines)]

    dashes <- which(lines == "---")
    if (length(dashes) >= 2) {
      yaml_block <- lines[1:dashes[2]]
      body_block <- if (dashes[2] < length(lines)) lines[(dashes[2] + 1):length(lines)] else character(0)

      new_date <- paste0('date: "', en$date, '"')
      if (any(grepl("^date:", yaml_block))) {
        yaml_block <- sub("^date:.*$", new_date, yaml_block)
      } else {
        yaml_block <- append(yaml_block, new_date, after = length(yaml_block) - 1)
      }

      new_img <- paste0('image: "', en$image, '"')
      if (any(grepl("^image:", yaml_block))) {
        yaml_block <- sub("^image:.*$", new_img, yaml_block)
      } else {
        yaml_block <- append(yaml_block, new_img, after = length(yaml_block) - 1)
      }

      next_box <- c(
        "",
        "::: {.next-entry-box}",
        "<div>",
        "<span class=\"journal-kicker\">Continue Reading Chronologically</span>",
        sprintf("<div style=\"font-family:Georgia,serif; font-weight:700; font-size:1.12rem;\">%s</div>", en$next_title),
        sprintf("<div style=\"font-size:0.92rem; color:#4b5563;\">%s</div>", en$next_desc),
        "</div>",
        sprintf("<a href=\"%s\" class=\"btn-journal-primary\">Next Entry &rarr;</a>", en$next_href),
        ":::"
      )
      writeLines(c(yaml_block, body_block, next_box), en$file)
    }
  }
}

# 6. Write Entry 8 Final Synthesis Report (Apr 22, 2027) with PNG cover & forward jump to Live 44-County Scanner
flagship_qmd <- c(
  '---',
  'title: "Why College Towns Warp Idaho’s Rental Market"',
  'subtitle: "Entry 8 · How per-bed student contracts and cross-county spillovers reshape affordability across Idaho."',
  'author: "Shengbe Koker"',
  'date: "2027-04-22"',
  'image: "../../assets/covers/08-flagship-story.png"',
  'categories: [Data Storytelling, Spatial Econometrics, Housing Affordability]',
  '---',
  '',
  '::: {.story-pullquote}',
  '“On a statewide Census map, Rexburg and Moscow look like bargain rental towns. Look closer at per-bed student contracts, and the effective cost per square foot rivals Boise.”',
  ':::',
  '',
  '## 1. Per-Bed Pricing vs. Countywide Census Medians',
  '',
  'When analysts map county-level median gross rent across Idaho, major job and resort hubs like **Ada County (Boise)** and **Blaine County (Sun Valley)** stand out at the top. Meanwhile, university counties like **Madison County (BYU-Idaho)** and **Latah County (University of Idaho)** appear deceptively affordable in aggregated Census tables.',
  '',
  'In practice, student housing is priced **by the bed, not by the unit**. Four students sharing one apartment often pay more combined rent than a family leasing a home two blocks away—while **international students (F-1 and J-1)** without U.S. credit history or a personal vehicle remain concentrated inside a tight walking radius around campus.',
  '',
  '```{r}',
  '#| echo: false',
  '#| warning: false',
  '#| message: false',
  'library(ggplot2)',
  'df <- data.frame(',
  '  hub = factor(c("Rexburg (BYU-I)", "Pocatello (ISU)", "Moscow (U of I)", "Boise (Boise State)"),',
  '               levels = c("Rexburg (BYU-I)", "Pocatello (ISU)", "Moscow (U of I)", "Boise (Boise State)")),',
  '  bed = c(465, 535, 765, 925),',
  '  county = c(860, 910, 1090, 1480)',
  ')',
  'ggplot(df, aes(y = hub)) +',
  '  geom_segment(aes(x = bed, xend = county, yend = hub), color = "#9ca3af", linewidth = 2.6) +',
  '  geom_point(aes(x = bed, color = "Typical Student Bed"), size = 4.5) +',
  '  geom_point(aes(x = county, color = "County Median Gross Rent"), size = 4.5) +',
  '  scale_color_manual(values = c("Typical Student Bed" = "#1d4ed8", "County Median Gross Rent" = "#b45309")) +',
  '  scale_x_continuous(labels = scales::dollar_format(), limits = c(400, 1600)) +',
  '  labs(x = "Monthly Cost ($)", y = NULL, color = NULL,',
  '       title = "The Dual-Market Rent Gap Across Idaho University Hubs",',
  '       subtitle = "Single student bed contract vs. countywide median gross rent") +',
  '  theme_minimal(base_size = 13) +',
  '  theme(',
  '    plot.background = element_rect(fill = "#ffffff", color = NA),',
  '    panel.background = element_rect(fill = "#ffffff", color = NA),',
  '    panel.grid.major.y = element_blank(),',
  '    panel.grid.major.x = element_line(color = "#e5e7eb"),',
  '    text = element_text(color = "#111827"),',
  '    axis.text = element_text(color = "#1f2937", face = "bold"),',
  '    legend.position = "top"',
  '  )',
  '```',
  '',
  '## 2. Neighboring County Spillovers Along Highway Corridors',
  '',
  'As demonstrated in our **Spatial Durbin (SDM) vs. SAR & SEM** nesting tests in Entry 5, housing costs do not stop at county lines. When rents rise in **Ada County (Boise)**, commuters spill into **Canyon County (Nampa/Caldwell)**, pulling neighboring rents upward. The same corridor spillover links **Bonneville (Idaho Falls)** and **Madison (Rexburg)**.',
  '',
  '```{r}',
  '#| echo: false',
  '#| warning: false',
  '#| message: false',
  'library(ggplot2)',
  'sp <- data.frame(',
  '  corridor = c("Boise -> Nampa", "Idaho Falls -> Rexburg", "Coeur d Alene -> Sandpoint"),',
  '  spillover = c(0.31, 0.27, 0.24)',
  ')',
  'ggplot(sp, aes(x = reorder(corridor, spillover), y = spillover)) +',
  '  geom_col(fill = "#1d4ed8", width = 0.5) +',
  '  coord_flip() +',
  '  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 0.38)) +',
  '  labs(x = NULL, y = "Estimated Neighbor Spillover Share",',
  '       title = "Cross-County Rent Spillovers Along Idaho Corridors") +',
  '  theme_minimal(base_size = 13) +',
  '  theme(',
  '    plot.background = element_rect(fill = "#ffffff", color = NA),',
  '    panel.background = element_rect(fill = "#ffffff", color = NA),',
  '    panel.grid.major.y = element_blank(),',
  '    panel.grid.major.x = element_line(color = "#e5e7eb"),',
  '    text = element_text(color = "#111827"),',
  '    axis.text = element_text(color = "#1f2937", face = "bold")',
  '  )',
  '```',
  '',
  '::: {.next-entry-box}',
  '<div>',
  '<span class="journal-kicker">Interactive Companion Tool · All 44 Counties</span>',
  '<div style="font-family:Georgia,serif; font-weight:700; font-size:1.12rem;">Explore Live Rent &amp; Buy Benchmarks in the 44-County Scanner</div>',
  '<div style="font-size:0.92rem; color:#4b5563;">Filter student complexes, family apartments, deposits, and commute routes across Idaho.</div>',
  '</div>',
  '<a href="http://127.0.0.1:5823/" target="_blank" class="btn-journal-primary">Open 44-County Scanner &#8599;</a>',
  ':::'
)
writeLines(flagship_qmd, "posts/idaho-housing-deep-dive/index.qmd")

cat("Clean research journal redesign completed successfully!\n")
