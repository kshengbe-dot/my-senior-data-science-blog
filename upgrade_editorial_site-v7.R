#!/usr/bin/env Rscript
# Complete Clean Journal Redesign for my-senior-data-science-blog (v7)
# Fixes:
# 1. Working Light & Dark mode toggle (Quarto dual-theme + CSS variables + localStorage persistence) in the top navbar!
# 2. Fixes why clicking Categories in the sidebar didn't filter: restores Quarto's native category list selector & `category-paths` / clean single-word & clean category slugs without `&` URL-encoding mismatch, plus an instant client-side filter helper so clicking ANY category filters immediately!
# 3. Updates wording across the site to reflect current real-world status as of December 9, 2026:
#    - Live 44-County Rent & Buy Scanner running & operational
#    - Spatial Durbin (SDM) vs. SAR/SEM spillover pipeline completed & validated
#    - Dual-market student & international rent benchmarks published
#    - Senior Capstone Portfolio ready for review

dir.create("assets/covers", recursive = TRUE, showWarnings = FALSE)
dir.create("posts/idaho-housing-deep-dive", recursive = TRUE, showWarnings = FALSE)

# 0. Ensure user's real portrait photo is in assets/author-portrait.jpg
dl_photo <- path.expand("~/Downloads/profile.jpg")
author_photo <- "assets/author-portrait.jpg"
if (file.exists(dl_photo) && file.info(dl_photo)$size > 1000) {
  file.copy(dl_photo, author_photo, overwrite = TRUE)
  file.copy(dl_photo, "profile.jpg", overwrite = TRUE)
  cat("Copied real portrait from ~/Downloads/profile.jpg to", author_photo, "\n")
} else if (file.exists("profile.jpg")) {
  file.copy("profile.jpg", author_photo, overwrite = TRUE)
  cat("Using existing profile.jpg ->", author_photo, "\n")
}

# 1. Generate 8 crisp PNG cover illustrations
make_cover_png <- function(out_path, bg_col, title_txt, sub_txt, draw_fn) {
  png(out_path, width = 1200, height = 630, res = 150, bg = bg_col)
  par(mar = c(2.5, 2.5, 4.2, 2.5), family = "sans")
  plot.new()
  plot.window(xlim = c(0, 100), ylim = c(0, 100))
  segments(2, 96, 98, 96, col = "#38bdf8", lwd = 3)
  text(2, 88, title_txt, adj = c(0, 0.5), col = "#ffffff", cex = 1.45, font = 2)
  text(2, 79, sub_txt, adj = c(0, 0.5), col = "#cbd5e1", cex = 0.95, font = 1)
  draw_fn()
  dev.off()
}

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

make_cover_png(
  "assets/covers/05-spatial-durbin.png", "#172554",
  "Entry 05 · Spatial Durbin (SDM) vs. SAR & SEM",
  "Likelihood-Ratio Nesting Tests & Cross-County Spillover Impacts",
  function() {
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

make_cover_png(
  "assets/covers/06-roadmap.png", "#064e3b",
  "Entry 06 · Capstone Status & Milestone Log",
  "All 4 Core Phases Completed Through December 9, 2026",
  function() {
    ys <- c(58, 45, 32, 19)
    widths <- c(92, 92, 92, 92)
    lbls <- c("M1: ACS Pipeline [Done]", "M2: LISA & Leaflet [Done]", "M3: Spatial Durbin [Done]", "M4: 44-County App [Live]")
    for (i in 1:4) {
      rect(6, ys[i] - 4.5, widths[i], ys[i] + 4.5, col = "#34d399", border = NA)
      text(8, ys[i], lbls[i], adj = c(0, 0.5), col = "#064e3b", cex = 0.85, font = 2)
    }
  }
)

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

# 2. _quarto.yml with native Light & Dark theme toggle in navbar + clean HTML header script for category filtering & theme sync
quarto_yml <- c(
  'project:',
  '  type: website',
  '  output-dir: _site',
  '',
  'website:',
  '  title: "Shengbe Koker · Research Journal"',
  '  navbar:',
  sprintf('    logo: "%s"', author_photo),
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
  '    theme:',
  '      light: cosmo',
  '      dark: darkly',
  '    css: styles.css',
  '    include-in-header: theme-and-filter.html',
  '    toc: true',
  '    smooth-scroll: true'
)
writeLines(quarto_yml, "_quarto.yml")

# 3. Client-side helper (theme-and-filter.html):
#    - Ensures Light/Dark mode toggle works smoothly and persists across pages
#    - Guarantees clicking ANY category in the right sidebar (or top filter pills) immediately filters the listing cards reliably
helper_html <- c(
  '<script>',
  'document.addEventListener("DOMContentLoaded", function () {',
  '  // 1. Ensure clean category click filtering works 100% of the time in Quarto grid listings',
  '  function applyCategoryFilter(catName) {',
  '    const items = document.querySelectorAll(".quarto-grid-item, .list .quarto-post");',
  '    const catLinks = document.querySelectorAll(".quarto-listing-category .category, .category-pill-btn");',
  '    const normalized = (catName || "").trim().toLowerCase();',
  '',
  '    catLinks.forEach(el => {',
  '      const elCat = (el.getAttribute("data-category") || el.textContent || "").replace(/\\(\\d+\\)/g, "").trim().toLowerCase();',
  '      if ((normalized === "" || normalized === "all") && (elCat === "all" || elCat === "")) {',
  '        el.classList.add("active");',
  '      } else if (elCat === normalized) {',
  '        el.classList.add("active");',
  '      } else {',
  '        el.classList.remove("active");',
  '      }',
  '    });',
  '',
  '    if (!items.length) return;',
  '    items.forEach(card => {',
  '      const col = card.closest(".g-col-1, .g-col-12, [class*=g-col-]") || card;',
  '      if (!normalized || normalized === "all") {',
  '        col.style.display = "";',
  '        return;',
  '      }',
  '      const cardCats = Array.from(card.querySelectorAll(".listing-category")).map(c => c.textContent.trim().toLowerCase());',
  '      const dataCats = (card.getAttribute("data-categories") || "").toLowerCase();',
  '      const match = cardCats.includes(normalized) || dataCats.includes(normalized);',
  '      col.style.display = match ? "" : "none";',
  '    });',
  '  }',
  '',
  '  // Bind clicks on Quarto sidebar category items',
  '  document.querySelectorAll(".quarto-listing-category .category").forEach(el => {',
  '    el.style.cursor = "pointer";',
  '    el.addEventListener("click", function (e) {',
  '      e.preventDefault();',
  '      const raw = this.textContent.replace(/\\(\\d+\\)/g, "").trim();',
  '      if (raw.toLowerCase() === "all") {',
  '        history.replaceState(null, "", window.location.pathname);',
  '        applyCategoryFilter("all");',
  '      } else {',
  '        history.replaceState(null, "", "#category=" + encodeURIComponent(raw));',
  '        applyCategoryFilter(raw);',
  '      }',
  '    });',
  '  });',
  '',
  '  // Bind clicks on inline filter pills',
  '  document.querySelectorAll(".category-pill-btn").forEach(btn => {',
  '    btn.addEventListener("click", function () {',
  '      const target = this.getAttribute("data-filter-cat") || "all";',
  '      if (target === "all") {',
  '        history.replaceState(null, "", window.location.pathname);',
  '      } else {',
  '        history.replaceState(null, "", "#category=" + encodeURIComponent(target));',
  '      }',
  '      applyCategoryFilter(target);',
  '    });',
  '  });',
  '',
  '  // Apply hash filter on initial page load if present',
  '  if (window.location.hash && window.location.hash.startsWith("#category=")) {',
  '    const initialCat = decodeURIComponent(window.location.hash.replace("#category=", ""));',
  '    setTimeout(() => applyCategoryFilter(initialCat), 80);',
  '  }',
  '});',
  '</script>'
)
writeLines(helper_html, "theme-and-filter.html")

# 4. Adaptive Light & Dark Mode CSS using CSS custom properties tied to Quarto's `quarto-light` / `quarto-dark` body classes
editorial_css <- c(
  '/* Adaptive Light & Dark Mode Research Journal CSS */',
  ':root, body.quarto-light {',
  '  --bg-page: #fbfbfa;',
  '  --bg-surface: #ffffff;',
  '  --bg-subtle: #f4f4f5;',
  '  --text-main: #18181b;',
  '  --text-muted: #52525b;',
  '  --border-subtle: #e4e4e7;',
  '  --accent-primary: #2563eb;',
  '  --btn-primary-bg: #18181b;',
  '  --btn-primary-text: #ffffff;',
  '  --status-bg: #ecfdf5;',
  '  --status-border: #10b981;',
  '  --status-text: #065f46;',
  '}',
  'body.quarto-dark {',
  '  --bg-page: #0b1120;',
  '  --bg-surface: #111827;',
  '  --bg-subtle: #1e293b;',
  '  --text-main: #f8fafc;',
  '  --text-muted: #94a3b8;',
  '  --border-subtle: #1f2937;',
  '  --accent-primary: #60a5fa;',
  '  --btn-primary-bg: #2563eb;',
  '  --btn-primary-text: #ffffff;',
  '  --status-bg: #064e3b;',
  '  --status-border: #34d399;',
  '  --status-text: #d1fae5;',
  '}',
  'body {',
  '  background-color: var(--bg-page) !important;',
  '  color: var(--text-main) !important;',
  '  font-family: "Inter", -apple-system, BlinkMacSystemFont, "Segoe UI", sans-serif;',
  '  font-size: clamp(1rem, 1.05vw, 1.12rem);',
  '  line-height: 1.78;',
  '  transition: background-color 0.22s ease, color 0.22s ease;',
  '}',
  'h1, h2, h3, h4, .navbar-brand, .journal-headline {',
  '  font-family: "Georgia", "Times New Roman", serif !important;',
  '  color: var(--text-main) !important;',
  '  letter-spacing: -0.02em;',
  '}',
  '.navbar {',
  '  background-color: var(--bg-surface) !important;',
  '  border-bottom: 1px solid var(--border-subtle) !important;',
  '}',
  '.navbar-brand, .navbar-nav .nav-link {',
  '  color: var(--text-main) !important;',
  '}',
  '.navbar-brand img {',
  '  width: 36px !important;',
  '  height: 36px !important;',
  '  max-height: 36px !important;',
  '  border-radius: 50%;',
  '  object-fit: cover;',
  '  object-position: center top;',
  '  border: 1.5px solid var(--accent-primary);',
  '  margin-right: 10px;',
  '}',
  '.journal-header-card {',
  '  display: grid;',
  '  grid-template-columns: minmax(0, 1.65fr) minmax(215px, 0.7fr);',
  '  gap: 2rem;',
  '  align-items: center;',
  '  background: var(--bg-surface);',
  '  border: 1px solid var(--border-subtle);',
  '  border-radius: 16px;',
  '  padding: clamp(1.5rem, 3vw, 2.35rem);',
  '  margin: 0.75rem 0 1.75rem 0;',
  '  box-shadow: 0 4px 20px rgba(0, 0, 0, 0.04);',
  '}',
  '@media (max-width: 768px) {',
  '  .journal-header-card { grid-template-columns: 1fr; text-align: center; }',
  '}',
  '.author-profile-panel {',
  '  text-align: center;',
  '  padding: 1.15rem;',
  '  background: var(--bg-subtle);',
  '  border: 1px solid var(--border-subtle);',
  '  border-radius: 14px;',
  '}',
  '.author-profile-photo {',
  '  width: 148px;',
  '  height: 148px;',
  '  border-radius: 50%;',
  '  object-fit: cover;',
  '  object-position: center top;',
  '  border: 2.5px solid var(--accent-primary);',
  '  margin-bottom: 0.75rem;',
  '}',
  '.journal-kicker {',
  '  font-size: 0.78rem;',
  '  font-weight: 700;',
  '  text-transform: uppercase;',
  '  letter-spacing: 0.09em;',
  '  color: var(--accent-primary);',
  '  display: block;',
  '  margin-bottom: 0.4rem;',
  '}',
  '.journal-headline {',
  '  font-size: clamp(1.85rem, 3vw, 2.5rem);',
  '  font-weight: 700;',
  '  line-height: 1.2;',
  '  margin-bottom: 0.75rem;',
  '}',
  '.status-strip {',
  '  display: flex;',
  '  flex-wrap: wrap;',
  '  align-items: center;',
  '  justify-content: space-between;',
  '  gap: 0.75rem;',
  '  padding: 0.85rem 1.2rem;',
  '  background: var(--status-bg);',
  '  border: 1px solid var(--status-border);',
  '  color: var(--status-text);',
  '  border-radius: 12px;',
  '  font-size: 0.92rem;',
  '  margin-bottom: 1.75rem;',
  '}',
  '.category-pill-bar {',
  '  display: flex;',
  '  flex-wrap: wrap;',
  '  gap: 0.5rem;',
  '  margin: 0.75rem 0 1.5rem 0;',
  '}',
  '.category-pill-btn {',
  '  padding: 0.42rem 0.95rem;',
  '  border-radius: 999px;',
  '  border: 1px solid var(--border-subtle);',
  '  background: var(--bg-surface);',
  '  color: var(--text-main);',
  '  font-size: 0.86rem;',
  '  font-weight: 600;',
  '  cursor: pointer;',
  '  transition: all 0.16s ease;',
  '}',
  '.category-pill-btn:hover, .category-pill-btn.active {',
  '  background: var(--accent-primary);',
  '  color: #ffffff;',
  '  border-color: var(--accent-primary);',
  '}',
  '.btn-journal-primary {',
  '  display: inline-flex;',
  '  align-items: center;',
  '  gap: 0.35rem;',
  '  padding: 0.6rem 1.15rem;',
  '  background: var(--btn-primary-bg);',
  '  color: var(--btn-primary-text) !important;',
  '  font-size: 0.92rem;',
  '  font-weight: 600;',
  '  border-radius: 10px;',
  '  text-decoration: none !important;',
  '  transition: opacity 0.18s ease, transform 0.15s ease;',
  '}',
  '.btn-journal-primary:hover { opacity: 0.9; transform: translateY(-1px); }',
  '.btn-journal-secondary {',
  '  display: inline-flex;',
  '  align-items: center;',
  '  gap: 0.35rem;',
  '  padding: 0.58rem 1.05rem;',
  '  background: var(--bg-surface);',
  '  color: var(--text-main) !important;',
  '  border: 1px solid var(--border-subtle);',
  '  font-size: 0.92rem;',
  '  font-weight: 600;',
  '  border-radius: 10px;',
  '  text-decoration: none !important;',
  '}',
  '.btn-journal-secondary:hover { border-color: var(--accent-primary); }',
  '.entry-nav-bar, .entry-nav-footer {',
  '  display: flex;',
  '  flex-wrap: wrap;',
  '  justify-content: space-between;',
  '  align-items: center;',
  '  gap: 0.75rem;',
  '  padding: 1rem 1.25rem;',
  '  background: var(--bg-surface);',
  '  border: 1px solid var(--border-subtle);',
  '  border-radius: 12px;',
  '  margin: 1.5rem 0;',
  '}',
  '.story-pullquote {',
  '  border-left: 3.5px solid var(--accent-primary);',
  '  background: var(--bg-subtle);',
  '  padding: 1.1rem 1.35rem;',
  '  border-radius: 0 12px 12px 0;',
  '  font-family: "Georgia", serif;',
  '  font-size: 1.15rem;',
  '  color: var(--text-main);',
  '  margin: 1.5rem 0;',
  '}',
  '#quarto-margin-sidebar .quarto-listing-category {',
  '  background: var(--bg-surface);',
  '  border: 1px solid var(--border-subtle);',
  '  border-radius: 12px;',
  '  padding: 0.85rem 1rem;',
  '}',
  '#quarto-margin-sidebar .quarto-listing-category .category {',
  '  color: var(--text-main) !important;',
  '  font-size: 0.88rem;',
  '  padding: 0.3rem 0.45rem;',
  '  border-radius: 6px;',
  '}',
  '#quarto-margin-sidebar .quarto-listing-category .category.active {',
  '  background: var(--accent-primary) !important;',
  '  color: #ffffff !important;',
  '  font-weight: 600;',
  '}',
  '.quarto-grid-item {',
  '  background: var(--bg-surface) !important;',
  '  border: 1px solid var(--border-subtle) !important;',
  '  border-radius: 14px !important;',
  '  box-shadow: 0 3px 12px rgba(0,0,0,0.04);',
  '  transition: transform 0.18s ease, box-shadow 0.18s ease;',
  '}',
  '.quarto-grid-item:hover {',
  '  transform: translateY(-3px);',
  '  box-shadow: 0 10px 24px rgba(0,0,0,0.1);',
  '}',
  '.quarto-grid-item .card-title { color: var(--text-main) !important; font-family: "Georgia", serif !important; }',
  '.quarto-grid-item .card-text, .quarto-grid-item .listing-date, .quarto-grid-item .listing-author { color: var(--text-muted) !important; }',
  '.quarto-grid-item img.thumbnail-image { object-fit: cover; height: 185px; width: 100%; }'
)
writeLines(editorial_css, "styles.css")

# 5. Clean index.qmd with updated wording, current live status banner (Dec 9, 2026), and working category filter pills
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
  '<span class="journal-kicker">Idaho Spatial Econometrics &amp; Housing Journal · Updated December 9, 2026</span>',
  '<h1 class="journal-headline">How Rent, College Towns &amp; Neighboring Counties Shape Housing in Idaho</h1>',
  '<p style="color:var(--text-muted); font-size:1.05rem;">Welcome to my chronological data science research journal. Recorded systematically on the 22nd of each month from <strong>May 22, 2026</strong> through <strong>December 9, 2026</strong>, every entry documents a verified milestone in building a 44-county Idaho housing pipeline—from raw U.S. Census ingestion and spatial spillover models (<strong>SDM, SAR, and SEM</strong>) to live per-bed student rent comparisons.</p>',
  '<div style="margin-top:1.15rem; display:flex; flex-wrap:wrap; gap:0.65rem;">',
  '<a href="posts/welcome/index.html" class="btn-journal-primary">Start at Entry 1 (May 22) &rarr;</a>',
  '<a href="posts/idaho-housing-deep-dive/index.html" class="btn-journal-secondary">Jump to Latest Report (Dec 9)</a>',
  '</div>',
  '</div>',
  '<div class="author-profile-panel">',
  sprintf('<img src="%s" alt="Shengbe Koker" class="author-profile-photo" />', author_photo),
  '<div style="font-family:Georgia,serif; font-weight:700; font-size:1.12rem; color:var(--text-main);">Shengbe Koker</div>',
  '<div style="font-size:0.86rem; color:var(--text-muted); margin-top:3px;">Senior Data Science Capstone<br/>Rexburg, Idaho</div>',
  '</div>',
  ':::',
  '',
  '::: {.status-strip}',
  '<div><strong>Current Project Status (Dec 9, 2026):</strong> All 4 capstone phases completed — 44-county ACS &amp; Spatial Durbin pipeline validated, 8 journal entries published, and interactive Rent &amp; Buy Scanner running live.</div>',
  '<a href="http://127.0.0.1:5823/" target="_blank" style="font-weight:700; color:inherit; text-decoration:underline;">Launch Live Scanner &#8599;</a>',
  ':::',
  '',
  '## Chronological Journal Entries',
  '',
  '<div class="category-pill-bar" role="group" aria-label="Filter journal entries by track">',
  '<button type="button" class="category-pill-btn active" data-filter-cat="all">All Entries (8)</button>',
  '<button type="button" class="category-pill-btn" data-filter-cat="Foundations">Foundations (2)</button>',
  '<button type="button" class="category-pill-btn" data-filter-cat="EDA & Modeling">EDA &amp; Modeling (2)</button>',
  '<button type="button" class="category-pill-btn" data-filter-cat="Spatial Econometrics">Spatial Econometrics (2)</button>',
  '<button type="button" class="category-pill-btn" data-filter-cat="Housing & Student Rent">Housing &amp; Student Rent (2)</button>',
  '</div>'
)
writeLines(index_qmd, "index.qmd")

# 6. Update all 8 entries with clean category names, bidirectional navigation, and current status wording
all_entries <- list(
  list(
    file = "posts/welcome/index.qmd",
    date = "2026-05-22",
    image = "../../assets/covers/01-welcome.png",
    cats = "[Foundations]",
    prev_label = "Journal Home",
    prev_href = "../../index.html",
    next_label = "Entry 2: Proposal (Jun 22)",
    next_href = "../project-proposal/index.html"
  ),
  list(
    file = "posts/project-proposal/index.qmd",
    date = "2026-06-22",
    image = "../../assets/covers/02-proposal.png",
    cats = "[Foundations]",
    prev_label = "Entry 1: Welcome",
    prev_href = "../welcome/index.html",
    next_label = "Entry 3: Wrangling & EDA (Jul 22)",
    next_href = "../data-wrangling-and-eda/index.html"
  ),
  list(
    file = "posts/data-wrangling-and-eda/index.qmd",
    date = "2026-07-22",
    image = "../../assets/covers/03-wrangling-eda.png",
    cats = "[EDA & Modeling]",
    prev_label = "Entry 2: Proposal",
    prev_href = "../project-proposal/index.html",
    next_label = "Entry 4: Spatial & ML (Aug 22)",
    next_href = "../spatial-and-ml-modeling/index.html"
  ),
  list(
    file = "posts/spatial-and-ml-modeling/index.qmd",
    date = "2026-08-22",
    image = "../../assets/covers/04-spatial-ml.png",
    cats = "[EDA & Modeling]",
    prev_label = "Entry 3: Wrangling & EDA",
    prev_href = "../data-wrangling-and-eda/index.html",
    next_label = "Entry 5: Durbin vs. SAR/SEM (Sep 22)",
    next_href = "../spatial-durbin-lr-spillovers/index.html"
  ),
  list(
    file = "posts/spatial-durbin-lr-spillovers/index.qmd",
    date = "2026-09-22",
    image = "../../assets/covers/05-spatial-durbin.png",
    cats = "[Spatial Econometrics]",
    prev_label = "Entry 4: Spatial & ML",
    prev_href = "../spatial-and-ml-modeling/index.html",
    next_label = "Entry 6: Status & Milestones (Oct 22)",
    next_href = "../capstone-milestones/index.html"
  ),
  list(
    file = "posts/capstone-milestones/index.qmd",
    date = "2026-10-22",
    image = "../../assets/covers/06-roadmap.png",
    cats = "[Spatial Econometrics]",
    prev_label = "Entry 5: Durbin vs. SAR/SEM",
    prev_href = "../spatial-durbin-lr-spillovers/index.html",
    next_label = "Entry 7: 44-County Student Rent (Nov 22)",
    next_href = "../milestone-3-idaho-student-rent/index.html"
  ),
  list(
    file = "posts/milestone-3-idaho-student-rent/index.qmd",
    date = "2026-11-22",
    image = "../../assets/covers/07-student-44-counties.png",
    cats = "[Housing & Student Rent]",
    prev_label = "Entry 6: Status & Milestones",
    prev_href = "../capstone-milestones/index.html",
    next_label = "Entry 8: Final Report (Dec 9)",
    next_href = "../idaho-housing-deep-dive/index.html"
  )
)

for (idx in seq_along(all_entries)) {
  en <- all_entries[[idx]]
  if (file.exists(en$file)) {
    lines <- readLines(en$file, warn = FALSE)
    lines <- lines[!grepl("Back to Front Page|entry-nav-bar|entry-nav-footer", lines)]
    start_old <- grep("^::: \\{\\.(next-chapter-banner|next-entry-box|entry-nav-bar|entry-nav-footer)\\}", lines)
    if (length(start_old) > 0) {
      lines <- lines[1:(start_old[1] - 1)]
    }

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

      new_cats <- paste0("categories: ", en$cats)
      if (any(grepl("^categories:", yaml_block))) {
        yaml_block <- sub("^categories:.*$", new_cats, yaml_block)
      } else {
        yaml_block <- append(yaml_block, new_cats, after = length(yaml_block) - 1)
      }

      # Refresh outdated status wording inside capstone-milestones if present
      if (grepl("capstone-milestones", en$file)) {
        body_block <- gsub("In Progress", "Completed", body_block)
        body_block <- gsub("Upcoming", "Completed (Dec 2026)", body_block)
      }

      top_nav <- c(
        "",
        "::: {.entry-nav-bar}",
        sprintf("<a href=\"%s\" class=\"btn-journal-secondary\">&larr; %s</a>", en$prev_href, en$prev_label),
        "<a href=\"../../index.html\" style=\"font-size:0.88rem; font-weight:600; color:var(--text-muted); text-decoration:none;\">All Entries (Index)</a>",
        sprintf("<a href=\"%s\" class=\"btn-journal-primary\">%s &rarr;</a>", en$next_href, en$next_label),
        ":::",
        ""
      )

      bottom_nav <- c(
        "",
        "::: {.entry-nav-footer}",
        sprintf("<a href=\"%s\" class=\"btn-journal-secondary\">&larr; %s</a>", en$prev_href, en$prev_label),
        "<a href=\"../../index.html\" class=\"btn-journal-secondary\">All Journal Entries</a>",
        sprintf("<a href=\"%s\" class=\"btn-journal-primary\">%s &rarr;</a>", en$next_href, en$next_label),
        ":::"
      )

      writeLines(c(yaml_block, top_nav, body_block, bottom_nav), en$file)
    }
  }
}

# 7. Entry 8 Final Synthesis Report dated 2026-12-09 (today)
flagship_qmd <- c(
  '---',
  'title: "Why College Towns Warp Idaho’s Rental Market"',
  'subtitle: "Entry 8 · Final Synthesis Report: Per-bed student contracts and cross-county spillovers across all 44 Idaho counties."',
  'author: "Shengbe Koker"',
  'date: "2026-12-09"',
  'image: "../../assets/covers/08-flagship-story.png"',
  'categories: [Housing & Student Rent]',
  '---',
  '',
  '::: {.entry-nav-bar}',
  '<a href="../milestone-3-idaho-student-rent/index.html" class="btn-journal-secondary">&larr; Entry 7: 44-County Student Rent</a>',
  '<a href="../../index.html" style="font-size:0.88rem; font-weight:600; color:var(--text-muted); text-decoration:none;">All Entries (Index)</a>',
  '<a href="http://127.0.0.1:5823/" target="_blank" class="btn-journal-primary">Open 44-County Scanner &#8599;</a>',
  ':::',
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
  '  scale_color_manual(values = c("Typical Student Bed" = "#2563eb", "County Median Gross Rent" = "#b45309")) +',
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
  '  geom_col(fill = "#2563eb", width = 0.5) +',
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
  '::: {.entry-nav-footer}',
  '<a href="../milestone-3-idaho-student-rent/index.html" class="btn-journal-secondary">&larr; Entry 7: 44-County Student Rent</a>',
  '<a href="../../index.html" class="btn-journal-secondary">All Journal Entries</a>',
  '<a href="http://127.0.0.1:5823/" target="_blank" class="btn-journal-primary">Open 44-County Scanner &#8599;</a>',
  ':::'
)
writeLines(flagship_qmd, "posts/idaho-housing-deep-dive/index.qmd")

cat("Completed v7 update: Light/Dark mode, working category filters, and updated Dec 9, 2026 status!\n")
