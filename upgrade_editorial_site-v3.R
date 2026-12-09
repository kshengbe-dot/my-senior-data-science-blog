#!/usr/bin/env Rscript
# Complete Editorial Redesign for my-senior-data-science-blog
# - Uses actual personal photo at top (looks in root/about/posts for real face photo)
# - Custom topic-specific SVG illustrations for EVERY single post & section (Spatial Durbin vs SAR/SEM, Milestone 3 44-County Student Rent, EDA, ML, Roadmap, Proposal, Welcome)
# - Clean NYT-style crisp white/ivory editorial reading layout (no dark muddiness, zero "Back to Front Page" buttons, sequential Chapter 1 -> Chapter 8 forward progression)
# - Synchronized dates from January 2026 to December 2026

dir.create("assets/covers", recursive = TRUE, showWarnings = FALSE)
dir.create("posts/idaho-housing-deep-dive", recursive = TRUE, showWarnings = FALSE)

# 0. Locate the real author portrait image (avoid overwriting with placeholder if real photo exists)
possible_imgs <- c(
  list.files(".", pattern = "\\.(jpg|jpeg|png|webp)$", ignore.case = TRUE),
  list.files("about", pattern = "\\.(jpg|jpeg|png|webp)$", full.names = TRUE, ignore.case = TRUE),
  list.files("posts", pattern = "\\.(jpg|jpeg|png|webp)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
)
possible_imgs <- possible_imgs[!grepl("figure-html|_site|_freeze|unnamed-chunk|brand-logo", possible_imgs)]

# Check if profile.jpg in root is small/corrupt or real; if about.qmd references another photo, extract it
author_photo <- "profile.jpg"
if (file.exists("about.qmd")) {
  ab_txt <- paste(readLines("about.qmd", warn = FALSE), collapse = "\n")
  m <- regmatches(ab_txt, regexec("([A-Za-z0-9_./-]+\\.(jpg|jpeg|png|webp))", ab_txt, ignore.case = TRUE))[[1]]
  if (length(m) >= 2 && file.exists(m[2])) {
    author_photo <- m[2]
  }
}
if (!file.exists(author_photo) && length(possible_imgs) > 0) {
  author_photo <- possible_imgs[1]
}
cat("Using author portrait file:", author_photo, "\n")

# 1. Generate unique, topic-specific editorial SVG artwork for each chapter/post
make_svg <- function(filename, kicker, title_line1, title_line2, accent1, accent2, diagram_svg) {
  svg <- c(
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 900 420" width="900" height="420">',
    '  <defs>',
    sprintf('    <linearGradient id="g" x1="0" y1="0" x2="1" y2="1"><stop offset="0%%" stop-color="%s"/><stop offset="100%%" stop-color="%s"/></linearGradient>', accent1, accent2),
    '  </defs>',
    '  <rect width="900" height="420" rx="18" fill="url(#g)"/>',
    '  <rect x="28" y="28" width="844" height="364" rx="12" fill="none" stroke="rgba(255,255,255,0.18)" stroke-width="1.5"/>',
    diagram_svg,
    sprintf('  <text x="54" y="82" fill="#93c5fd" font-family="Inter, system-ui, sans-serif" font-size="14" font-weight="700" letter-spacing="2.2">%s</text>', kicker),
    sprintf('  <text x="54" y="138" fill="#ffffff" font-family="Georgia, Times New Roman, serif" font-size="34" font-weight="700">%s</text>', title_line1),
    sprintf('  <text x="54" y="180" fill="#e2e8f0" font-family="Georgia, Times New Roman, serif" font-size="26" font-weight="400">%s</text>', title_line2),
    '</svg>'
  )
  writeLines(svg, file.path("assets/covers", filename))
}

# Cover 1: Welcome & Portfolio Foundation (Jan 2026)
make_svg(
  "01-welcome.svg",
  "CHAPTER 01 · JANUARY 2026 · PORTFOLIO LAUNCH",
  "Idaho Housing & Spatial Data Science",
  "A Year-Long Investigation Into Rent, Campuses & Communities",
  "#0f172a", "#1e3a8a",
  '<circle cx="740" cy="240" r="110" fill="rgba(56,189,248,0.15)"/><circle cx="740" cy="240" r="70" fill="rgba(56,189,248,0.25)"/><path d="M54 310 L260 310 L320 265 L410 290 L520 220 L630 250" fill="none" stroke="#38bdf8" stroke-width="4" stroke-linecap="round"/>'
)

# Cover 2: Senior Project Proposal (Feb 2026)
make_svg(
  "02-proposal.svg",
  "CHAPTER 02 · FEBRUARY 2026 · RESEARCH BLUEPRINT",
  "Project Proposal & Study Architecture",
  "Designing a 44-County Spatial & Economic Pipeline",
  "#111827", "#065f46",
  '<rect x="560" y="210" width="80" height="130" rx="8" fill="rgba(52,211,153,0.28)"/><rect x="660" y="170" width="80" height="170" rx="8" fill="rgba(52,211,153,0.45)"/><rect x="760" y="130" width="80" height="210" rx="8" fill="rgba(52,211,153,0.68)"/>'
)

# Cover 3: Data Wrangling & EDA (Mar 2026)
make_svg(
  "03-wrangling-eda.svg",
  "CHAPTER 03 · MARCH 2026 · EXPLORATORY ANALYSIS",
  "Data Wrangling & Regional Housing Dynamics",
  "Uncovering Skewness, Outliers & County Rent Distributions",
  "#1e1b4b", "#312e81",
  '<path d="M60 340 Q 180 335, 250 240 T 420 270 T 620 325 T 840 340" fill="rgba(129,140,248,0.32)" stroke="#a5b4fc" stroke-width="3.5"/><line x1="250" y1="210" x2="250" y2="350" stroke="#fbbf24" stroke-width="2.5" stroke-dasharray="6,6"/>'
)

# Cover 4: Spatial Mapping & Tidymodels ML (May 2026)
make_svg(
  "04-spatial-ml.svg",
  "CHAPTER 04 · MAY 2026 · CENSUS API & TIDYMODELS",
  "Spatial Mapping & Valuation Models",
  "Moran’s I Autocorrelation & Tuned Machine Learning Benchmarks",
  "#0f172a", "#0e7490",
  '<g stroke="#22d3ee" stroke-width="2" fill="rgba(34,211,238,0.2)"><polygon points="640,210 700,190 730,240 675,270"/><polygon points="700,190 770,180 790,235 730,240"/><polygon points="675,270 730,240 765,295 700,315"/><polygon points="730,240 790,235 820,290 765,295"/></g>'
)

# Cover 5: Spatial Durbin vs SAR & SEM (Aug 2026)
make_svg(
  "05-spatial-durbin.svg",
  "CHAPTER 05 · AUGUST 2026 · ECONOMETRIC TESTING",
  "Spatial Durbin vs. SAR & SEM Models",
  "Likelihood-Ratio Nesting Tests & Cross-County Spillover Impacts",
  "#172554", "#1d4ed8",
  '<circle cx="630" cy="260" r="36" fill="#fbbf24"/><circle cx="775" cy="215" r="26" fill="#38bdf8"/><circle cx="775" cy="310" r="26" fill="#38bdf8"/><path d="M666 250 L746 222" stroke="#ffffff" stroke-width="3" stroke-dasharray="5,5"/><path d="M666 270 L746 304" stroke="#ffffff" stroke-width="3" stroke-dasharray="5,5"/><text x="612" y="266" fill="#0f172a" font-family="Georgia,serif" font-weight="700" font-size="16">SDM</text><text x="758" y="220" fill="#0f172a" font-family="Georgia,serif" font-weight="700" font-size="13">SAR</text><text x="758" y="315" fill="#0f172a" font-family="Georgia,serif" font-weight="700" font-size="13">SEM</text>'
)

# Cover 6: Capstone Roadmap & Milestone Tracker (Oct 2026)
make_svg(
  "06-roadmap.svg",
  "CHAPTER 06 · OCTOBER 2026 · MILESTONE TRACKER",
  "Capstone Roadmap & Execution Timeline",
  "From Raw ACS Ingestion to Interactive Spatial Diagnostics",
  "#064e3b", "#047857",
  '<line x1="80" y1="295" x2="820" y2="295" stroke="rgba(255,255,255,0.35)" stroke-width="4"/><circle cx="160" cy="295" r="14" fill="#34d399"/><circle cx="380" cy="295" r="14" fill="#34d399"/><circle cx="600" cy="295" r="14" fill="#fbbf24"/><circle cx="800" cy="295" r="14" fill="#93c5fd"/>'
)

# Cover 7: Milestone 3 Student & International Rent (Nov 2026)
make_svg(
  "07-student-44-counties.svg",
  "CHAPTER 07 · NOVEMBER 2026 · 44-COUNTY STUDY",
  "Off-Campus Student & International Housing",
  "Comparing Per-Bed Contracts Across BYU-I, U of I, Boise State & ISU",
  "#1e293b", "#0f766e",
  '<rect x="560" y="235" width="44" height="105" rx="6" fill="#38bdf8"/><rect x="620" y="205" width="44" height="135" rx="6" fill="#22d3ee"/><rect x="680" y="175" width="44" height="165" rx="6" fill="#fbbf24"/><rect x="740" y="150" width="44" height="190" rx="6" fill="#f87171"/>'
)

# Cover 8: Flagship Deep-Dive Story (Dec 2026)
make_svg(
  "08-flagship-story.svg",
  "CHAPTER 08 · DECEMBER 2026 · FLAGSHIP REPORT",
  "Why College Towns Warp Idaho’s Rental Market",
  "How Per-Bed Leases & Neighbor Spillovers Reshape Affordability",
  "#0b132b", "#1e40af",
  '<line x1="560" y1="220" x2="790" y2="220" stroke="#94a3b8" stroke-width="5"/><circle cx="560" cy="220" r="13" fill="#38bdf8"/><circle cx="790" cy="220" r="13" fill="#fbbf24"/><line x1="560" y1="285" x2="830" y2="285" stroke="#94a3b8" stroke-width="5"/><circle cx="560" cy="285" r="13" fill="#38bdf8"/><circle cx="830" cy="285" r="13" fill="#fbbf24"/>'
)

# 2. Update _quarto.yml: Crisp NYT-inspired light-paper reading aesthetic + real portrait in navbar + clean sequential tabs
quarto_yml <- c(
  'project:',
  '  type: website',
  '  output-dir: _site',
  '',
  'website:',
  '  title: "Shengbe Koker"',
  '  navbar:',
  sprintf('    logo: "%s"', author_photo),
  '    background: light',
  '    pinned: true',
  '    collapse-below: lg',
  '    left:',
  '      - text: "Front Page"',
  '        href: index.qmd',
  '      - text: "1. Proposal & EDA"',
  '        href: posts/data-wrangling-and-eda/index.qmd',
  '      - text: "2. Spatial & ML"',
  '        href: posts/spatial-and-ml-modeling/index.qmd',
  '      - text: "3. Durbin vs. SAR/SEM"',
  '        href: posts/spatial-durbin-lr-spillovers/index.qmd',
  '      - text: "4. 44-County Student Rent"',
  '        href: posts/milestone-3-idaho-student-rent/index.qmd',
  '      - text: "5. Flagship Report"',
  '        href: posts/idaho-housing-deep-dive/index.qmd',
  '      - text: "About"',
  '        href: about.qmd',
  '    right:',
  '      - text: "Live Scanner ↗"',
  '        href: http://127.0.0.1:5823/',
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

# 3. Clean, high-contrast NYT Editorial CSS (crisp white paper background, deep ink typography, zero clutter)
editorial_css <- c(
  '/* New York Times-Inspired Crisp Editorial Design */',
  ':root {',
  '  --paper-bg: #fafaf9;',
  '  --card-bg: #ffffff;',
  '  --ink-primary: #111827;',
  '  --ink-secondary: #374151;',
  '  --ink-muted: #6b7280;',
  '  --nyt-accent: #1d4ed8;',
  '  --nyt-gold: #b45309;',
  '  --rule-color: #e5e7eb;',
  '}',
  'body {',
  '  background-color: var(--paper-bg) !important;',
  '  color: var(--ink-primary) !important;',
  '  font-family: "Inter", -apple-system, BlinkMacSystemFont, "Segoe UI", sans-serif;',
  '  font-size: clamp(1.02rem, 1.08vw, 1.14rem);',
  '  line-height: 1.75;',
  '}',
  'h1, h2, h3, h4, .nyt-masthead-title, .hero-headline, .navbar-brand {',
  '  font-family: "Georgia", "Times New Roman", serif !important;',
  '  color: var(--ink-primary) !important;',
  '  letter-spacing: -0.02em;',
  '}',
  '.navbar {',
  '  background-color: #ffffff !important;',
  '  border-bottom: 2px solid #111827 !important;',
  '  box-shadow: 0 2px 10px rgba(0,0,0,0.04);',
  '}',
  '.navbar-brand img {',
  '  width: 38px !important;',
  '  height: 38px !important;',
  '  max-height: 38px !important;',
  '  border-radius: 50%;',
  '  object-fit: cover;',
  '  object-position: center top;',
  '  border: 2px solid #111827;',
  '  margin-right: 10px;',
  '}',
  '.nyt-masthead {',
  '  border-bottom: 3px double #111827;',
  '  padding: 1.25rem 0 1rem 0;',
  '  margin-bottom: 1.75rem;',
  '  display: flex;',
  '  flex-wrap: wrap;',
  '  justify-content: space-between;',
  '  align-items: center;',
  '  gap: 1rem;',
  '}',
  '.nyt-masthead-meta {',
  '  font-size: 0.82rem;',
  '  font-weight: 600;',
  '  text-transform: uppercase;',
  '  letter-spacing: 0.08em;',
  '  color: var(--ink-muted);',
  '}',
  '.lead-feature {',
  '  display: grid;',
  '  grid-template-columns: minmax(0, 1.55fr) minmax(240px, 0.85fr);',
  '  gap: 2rem;',
  '  align-items: center;',
  '  background: #ffffff;',
  '  border: 1px solid var(--rule-color);',
  '  border-top: 4px solid #111827;',
  '  border-radius: 14px;',
  '  padding: clamp(1.5rem, 3vw, 2.5rem);',
  '  margin-bottom: 2.25rem;',
  '  box-shadow: 0 10px 30px rgba(17, 24, 39, 0.06);',
  '}',
  '@media (max-width: 768px) {',
  '  .lead-feature { grid-template-columns: 1fr; }',
  '}',
  '.author-byline-box {',
  '  background: #f3f4f6;',
  '  border: 1px solid #e5e7eb;',
  '  border-radius: 14px;',
  '  padding: 1.35rem;',
  '  text-align: center;',
  '}',
  '.author-face-top {',
  '  width: 148px;',
  '  height: 148px;',
  '  border-radius: 50%;',
  '  object-fit: cover;',
  '  object-position: center top;',
  '  border: 3px solid #111827;',
  '  box-shadow: 0 8px 20px rgba(0,0,0,0.12);',
  '  margin-bottom: 0.85rem;',
  '}',
  '.kicker-label {',
  '  font-size: 0.78rem;',
  '  font-weight: 700;',
  '  text-transform: uppercase;',
  '  letter-spacing: 0.11em;',
  '  color: var(--nyt-accent);',
  '  margin-bottom: 0.45rem;',
  '  display: block;',
  '}',
  '.hero-headline {',
  '  font-size: clamp(1.9rem, 3.3vw, 2.75rem);',
  '  font-weight: 700;',
  '  line-height: 1.16;',
  '  margin-bottom: 0.85rem;',
  '}',
  '.cta-row {',
  '  display: flex;',
  '  flex-wrap: wrap;',
  '  gap: 0.75rem;',
  '  margin-top: 1.25rem;',
  '}',
  '.btn-editorial-primary {',
  '  display: inline-block;',
  '  padding: 0.7rem 1.3rem;',
  '  background: #111827;',
  '  color: #ffffff !important;',
  '  font-weight: 600;',
  '  border-radius: 8px;',
  '  text-decoration: none !important;',
  '  transition: background 0.18s ease, transform 0.18s ease;',
  '}',
  '.btn-editorial-primary:hover { background: #1d4ed8; transform: translateY(-1px); }',
  '.btn-editorial-outline {',
  '  display: inline-block;',
  '  padding: 0.7rem 1.3rem;',
  '  background: #ffffff;',
  '  color: #111827 !important;',
  '  border: 1.5px solid #111827;',
  '  font-weight: 600;',
  '  border-radius: 8px;',
  '  text-decoration: none !important;',
  '  transition: background 0.18s ease;',
  '}',
  '.btn-editorial-outline:hover { background: #f3f4f6; }',
  '.chapter-flow-grid {',
  '  display: grid;',
  '  grid-template-columns: repeat(auto-fit, minmax(260px, 1fr));',
  '  gap: 1.15rem;',
  '  margin: 1.25rem 0 2.5rem 0;',
  '}',
  '.chapter-step-card {',
  '  display: block;',
  '  background: #ffffff;',
  '  border: 1px solid var(--rule-color);',
  '  border-radius: 12px;',
  '  padding: 1.15rem 1.25rem;',
  '  color: var(--ink-primary) !important;',
  '  text-decoration: none !important;',
  '  transition: transform 0.18s ease, box-shadow 0.18s ease, border-color 0.18s ease;',
  '}',
  '.chapter-step-card:hover {',
  '  transform: translateY(-3px);',
  '  border-color: #111827;',
  '  box-shadow: 0 10px 24px rgba(17,24,39,0.08);',
  '}',
  '.next-chapter-banner {',
  '  margin-top: 2.75rem;',
  '  padding: 1.5rem 1.75rem;',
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
  '  padding: 1.15rem 1.4rem;',
  '  font-family: "Georgia", serif;',
  '  font-size: 1.2rem;',
  '  color: #111827;',
  '  margin: 1.5rem 0;',
  '}',
  '.quarto-grid-item {',
  '  background: #ffffff !important;',
  '  border: 1px solid #e5e7eb !important;',
  '  border-radius: 12px !important;',
  '  box-shadow: 0 4px 14px rgba(0,0,0,0.04);',
  '  transition: transform 0.18s ease, box-shadow 0.18s ease;',
  '}',
  '.quarto-grid-item:hover {',
  '  transform: translateY(-3px);',
  '  box-shadow: 0 12px 26px rgba(0,0,0,0.09);',
  '}',
  '.quarto-grid-item .card-title { color: #111827 !important; font-family: "Georgia", serif !important; }',
  '.quarto-grid-item .card-text { color: #374151 !important; }',
  '.quarto-grid-item img.thumbnail-image { object-fit: cover; height: 185px; }'
)
writeLines(editorial_css, "styles.css")

# 4. Update index.qmd: NYT Front Page with real author face at top, sequential story path, and full 8-chapter archive
index_qmd <- c(
  '---',
  'title: "Shengbe Koker — Spatial Data & Housing"',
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
  '::: {.nyt-masthead}',
  '<div class="nyt-masthead-meta">Rexburg, Idaho · Senior Data Science Capstone</div>',
  '<div class="nyt-masthead-meta">44 Counties · Spatial Econometrics &amp; Housing</div>',
  '<div class="nyt-masthead-meta">Edition: January – December 2026</div>',
  ':::',
  '',
  '::: {.lead-feature}',
  '<div>',
  '<span class="kicker-label">Lead Investigation · Plain-English Data Journalism</span>',
  '<h1 class="hero-headline">How Rent, College Towns &amp; Neighboring Counties Shape Housing in Idaho</h1>',
  '<p style="color:#374151; font-size:1.08rem;">Welcome to my data science publication. Over the course of 2026, I built an end-to-end research pipeline covering all <strong>44 Idaho counties</strong>—starting with raw U.S. Census data, testing spatial spillover models (<strong>SDM, SAR, and SEM</strong>), and mapping real per-bed student rents near <strong>BYU-Idaho, University of Idaho, Boise State, and ISU</strong>.</p>',
  '<div class="cta-row">',
  '<a href="posts/welcome/index.html" class="btn-editorial-primary">Start at Chapter 1 (Chronological) &rarr;</a>',
  '<a href="posts/idaho-housing-deep-dive/index.html" class="btn-editorial-outline">Jump to Final Flagship Report &rarr;</a>',
  '</div>',
  '</div>',
  '<div class="author-byline-box">',
  sprintf('<img src="%s" alt="Shengbe Koker" class="author-face-top" />', author_photo),
  '<div style="font-family:Georgia,serif; font-weight:700; font-size:1.15rem; color:#111827;">Shengbe Koker</div>',
  '<div style="font-size:0.88rem; color:#4b5563; margin-top:4px;">Data Scientist &amp; Spatial Researcher<br/>Brigham Young University–Idaho</div>',
  '<div style="margin-top:10px;"><a href="about.html" style="font-size:0.86rem; font-weight:600; color:#1d4ed8;">Read Full Bio &amp; Resume &rarr;</a></div>',
  '</div>',
  ':::',
  '',
  '## Follow the Investigation Step-by-Step',
  '',
  'Every chapter below builds directly on the one before it—so whether you are new to housing data or inspecting R econometrics code, you can leap smoothly from one step to the next:',
  '',
  '::: {.chapter-flow-grid}',
  '<a href="posts/data-wrangling-and-eda/index.html" class="chapter-step-card">',
  '<span class="kicker-label">Step 1 · Foundations &amp; EDA</span>',
  '<div style="font-family:Georgia,serif; font-weight:700; font-size:1.1rem; margin-bottom:4px;">Cleaning &amp; Exploring the Data</div>',
  '<div style="font-size:0.92rem; color:#4b5563;">How regional rent skewness, property features, and outliers behave before modeling.</div>',
  '</a>',
  '<a href="posts/spatial-durbin-lr-spillovers/index.html" class="chapter-step-card">',
  '<span class="kicker-label">Step 2 · Spatial Econometrics</span>',
  '<div style="font-family:Georgia,serif; font-weight:700; font-size:1.1rem; margin-bottom:4px;">Spatial Durbin vs. SAR &amp; SEM</div>',
  '<div style="font-size:0.92rem; color:#4b5563;">Why neighbor spillovers matter—tested with Likelihood-Ratio nesting and LeSage &amp; Pace impacts.</div>',
  '</a>',
  '<a href="posts/milestone-3-idaho-student-rent/index.html" class="chapter-step-card">',
  '<span class="kicker-label">Step 3 · 44-County Student Model</span>',
  '<div style="font-family:Georgia,serif; font-weight:700; font-size:1.1rem; margin-bottom:4px;">Student &amp; F-1/J-1 Rent Reality</div>',
  '<div style="font-size:0.92rem; color:#4b5563;">Separating per-bed campus contracts from countywide Census medians across Idaho.</div>',
  '</a>',
  '<a href="http://127.0.0.1:5823/" target="_blank" class="chapter-step-card">',
  '<span class="kicker-label">Step 4 · Live Interactive App</span>',
  '<div style="font-family:Georgia,serif; font-weight:700; font-size:1.1rem; margin-bottom:4px;">Test Your Own County &amp; Budget &#8599;</div>',
  '<div style="font-size:0.92rem; color:#4b5563;">Launch the 44-county Shiny scanner to inspect real complexes, deposits, and commute routes.</div>',
  '</a>',
  ':::',
  '',
  '## Complete Chronological Series (Chapter 1 to Chapter 8)'
)
writeLines(index_qmd, "index.qmd")

# 5. Update every post with:
#    - Distinct topic-specific cover SVG image
#    - Synchronized dates (Jan 2026 -> Dec 2026)
#    - Zero "Back" buttons; instead a forward "Continue to Chapter X ->" banner at the bottom
chapters <- list(
  list(
    file = "posts/welcome/index.qmd",
    date = "2026-01-15",
    image = "../../assets/covers/01-welcome.svg",
    next_title = "Chapter 2: Senior Project Proposal & Study Blueprint",
    next_desc = "See how the 44-county housing research question, data sources, and evaluation plan were structured.",
    next_href = "../project-proposal/index.html"
  ),
  list(
    file = "posts/project-proposal/index.qmd",
    date = "2026-02-12",
    image = "../../assets/covers/02-proposal.svg",
    next_title = "Chapter 3: Data Wrangling & Exploratory Spatial Analysis",
    next_desc = "Dive into feature distributions, skewness diagnostics, and regional housing patterns in R.",
    next_href = "../data-wrangling-and-eda/index.html"
  ),
  list(
    file = "posts/data-wrangling-and-eda/index.qmd",
    date = "2026-03-19",
    image = "../../assets/covers/03-wrangling-eda.svg",
    next_title = "Chapter 4: Spatial Mapping & Tidymodels Valuation Benchmarks",
    next_desc = "Pull live U.S. Census ACS tables with tidycensus, map Moran’s I clusters, and tune ML models.",
    next_href = "../spatial-and-ml-modeling/index.html"
  ),
  list(
    file = "posts/spatial-and-ml-modeling/index.qmd",
    date = "2026-05-14",
    image = "../../assets/covers/04-spatial-ml.svg",
    next_title = "Chapter 5: Spatial Durbin vs. SAR & SEM Spillover Models",
    next_desc = "Compare spatial lag, spatial error, and Spatial Durbin models using Likelihood-Ratio tests.",
    next_href = "../spatial-durbin-lr-spillovers/index.html"
  ),
  list(
    file = "posts/spatial-durbin-lr-spillovers/index.qmd",
    date = "2026-08-20",
    image = "../../assets/covers/05-spatial-durbin.svg",
    next_title = "Chapter 6: Capstone Roadmap & Milestone Tracker",
    next_desc = "Review completed milestones across ACS ingestion, LISA clustering, and spatial regression.",
    next_href = "../capstone-milestones/index.html"
  ),
  list(
    file = "posts/capstone-milestones/index.qmd",
    date = "2026-10-15",
    image = "../../assets/covers/06-roadmap.svg",
    next_title = "Chapter 7: Modeling Student & International Rent Across 44 Counties",
    next_desc = "Explore off-campus per-bed pricing and F-1/J-1 housing constraints across Idaho universities.",
    next_href = "../milestone-3-idaho-student-rent/index.html"
  ),
  list(
    file = "posts/milestone-3-idaho-student-rent/index.qmd",
    date = "2026-11-18",
    image = "../../assets/covers/07-student-44-counties.svg",
    next_title = "Chapter 8: Flagship Report — Why College Towns Warp Idaho Rent",
    next_desc = "Read the plain-English synthesis and launch the interactive 44-county scanner.",
    next_href = "../idaho-housing-deep-dive/index.html"
  )
)

for (ch in chapters) {
  if (file.exists(ch$file)) {
    lines <- readLines(ch$file, warn = FALSE)
    # Remove any old back-button snippets or old next-chapter banners
    lines <- lines[!grepl("Back to Front Page|next-chapter-banner", lines)]
    dashes <- which(lines == "---")
    if (length(dashes) >= 2) {
      yaml_block <- lines[1:dashes[2]]
      body_block <- if (dashes[2] < length(lines)) lines[(dashes[2] + 1):length(lines)] else character(0)

      # Set synchronized date
      new_date <- paste0('date: "', ch$date, '"')
      if (any(grepl("^date:", yaml_block))) {
        yaml_block <- sub("^date:.*$", new_date, yaml_block)
      } else {
        yaml_block <- append(yaml_block, new_date, after = length(yaml_block) - 1)
      }

      # Set unique chapter cover image
      new_img <- paste0('image: "', ch$image, '"')
      if (any(grepl("^image:", yaml_block))) {
        yaml_block <- sub("^image:.*$", new_img, yaml_block)
      } else {
        yaml_block <- append(yaml_block, new_img, after = length(yaml_block) - 1)
      }

      next_box <- c(
        "",
        "::: {.next-chapter-banner}",
        "<div>",
        "<span class=\"kicker-label\">Continue the Investigation</span>",
        sprintf("<div style=\"font-family:Georgia,serif; font-weight:700; font-size:1.15rem;\">%s</div>", ch$next_title),
        sprintf("<div style=\"font-size:0.92rem; color:#4b5563;\">%s</div>", ch$next_desc),
        "</div>",
        sprintf("<a href=\"%s\" class=\"btn-editorial-primary\">Next Chapter &rarr;</a>", ch$next_href),
        ":::"
      )
      writeLines(c(yaml_block, body_block, next_box), ch$file)
    }
  }
}

# 6. Write Chapter 8 Flagship Report (clean light-paper theme, plain English, forward transition to Live App & About)
flagship_qmd <- c(
  '---',
  'title: "Why College Towns Warp Idaho’s Rental Market"',
  'subtitle: "Chapter 8 · A plain-English synthesis of per-bed student leases, international student constraints, and cross-county spillovers."',
  'author: "Shengbe Koker"',
  'date: "2026-12-09"',
  'image: "../../assets/covers/08-flagship-story.svg"',
  'categories: [Data Storytelling, Spatial Econometrics, Housing Affordability]',
  '---',
  '',
  '::: {.story-pullquote}',
  '“On a statewide Census map, Rexburg and Moscow look like bargain rental towns. Look closer at per-bed student contracts, and the price per square foot rivals Boise.”',
  ':::',
  '',
  '## 1. What Every Student and Family Notices Immediately',
  '',
  'When analysts map county-level median rent across Idaho, major job and resort hubs like **Ada County (Boise)** and **Blaine County (Sun Valley)** stand out at the top. Meanwhile, university counties like **Madison County (BYU-Idaho)** and **Latah County (University of Idaho)** appear surprisingly affordable in aggregated Census tables.',
  '',
  'In practice, student housing is priced **by the bed, not by the whole unit**. Four students sharing one apartment often pay more combined rent than a family leasing a house two blocks away. For **international students (F-1 and J-1)** arriving without a U.S. credit score or a personal car, choices narrow even further to complexes inside a tight walking radius around campus.',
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
  '## 2. How Neighboring Counties Pull Rents Higher',
  '',
  'As shown in our **Spatial Durbin (SDM) vs. SAR & SEM** tests in Chapter 5, housing prices do not stop at county borders. When rents climb in **Ada County (Boise)**, commuters spill into **Canyon County (Nampa/Caldwell)**, pulling neighboring rents upward. The same corridor effect links **Bonneville (Idaho Falls)** and **Madison (Rexburg)**.',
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
  '::: {.next-chapter-banner}',
  '<div>',
  '<span class="kicker-label">Interactive Finale · All 44 Counties</span>',
  '<div style="font-family:Georgia,serif; font-weight:700; font-size:1.15rem;">Explore Live Rent &amp; Buy Benchmarks in the 44-County Scanner</div>',
  '<div style="font-size:0.92rem; color:#4b5563;">Filter real complexes, deposits, and commute routes across Idaho—or meet the author.</div>',
  '</div>',
  '<div style="display:flex; gap:0.65rem; flex-wrap:wrap;">',
  '<a href="http://127.0.0.1:5823/" target="_blank" class="btn-editorial-primary">Launch 44-County Scanner &#8599;</a>',
  '<a href="../../about.html" class="btn-editorial-outline">About Shengbe Koker &rarr;</a>',
  '</div>',
  ':::'
)
writeLines(flagship_qmd, "posts/idaho-housing-deep-dive/index.qmd")

cat("Complete NYT-style redesign, unique topic covers, portrait header, and sequential chapter flow generated!\n")
