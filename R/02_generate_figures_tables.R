# ============================================================
# 02_generate_figures_tables.R
# ============================================================
# Reads the modelling outputs produced by 01_estimate_models.R and
# generates all manuscript figures and tables:
#
#   Main text:   Figure 1, Table 1, Table 2
#   Supplementary: Figures S1-S11, Tables S1-S4
#
# Run from the repository root, AFTER 01_estimate_models.R:
#   source("R/02_generate_figures_tables.R")
# ============================================================

library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(scales)
library(stringr)
library(flextable)
library(officer)
library(tibble)
library(ggrepel)

# Resolve flextable / ggplot2 / other namespace conflicts
font    <- flextable::font
color   <- flextable::color
bold    <- flextable::bold
bg      <- flextable::bg
border  <- flextable::border
align   <- flextable::align
width   <- flextable::width

outdir_desc <- "output/descriptives/"
outdir_bma  <- "output/BMA/"
dir.create(outdir_desc, recursive = TRUE, showWarnings = FALSE)

# ── Load modelling outputs from 01_estimate_models.R ──────────────────────────
bma <- readRDS(paste0(outdir_bma, "bma_results.rds"))
list2env(bma, envir = .GlobalEnv)

cat("Loaded modelling outputs from output/BMA/bma_results.rds\n")
cat(sprintf("  %d voivodeship-year observations across %d ICD-10 subgroups\n",
            nrow(df_raw), length(icd_order)))

# ── Shared style ──────────────────────────────────────────────────────────────
COL_HEADER <- "#1B3A5C"
COL_WOJ    <- "#94a3b8"
COL_REF    <- "#e63946"
COL_POS    <- "#FADADD"
COL_NEG    <- "#D6EAF8"
COL_STRIPE <- "#F7FAFC"
FONT       <- "Arial"
thin       <- fp_border(color = "#AABCCE", width = 0.5)
thick      <- fp_border(color = "#1B3A5C", width = 1.5)
label_k    <- label_number(scale_cut = cut_short_scale(), accuracy = 0.1)

# scales::breaks_pretty(n) is only a SUGGESTION — R's pretty() algorithm can
# return 5-6 ticks on awkward ranges, which is what caused legend overlap on
# most cartograms in Figure 1 / Figure S2. This guarantees exactly 3 ticks
# (min, midpoint, max) every time, regardless of the data range.
breaks_3 <- function(limits) {
  c(limits[1], mean(limits), limits[2])
}

# Long figure titles (esp. S1/S2 full descriptive captions) can exceed the
# device width and get clipped at the right edge instead of wrapping.
# This forces a manual line break near the midpoint so the title always
# fits within the image regardless of exact string length.
wrap_title <- function(txt, width = 95) {
  paste(strwrap(txt, width = width), collapse = "\n")
}

# ── Shared themes ─────────────────────────────────────────────────────────────
# ── Shared themes ─────────────────────────────────────────────────────────────
theme_npj_map <- function(subtitle_size = 6, legend_text_size = 5,
                           legend_key_width = 0.65, legend_key_height = 0.22) {
  theme_void(base_family = FONT) +
    theme(
      plot.subtitle     = element_text(size = subtitle_size, face = "bold",
                                       colour = COL_HEADER, hjust = 0.5,
                                       margin = margin(b = 1)),
      legend.position   = "bottom",
      legend.direction  = "horizontal",
      legend.title      = element_blank(),
      legend.text       = element_text(size = legend_text_size, family = FONT,
                                       margin = margin(t = 2.5)),
      legend.key.height = unit(legend_key_height, "cm"),
      legend.key.width  = unit(legend_key_width, "cm"),
      legend.margin     = margin(0, 0, 0, 0),
      legend.box.margin = margin(-3, 0, 0, 0),
      plot.margin       = margin(1, 1, 3, 1)
    )
}

theme_npj_panel <- function() {
  theme_bw(base_family = FONT, base_size = 6) +
    theme(
      strip.background  = element_rect(fill = COL_HEADER, colour = NA),
      strip.text        = element_text(colour = "white", face = "bold",
                                       size = 6, margin = margin(3, 3, 3, 3)),
      panel.grid.minor  = element_blank(),
      panel.grid.major  = element_line(colour = "#e8edf2", linewidth = 0.3),
      panel.border      = element_rect(colour = "#AABCCE", linewidth = 0.4),
      axis.text         = element_text(size = 5, colour = "#333333"),
      axis.title        = element_text(size = 6, colour = "#333333"),
      axis.ticks        = element_line(linewidth = 0.3, colour = "#AABCCE"),
      legend.position   = "none",
      plot.margin       = margin(3, 3, 3, 3)
    )
}

# ── Flextable helper ──────────────────────────────────────────────────────────
ft_base_style <- function(ft) {
  ft %>%
    flextable::font(fontname = FONT, part = "all") %>%
    flextable::fontsize(size = 9, part = "body") %>%
    flextable::fontsize(size = 9.5, part = "header") %>%
    flextable::bold(part = "header") %>%
    flextable::color(color = "white", part = "header") %>%
    flextable::bg(bg = COL_HEADER, part = "header") %>%
    flextable::valign(valign = "center", part = "all") %>%
    flextable::border_remove() %>%
    flextable::border_outer(border = thick) %>%
    flextable::border_inner_h(border = thin, part = "body") %>%
    flextable::border_inner_v(border = thin, part = "all") %>%
    flextable::hline(border = thick, part = "header")
}

save_portrait <- function(ft, path) {
  save_as_docx(ft, path = path,
               pr_section = prop_section(
                 page_size    = page_size(orient = "portrait",  width = 8.27,  height = 11.69),
                 page_margins = page_mar(top = 0.75, bottom = 0.75, left = 0.75, right = 0.75)
               ))
}

save_landscape <- function(ft, path) {
  save_as_docx(ft, path = path,
               pr_section = prop_section(
                 page_size    = page_size(orient = "landscape", width = 11.69, height = 8.27),
                 page_margins = page_mar(top = 0.75, bottom = 0.75, left = 0.75, right = 0.75)
               ))
}

# ============================================================

# 3. FIGURE 1 — INCIDENCE MAPS  [df_raw]
# 183 x 120 mm, 300 dpi
# ============================================================

df_gg_inc <- df_raw %>%
  mutate(CASES = observed / pop_total * 1e5) %>%
  filter(YEAR != "total") %>%
  group_by(icd10, WOJ) %>%
  summarise(CASES = mean(CASES, na.rm = TRUE), .groups = "drop") %>%
  left_join(icd_df, by = c("icd10" = "icd_dict")) %>%
  left_join(woj_spdf, by = c("WOJ" = "JPT_NAZWA_")) %>%
  st_as_sf() %>%
  mutate(icd_lab = factor(icd_lab, levels = icd_order))

inc_plots <- lapply(icd_order, function(icd) {
  d <- df_gg_inc %>% filter(icd_lab == icd)
  ggplot(d) +
    geom_sf(aes(fill = CASES), colour = "white", linewidth = 0.2) +
    scale_fill_distiller(palette = "RdYlBu", direction = -1, labels = label_k,
                         breaks = breaks_3,
                         guide = guide_colorbar(barwidth = 4.5, barheight = 0.28)) +
    labs(subtitle = icd) +
    theme_npj_map(subtitle_size = 6, legend_text_size = 5.5,
                  legend_key_width = 0.85, legend_key_height = 0.24)
})
n_pad <- 8 - length(inc_plots)
if (n_pad > 0) inc_plots <- c(inc_plots, rep(list(plot_spacer()), n_pad))

fig1 <- wrap_plots(inc_plots, ncol = 4) +
  plot_annotation(
    title   = wrap_title("Figure 1. Regional variation in mean annual incidence rates of upper respiratory tract infection (URTI) subgroups across Polish voivodeships, 2015\u20132019"),
    caption = "Rates averaged across 2015-2019. Colour scale: blue = lower, red = higher. Values \u22651,000 abbreviated (K).",
    theme   = theme(
      plot.title   = element_text(size = 7, face = "bold", family = FONT,
                                  colour = COL_HEADER, margin = margin(b = 3),
                                  lineheight = 1.15),
      plot.caption = element_text(size = 6, family = FONT, colour = "#555555",
                                  hjust = 0, margin = margin(t = 3))
    )
  )

ggsave(paste0(outdir_desc, "Figure1_incidence_maps.png"),
       fig1, width = 18.3, height = 12, units = "cm", dpi = 300, bg = "white")
cat("Saved: Figure1_incidence_maps.png\n")

# ============================================================
# 4. FIGURE S1 — SIR TEMPORAL TRENDS  [df]
# 183 x 120 mm, 300 dpi
# ============================================================

df_plot <- df %>%
  filter(YEAR != "total") %>%
  mutate(YEAR = as.integer(as.character(YEAR))) %>%
  left_join(icd_df, by = c("icd10" = "icd_dict")) %>%
  filter(!is.na(icd_lab)) %>%
  mutate(icd_lab = factor(icd_lab, levels = icd_order))

df_summary <- df_plot %>%
  group_by(icd_lab, YEAR) %>%
  summarise(
    mean_sir = mean(SMR, na.rm = TRUE),
    se       = sd(SMR, na.rm = TRUE) / sqrt(sum(!is.na(SMR))),
    lo95     = mean_sir - 1.96 * se,
    hi95     = mean_sir + 1.96 * se,
    .groups  = "drop"
  )

figS1_trends <- ggplot() +
  geom_line(data = df_plot,
            aes(x = YEAR, y = SMR, group = WOJ),
            colour = COL_WOJ, linewidth = 0.25, alpha = 0.45) +
  geom_ribbon(data = df_summary,
              aes(x = YEAR, ymin = lo95, ymax = hi95),
              fill = COL_HEADER, alpha = 0.15) +
  geom_line(data = df_summary,
            aes(x = YEAR, y = mean_sir),
            colour = COL_HEADER, linewidth = 0.7) +
  geom_point(data = df_summary,
             aes(x = YEAR, y = mean_sir),
             colour = COL_HEADER, size = 1.2, shape = 19) +
  geom_hline(yintercept = 1, linetype = "dashed",
             colour = COL_REF, linewidth = 0.4) +
  facet_wrap(~ icd_lab, ncol = 4, scales = "free_y") +
  scale_x_continuous(breaks = 2015:2019) +
  labs(x = NULL, y = "Standardised Incidence Ratio (SIR)",
       caption = paste0(
         "Grey lines = individual voivodeships (n = 16). ",
         "Navy line = national mean SIR ± 95% CI. ",
         "Red dashed = SIR 1.0. ",
         "Year-specific national rates used as reference."
       )) +
  theme_npj_panel() +
  theme(legend.position = "none",
        plot.caption = element_text(size = 5.5, colour = "#555555",
                                    hjust = 0, margin = margin(t = 3),
                                    family = FONT))

ggsave(paste0(outdir_desc, "FigureS1_SIR_trends.png"),
       wrap_plots(figS1_trends) + plot_annotation(
         title = wrap_title("Figure S1. Temporal trends in standardized incidence ratios (SIRs) for upper respiratory tract infection subgroups across Polish voivodeships, 2015\u20132019"),
         theme = theme(plot.title = element_text(size = 7, face = "bold", family = FONT,
                                                  colour = COL_HEADER, margin = margin(b = 3),
                                                  lineheight = 1.15))
       ),
       width = 18.3, height = 13, units = "cm", dpi = 300, bg = "white")
cat("Saved: FigureS1_SIR_trends.png\n")

# ============================================================
# 5. FIGURE S2 — PREDICTOR MAPS  [df_raw, original scale]
# 183 x 170 mm, 300 dpi
# ============================================================

df_gg_map <- df_raw %>%
  dplyr::select(YEAR, WOJ, icd10,
                setdiff(vars$term, c("CASES", "observed", "YEAR"))) %>%
  pivot_longer(
    cols     = setdiff(vars$term, c("CASES", "observed", "YEAR")),
    names_to = "expl", values_to = "expl_val"
  ) %>%
  filter(icd10 == "TOTAL", YEAR != "total") %>%
  group_by(WOJ, expl) %>%
  summarise(expl_val = mean(expl_val, na.rm = TRUE), .groups = "drop") %>%
  left_join(labels_df_en %>% dplyr::select(term, short_lab, domain),
            by = c("expl" = "term")) %>%
  filter(!is.na(short_lab), !domain %in% c("Model term", "Demographics", "Outcome")) %>%
  left_join(woj_spdf, by = c("WOJ" = "JPT_NAZWA_")) %>%
  st_as_sf()

make_pred_map <- function(v) {
  d <- df_gg_map %>% filter(expl == v)
  ggplot(d) +
    geom_sf(aes(fill = expl_val), colour = "white", linewidth = 0.15) +
    scale_fill_distiller(palette = "RdYlBu", direction = -1, labels = label_k,
                         breaks = breaks_3,
                         guide = guide_colorbar(barwidth = 3.0, barheight = 0.20)) +
    labs(subtitle = unique(d$short_lab)) +
    theme_npj_map(subtitle_size = 5, legend_text_size = 4,
                  legend_key_width = 0.55, legend_key_height = 0.20)
}

present     <- unique(sf::st_drop_geometry(df_gg_map)$expl)
env_vars    <- intersect(c("FOREST","GREEN","RECR","TEMP","PM10","PM25","SO2","NO2","O3"), present)
sdem_vars   <- intersect(c("DENS","URB","PROP_OLD","PROP_SEX"), present)
seco_vars   <- intersect(c("PKB","INC","DINC","HIGH"), present)
health_vars <- intersect(c("DOCS","NURS","ENT_SIZE","CITY","RURAL"), present)

NCOL         <- 9
FIG_WIDTH_CM <- 18.3
LABEL_W_CM   <- 0.55                      # fixed absolute width for every side label
MAPS_W_CM    <- FIG_WIDTH_CM - LABEL_W_CM
LABEL_FRAC   <- LABEL_W_CM / FIG_WIDTH_CM # constant fraction -> identical absolute width per row
empty_plot   <- ggplot() + theme_void() + theme(plot.margin = margin(1, 1, 1, 1))

make_row <- function(v) {
  plots <- lapply(v, make_pred_map)
  n_pad <- ceiling(length(plots) / NCOL) * NCOL - length(plots)
  if (n_pad > 0) plots <- c(plots, rep(list(empty_plot), n_pad))
  wrap_plots(plots, ncol = NCOL) +
    plot_layout(ncol = NCOL, widths = rep(1, NCOL))   # force genuinely equal columns
}

make_side_label <- function(txt) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = txt, angle = 90,
             size = 2.2, fontface = "bold", colour = COL_HEADER, family = FONT) +
    xlim(0, 1) + ylim(0, 1) + theme_void() +
    theme(plot.margin = margin(0, 0, 0, 0))
}

attach_label <- function(lbl, row, lw = LABEL_FRAC) {
  (lbl | row) + plot_layout(widths = c(lw, 1 - lw))
}

figS2 <- (attach_label(make_side_label("Environmental"),          make_row(env_vars)) /
           attach_label(make_side_label("Socio-dem. &\nSocioec."), make_row(c(sdem_vars, seco_vars))) /
           attach_label(make_side_label("Healthcare\nresources"),  make_row(health_vars))) &
  theme(plot.margin = margin(2, 1, 2, 1))   # small top/bottom gap between rows

figS2 <- figS2 +
  plot_annotation(
    title   = wrap_title("Figure S2. Spatial distribution of demographic, socioeconomic, environmental and healthcare-related candidate predictors across Polish regions, 2015\u20132019"),
    caption = paste0("Values averaged across 2015-2019 on original measurement scale. ",
                     "Colour: blue = lower, red = higher. Values \u22651,000 abbreviated (K)."),
    theme   = theme(
      plot.title   = element_text(size = 7, face = "bold", family = FONT,
                                  colour = COL_HEADER, margin = margin(b = 3),
                                  lineheight = 1.15),
      plot.caption = element_text(size = 5.5, family = FONT, colour = "#555555",
                                  hjust = 0, margin = margin(t = 3)),
      plot.margin  = margin(5.5, 5.5, 5.5, 5.5)   # match Figure 1's default outer margin
    )
  )

# ── Dynamic height: coord_sf() locks true geographic aspect ratio.
#    At NCOL = 9, panel width is narrow, so the natural map height is much
#    smaller than a naive guess. Compute it from the shapefile bounding box
#    so each row is sized to its actual content instead of leaving the
#    panel empty (which previously showed up as large gaps between rows).
bbox_woj     <- sf::st_bbox(woj_spdf)
map_aspect   <- as.numeric((bbox_woj["ymax"] - bbox_woj["ymin"]) /
                            (bbox_woj["xmax"] - bbox_woj["xmin"]))   # height / width
panel_w_cm   <- MAPS_W_CM / NCOL
panel_h_cm   <- panel_w_cm * map_aspect
row_h_cm     <- panel_h_cm + 1.15          # + subtitle + legend + row-gap allowance
FIG_HEIGHT_CM <- 3 * row_h_cm + 1.7        # + 2-line title / caption / outer margin allowance

ggsave(paste0(outdir_desc, "FigureS2_predictor_maps.png"),
       figS2, width = FIG_WIDTH_CM, height = FIG_HEIGHT_CM, units = "cm",
       dpi = 300, bg = "white", device = "png")
cat(sprintf("Saved: FigureS2_predictor_maps.png (height = %.1f cm)\n", FIG_HEIGHT_CM))

# ============================================================
# 6. TABLE S1 — SIR DESCRIPTIVES
# ============================================================

df_sir_desc <- df %>%
  filter(YEAR != "total") %>%
  left_join(icd_df, by = c("icd10" = "icd_dict")) %>%
  filter(!is.na(icd_lab)) %>%
  mutate(icd_lab = factor(icd_lab, levels = icd_order)) %>%
  group_by(icd_lab) %>%
  summarise(
    `n obs`  = n(),
    Mean     = formatC(round(mean(SMR,   na.rm = TRUE), 3), format = "f", digits = 3),
    SD       = formatC(round(sd(SMR,     na.rm = TRUE), 3), format = "f", digits = 3),
    Min      = formatC(round(min(SMR,    na.rm = TRUE), 3), format = "f", digits = 3),
    Median   = formatC(round(median(SMR, na.rm = TRUE), 3), format = "f", digits = 3),
    Max      = formatC(round(max(SMR,    na.rm = TRUE), 3), format = "f", digits = 3),
    `CV (%)`  = formatC(round(sd(SMR, na.rm = TRUE) / mean(SMR, na.rm = TRUE) * 100, 1),
                        format = "f", digits = 1),
    .groups = "drop"
  ) %>%
  arrange(icd_lab) %>%
  rename(`ICD subgroup` = icd_lab)

ftS1 <- flextable(df_sir_desc) %>%
  ft_base_style() %>%
  { ft <- .
    rows <- seq(2, nrow(df_sir_desc), by = 2)
    if (length(rows) > 0) ft <- bg(ft, i = rows, bg = COL_STRIPE)
    ft } %>%
  align(align = "left",   j = "ICD subgroup", part = "all") %>%
  align(align = "center", j = c("n obs","Mean","SD","Min","Median","Max","CV (%)"), part = "all") %>%
  width(j = "ICD subgroup", width = 2.60) %>%
  width(j = "n obs",        width = 0.55) %>%
  width(j = "Mean",         width = 0.75) %>%
  width(j = "SD",           width = 0.65) %>%
  width(j = "Min",          width = 0.65) %>%
  width(j = "Median",       width = 0.75) %>%
  width(j = "Max",          width = 0.65) %>%
  width(j = "CV (%)",       width = 0.65) %>%
  add_footer_lines(paste0(
    "Notes. n = 80 per ICD subgroup (16 voivodeships × 5 years). ",
    "SIR = Standardised Incidence Ratio; year-specific national age-sex rates as reference. ",
    "CV = coefficient of variation (SD/Mean × 100). SD = standard deviation."
  )) %>%
  fontsize(size = 7.5, part = "footer") %>%
  font(fontname = FONT, part = "footer") %>%
  color(color = "#444444", part = "footer") %>%
  set_caption(caption = as_paragraph(
    as_chunk("Supplementary Table 1. ", props = fp_text(bold = TRUE,  font.size = 10, font.family = FONT)),
    as_chunk("Descriptive statistics of the SIR by URTI subgroup, Poland 2015-2019.",
             props = fp_text(bold = FALSE, font.size = 10, font.family = FONT))
  ))

save_portrait(ftS1, paste0(outdir_desc, "TableS1_SIR.docx"))
cat("Saved: TableS1_SIR.docx\n")

# ============================================================
# 7. TABLE S2 — PREDICTOR DESCRIPTIVES  [df_raw]
# ============================================================

df_tab_vars <- df_raw %>%
  dplyr::select(YEAR, WOJ, icd10,
                setdiff(vars$term, c("observed", "YEAR"))) %>%
  pivot_longer(
    cols      = setdiff(vars$term, c("observed", "YEAR")),
    names_to  = "expl", values_to = "expl_val"
  ) %>%
  left_join(vars %>% dplyr::select(term, full_lab, domain),
            by = c("expl" = "term")) %>%
  filter(YEAR != "total", !is.na(full_lab),
         !domain %in% c("Model term", "Outcome")) %>%
  group_by(full_lab, domain) %>%
  summarise(
    Mean   = round(mean(expl_val,   na.rm = TRUE), 2),
    SD     = round(sd(expl_val,     na.rm = TRUE), 2),
    Min    = round(min(expl_val,    na.rm = TRUE), 2),
    Median = round(median(expl_val, na.rm = TRUE), 2),
    Max    = round(max(expl_val,    na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  rename(Variable = full_lab, Domain = domain) %>%
  mutate(Domain = factor(Domain, levels = domain_order),
         across(c(Mean, SD, Min, Median, Max), ~formatC(., format = "f", digits = 2))) %>%
  arrange(Domain, Variable)

dv_s2     <- as.character(df_tab_vars$Domain)
breaks_s2 <- which(c(TRUE, dv_s2[-1] != dv_s2[-length(dv_s2)]))

ftS2 <- flextable(df_tab_vars) %>%
  ft_base_style() %>%
  { ft <- .
    if (length(breaks_s2) > 1)
      ft <- border(ft, i = breaks_s2[-1], border.top = thick, part = "body")
    ft } %>%
  { ft <- .
    for (i in seq_along(breaks_s2)) {
      s <- breaks_s2[i]
      e <- if (i < length(breaks_s2)) breaks_s2[i + 1] - 1 else nrow(df_tab_vars)
      rows <- seq(s, e)[seq_along(seq(s, e)) %% 2 == 0]
      if (length(rows) > 0) ft <- bg(ft, i = rows, bg = COL_STRIPE)
    }; ft } %>%
  align(align = "left",   j = c("Domain", "Variable"), part = "all") %>%
  align(align = "center", j = c("Mean","SD","Min","Median","Max"), part = "all") %>%
  width(j = "Domain",   width = 1.40) %>%
  width(j = "Variable", width = 2.60) %>%
  width(j = "Mean",     width = 0.75) %>%
  width(j = "SD",       width = 0.65) %>%
  width(j = "Min",      width = 0.65) %>%
  width(j = "Median",   width = 0.75) %>%
  width(j = "Max",      width = 0.65) %>%
  add_footer_lines(paste0(
    "Notes. Statistics across all voivodeship-year observations (n = 80). ",
    "Values on original measurement scale. SD = standard deviation."
  )) %>%
  fontsize(size = 7.5, part = "footer") %>%
  font(fontname = FONT, part = "footer") %>%
  color(color = "#444444", part = "footer") %>%
  set_caption(caption = as_paragraph(
    as_chunk("Supplementary Table 2. ", props = fp_text(bold = TRUE,  font.size = 10, font.family = FONT)),
    as_chunk("Descriptive statistics for regional predictors, Poland 2015-2019.",
             props = fp_text(bold = FALSE, font.size = 10, font.family = FONT))
  ))

save_portrait(ftS2, paste0(outdir_desc, "TableS2_predictors.docx"))
cat("Saved: TableS2_predictors.docx\n")

# ============================================================

# 9. TABLE 1 — CROSS-ICD PIVOT (main text, landscape)
#    Variables with FDR <= min(fdr_thresholds) in >= 1 ICD
#    BAS only; stability symbols † ‡ appended to RR
# ============================================================

icd_short <- c(
  "Otitis media"                = "Otitis\nmedia",
  "Indeterminate URTIs"         = "Indeterm.\nURTIs",
  "Sinusitis"                   = "Sinusitis",
  "Pharyngitis and tonsillitis" = "Pharyngitis/\ntonsillitis",
  "Laryngitis and tracheitis"   = "Laryngitis/\ntracheitis",
  "Influenza"                   = "Influenza",
  "Total URTIs"                 = "Total\nURTIs"
)

tab1_sum <- bas_main %>%
  group_by(vars_lab, domain) %>%
  summarise(
    n        = n_distinct(icd10[is_main]),
    pip_bas  = paste0(formatC(mean(probne0, na.rm = TRUE) * 100,
                              digits = 1, format = "f"), "%"),
    mean_rr  = formatC(mean(postmean_rr, na.rm = TRUE), digits = 3, format = "f"),
    consist  = if_else(n_distinct(sign(postmean_rr - 1)) == 1, "Yes", "No"),
    agg_mark = agg_rr_marker(stability),
    .groups  = "drop"
  ) %>%
  arrange(desc(n), desc(as.numeric(sub("%", "", pip_bas))))

# ICD-specific RR cells with stability marker
tab1_rr_w <- bas_main %>%
  mutate(
    cell = fmt_rr_ci(postmean_rr, lci95_rr, uci95_rr,
                     marker     = rr_flag,     # † sign-instability, ‡ collinearity-like
                     sig        = sig,
                     show_ci    = show_ci_main,
                     show_stars = FALSE)
  ) %>%
  dplyr::select(vars_lab, icd10, cell) %>%
  pivot_wider(names_from = icd10, values_from = cell) %>%
  { for (icd in icd_order) if (!icd %in% names(.)) .[[icd]] <- NA_character_; . } %>%
  dplyr::select(vars_lab, any_of(icd_order))

tab1_rr_n <- bas_main %>%
  dplyr::select(vars_lab, icd10, postmean_rr) %>%
  pivot_wider(names_from = icd10, values_from = postmean_rr) %>%
  { for (icd in icd_order) if (!icd %in% names(.)) .[[icd]] <- NA_real_; . } %>%
  dplyr::select(vars_lab, any_of(icd_order))

tab1_wide <- tab1_sum %>%
  left_join(tab1_rr_w, by = "vars_lab") %>%
  rename(Predictor = vars_lab, Domain = domain,
         `n ICDs`  = n, `Mean PIP BAS` = pip_bas,
         `Mean RR BAS` = mean_rr, Consistent = consist)

tab1_num  <- tab1_sum %>% left_join(tab1_rr_n, by = "vars_lab")
icd_cols  <- intersect(icd_order, names(tab1_wide))

ft1 <- flextable(tab1_wide %>% dplyr::select(-agg_mark)) %>%
  set_header_labels(`Predictor` = "Predictor (unit of increase)") %>%
  { ft <- .; for (col in icd_cols)
    ft <- set_header_labels(ft, values = setNames(list(icd_short[col]), col)); ft } %>%
  # ICD cell colours: red = RR > 1, blue = RR < 1
  { ft <- .
    for (col in icd_cols) {
      rn  <- tab1_num[[col]]
      ip  <- which(!is.na(rn) & rn > 1)
      in_ <- which(!is.na(rn) & rn < 1)
      if (length(ip)  > 0) ft <- bg(ft, i = ip,  j = col, bg = COL_POS)
      if (length(in_) > 0) ft <- bg(ft, i = in_, j = col, bg = COL_NEG)
    }; ft } %>%
  # Consistent column colour
  { ft <- .
    iy  <- which(tab1_wide$Consistent == "Yes")
    in_ <- which(tab1_wide$Consistent == "No")
    if (length(iy)  > 0) { ft <- color(ft, i = iy,  j = "Consistent", color = "#1A7A4A")
                            ft <- bold(ft,  i = iy,  j = "Consistent", bold = TRUE) }
    if (length(in_) > 0)   ft <- color(ft, i = in_, j = "Consistent", color = "#C0392B")
    ft } %>%
  # No domain borders — rows sorted by PIP
  { ft <- . ; ft } %>%
  ft_base_style() %>%
  align(align = "left",   j = c("Predictor", "Domain"), part = "all") %>%
  align(align = "center", j = c("n ICDs","Mean PIP BAS","Mean RR BAS","Consistent"), part = "all") %>%
  align(align = "center", j = icd_cols, part = "all") %>%
  width(j = "Predictor",     width = 2.60) %>%
  width(j = "Domain",        width = 1.30) %>%
  width(j = "n ICDs",        width = 0.35) %>%
  width(j = "Mean PIP BAS",  width = 0.65) %>%
  width(j = "Mean RR BAS",   width = 0.80) %>%
  width(j = "Consistent",    width = 0.65) %>%
  { ft <- .; for (col in icd_cols) ft <- width(ft, j = col, width = 0.88); ft } %>%
  add_footer_lines(paste0(
    "Notes. Primary model: weighted Gaussian BMA on log(SMR); weights = expected counts. ",
    "Variables with Bayesian FDR \u2264 ", min(fdr_thresholds) * 100,
    "% in \u22651 ICD (Newton et al. 2004). ",
    "n ICDs = subgroups meeting FDR threshold. Mean PIP BAS = mean posterior inclusion probability. ",
    "Mean RR BAS = mean rate ratio (log-scale: 10% increase; linear: unit shown). ",
    if (show_ci_main) "RR shown with 95% posterior CI. " else "",
    "Consistent: green Yes = consistent direction; red No = inconsistent. ",
    "Red cell = RR\u202f>\u202f1; blue = RR\u202f<\u202f1; blank = not primary. ",
    "\u2020 = sign-instability; \u2021 = collinearity-like (stability diagnostics)."
  )) %>%
  fontsize(size = 7.5, part = "footer") %>%
  font(fontname = FONT, part = "footer") %>%
  color(color = "#444444", part = "footer") %>%
  set_caption(caption = as_paragraph(
    as_chunk("Table 1. ", props = fp_text(bold = TRUE,  font.size = 10, font.family = FONT)),
    as_chunk(paste0("Cross-ICD summary of primary BMA findings (Bayesian FDR \u2264 ",
                    min(fdr_thresholds) * 100, "%), URTI incidence Poland 2015\u20132019."),
             props = fp_text(bold = FALSE, font.size = 10, font.family = FONT))
  ))

save_landscape(ft1, paste0(outdir_bma, "Table1_BMA_summary.docx"))
cat("Saved: Table1_BMA_summary.docx\n")

# ============================================================
# 10. TABLE 2 — DIRECTION OF PRIMARY BMA ASSOCIATIONS BY VARIABLE
#     AND ICD CATEGORY TYPE (main text, portrait)
#     Highlights the urban-capacity pattern: which variables are
#     negative for diagnostically specific conditions and positive
#     for non-specific URTI categories (or other directional patterns).
# ============================================================

icd_type_t2 <- c(
  H65_H66     = "specific",
  J01         = "specific",
  J02_J03     = "specific",
  J04_J05     = "specific",
  J09_J10_J11 = "specific",
  J00_J06     = "non-specific",
  TOTAL       = "non-specific"
)

icd_labels_t2 <- c(
  H65_H66     = "Otitis media",
  J01         = "Sinusitis",
  J02_J03     = "Pharyngitis/tonsillitis",
  J04_J05     = "Laryngitis/tracheitis",
  J09_J10_J11 = "Influenza",
  J00_J06     = "Indeterminate URTIs",
  TOTAL       = "Total URTIs"
)

domain_labels_t2 <- c(
  PKB   = "Socioeconomics", INC   = "Socioeconomics",
  SO2   = "Air pollution",  PM25  = "Air pollution",  O3 = "Air pollution",
  DOCS  = "Healthcare",     NURS  = "Healthcare",
  CITY  = "Healthcare",     RURAL = "Healthcare",
  TEMP  = "Climate",
  GREEN = "Land use",       RECR  = "Land use",       FOREST = "Land use",
  HIGH  = "Education",
  URB   = "Demography",     DENS  = "Demography"
)

var_labels_t2 <- c(
  PKB   = "GDP per capita",        INC   = "Gross earnings",
  SO2   = "SO\u2082 concentration", PM25  = "PM2.5 concentration",
  O3    = "Ozone concentration",
  DOCS  = "Physicians density",    NURS  = "Nurses density",
  CITY  = "Urban PC practices",    RURAL = "Rural PC practices",
  TEMP  = "Mean temperature",
  GREEN = "Green space",           RECR  = "Recreational areas",
  FOREST= "Forest cover",
  HIGH  = "Higher education",
  URB   = "Urban population",      DENS  = "Population density"
)

pattern_override_t2 <- c(
  PKB   = "Urban-capacity",
  INC   = "Opposing (vs GDP)",
  SO2   = "Opposing (specific vs non-specific)",
  PM25  = "Weak / inconsistent",
  O3    = "Context-dependent",
  DOCS  = "Urban-capacity",
  NURS  = "Opposing (detection vs prevention)",
  CITY  = "Urban-capacity",
  RURAL = "Context-dependent",
  TEMP  = "Consistent positive (ecological)",
  GREEN = "Urban-context proxy",
  RECR  = "Urban-context proxy",
  FOREST= "Mostly negative",
  HIGH  = "Consistent positive (specific)",
  URB   = "Context-dependent",
  DENS  = "Context-dependent"
)

pat_col_t2 <- c(
  "Urban-capacity"                        = "#D6EAF8",
  "Opposing (specific vs non-specific)"   = "#EBF5FB",
  "Opposing (detection vs prevention)"    = "#EBF5FB",
  "Opposing (vs GDP)"                     = "#EBF5FB",
  "Urban-context proxy"                   = "#EAF4FB",
  "Consistent positive (ecological)"      = "#FADADD",
  "Consistent positive (specific)"        = "#FADADD",
  "Mostly negative"                       = "#D6EAF8",
  "Weak / inconsistent"                   = "#F4F6F7",
  "Context-dependent"                     = "#F4F6F7"
)

dom_bg_t2 <- c(
  "Air pollution"  = "#FDFEFE",
  "Climate"        = "#F8F9FA",
  "Demography"     = "#FDFEFE",
  "Education"      = "#F8F9FA",
  "Healthcare"     = "#FDFEFE",
  "Land use"       = "#F8F9FA",
  "Socioeconomics" = "#FDFEFE"
)

tab2_raw <- bas_main %>%
  mutate(
    direction = ifelse(postmean > 0, "pos", "neg"),
    icd_type  = icd_type_t2[icd10_orig],
    icd_label = icd_labels_t2[icd10_orig]
  ) %>%
  group_by(vars_orig, icd_type, direction) %>%
  summarise(icds = paste(icd_label, collapse = "; "), n = n(), .groups = "drop") %>%
  pivot_wider(
    names_from  = c(icd_type, direction),
    values_from = c(n, icds),
    values_fill = list(n = 0, icds = "\u2014")
  ) %>%
  { df <- .
    for (col in c("n_specific_neg","n_specific_pos",
                  "n_non-specific_neg","n_non-specific_pos",
                  "icds_specific_neg","icds_specific_pos",
                  "icds_non-specific_neg","icds_non-specific_pos")) {
      if (!col %in% names(df)) df[[col]] <- if (grepl("^n_", col)) 0L else "\u2014"
    }
    df
  } %>%
  mutate(
    Domain   = domain_labels_t2[vars_orig],
    Variable = var_labels_t2[vars_orig],
    Pattern  = pattern_override_t2[vars_orig],
    `Spec_neg`     = ifelse(`n_specific_neg`        > 0, icds_specific_neg,         "\u2014"),
    `Spec_pos`     = ifelse(`n_specific_pos`        > 0, `icds_specific_pos`,        "\u2014"),
    `Nonspec_neg`  = ifelse(`n_non-specific_neg`    > 0, `icds_non-specific_neg`,    "\u2014"),
    `Nonspec_pos`  = ifelse(`n_non-specific_pos`    > 0, `icds_non-specific_pos`,    "\u2014")
  ) %>%
  arrange(Domain, Variable) %>%
  dplyr::select(Domain, Variable, Pattern, Spec_neg, Spec_pos, Nonspec_neg, Nonspec_pos)

dom_breaks_t2 <- which(!duplicated(tab2_raw$Domain))

ft2 <- flextable(tab2_raw) %>%
  { ft <- .
    for (dom in names(dom_bg_t2)) {
      rows <- which(tab2_raw$Domain == dom)
      if (length(rows) > 0) ft <- bg(ft, i = rows, bg = dom_bg_t2[dom])
    }
    ft
  } %>%
  { ft <- .
    for (pat in names(pat_col_t2)) {
      rows <- which(tab2_raw$Pattern == pat)
      if (length(rows) > 0) ft <- bg(ft, i = rows, j = "Pattern", bg = pat_col_t2[pat])
    }
    ft
  } %>%
  bg(j = "Spec_neg",    bg = "#D6EAF8") %>%
  bg(j = "Nonspec_neg", bg = "#D6EAF8") %>%
  bg(j = "Spec_pos",    bg = "#FADADD") %>%
  bg(j = "Nonspec_pos", bg = "#FADADD") %>%
  { ft <- .
    for (j_name in c("Spec_neg", "Spec_pos", "Nonspec_neg", "Nonspec_pos")) {
      rows_na <- which(tab2_raw[[j_name]] == "\u2014")
      if (length(rows_na) > 0) ft <- bg(ft, i = rows_na, j = j_name, bg = "white")
    }
    ft
  } %>%
  bold(j = "Pattern", part = "body") %>%
  { ft <- .
    if (length(dom_breaks_t2) > 1)
      ft <- border(ft, i = dom_breaks_t2[-1], border.top = thick, part = "body")
    ft
  } %>%
  set_header_labels(
    Spec_neg    = "Specific diagnoses\n(negative, RR < 1)",
    Spec_pos    = "Specific diagnoses\n(positive, RR > 1)",
    Nonspec_neg = "Non-specific\n(negative, RR < 1)",
    Nonspec_pos = "Non-specific\n(positive, RR > 1)"
  ) %>%
  ft_base_style() %>%
  align(j = c("Domain", "Variable"), align = "left",   part = "all") %>%
  align(j = "Pattern",               align = "center", part = "all") %>%
  align(j = c("Spec_neg", "Spec_pos", "Nonspec_neg", "Nonspec_pos"),
        align = "left", part = "all") %>%
  width(j = "Domain",   width = 1.10) %>%
  width(j = "Variable", width = 1.45) %>%
  width(j = "Pattern",  width = 1.55) %>%
  width(j = c("Spec_neg", "Spec_pos", "Nonspec_neg", "Nonspec_pos"), width = 1.45) %>%
  add_footer_lines(paste0(
    "Notes. Negative association denotes RR < 1; positive association denotes RR > 1. ",
    "Dash indicates no primary association at Bayesian FDR \u2264 10%. ",
    "Specific diagnoses comprise otitis media (H65\u2013H66), sinusitis (J01), pharyngitis/tonsillitis (J02\u2013J03), ",
    "laryngitis/tracheitis (J04\u2013J05), influenza (J09\u2013J11). ",
    "Non-specific categories comprise indeterminate URTIs (J00\u2013J06) and total URTIs. ",
    "Pattern definitions \u2014 ",
    "Urban-capacity: variable linked to urbanisation and healthcare capacity, typically negative for diagnostically specific conditions and positive for non-specific URTI categories; ",
    "Urban-context proxy: variable correlates strongly with urban density (r \u2265 0.60) and associations likely reflect urban context rather than direct exposure effects; ",
    "Consistent positive (ecological): all associations positive, consistent with geographic rather than biological confounding; ",
    "Opposing (specific vs non-specific): direction reverses systematically between specific and non-specific ICD categories; ",
    "Opposing (detection vs prevention): negative for influenza (prevention mechanism) but positive for otitis media (detection/coding mechanism); ",
    "Opposing (vs GDP): directional pattern differs from GDP despite high inter-correlation (r = 0.89), suggesting distinct mechanisms within shared socioeconomic variance. ",
    "Patterns highlight the divergence between biological risk and healthcare registration processes as determinants of coded URTI incidence."
  )) %>%
  fontsize(size = 7, part = "footer") %>%
  font(fontname = FONT, part = "footer") %>%
  color(color = "#444444", part = "footer") %>%
  set_caption(caption = as_paragraph(
    as_chunk(
      paste0("Table 2. Direction of primary BMA associations by variable and ICD category type, ",
             "highlighting differences between specific and non-specific URTI categories."),
      props = fp_text(bold = TRUE, font.size = 10, font.family = FONT)
    )
  ))

save_portrait(ft2, paste0(outdir_bma, "Table2_direction_patterns.docx"))
cat("Saved: Table2_direction_patterns.docx\n")

# ============================================================
# 11. TABLE S3 — FULL RESULTS (supplementary, portrait)
#     All PIP >= pip_supplementary; BAS + BMS + ΔPIP + CI
#     Bold navy Variable = primary; gold = high-confidence
# ============================================================

tab_s3 <- bas_s3 %>%
  arrange(icd10, desc(probne0)) %>%
  transmute(
    `ICD subgroup` = as.character(icd10),
    Variable       = vars_lab,
    Domain         = as.character(domain),
    `PIP BAS`      = paste0(formatC(probne0     * 100, digits = 1, format = "f"), "%"),
    `PIP BMS`      = paste0(formatC(PIP_BMS     * 100, digits = 1, format = "f"), "%"),
    dPIP           = paste0(formatC(delta_pip   * 100, digits = 1, format = "f"), "%"),
    `RR BAS` = if (show_ci_supp)
      paste0(formatC(postmean_rr, digits = 3, format = "f"), rr_flag,
             " (", formatC(lci95_rr, digits = 3, format = "f"),
             "\u2013", formatC(uci95_rr, digits = 3, format = "f"), ")")
    else
      paste0(formatC(postmean_rr, digits = 3, format = "f"), rr_flag),
    `RR BMS`       = ifelse(is.na(postmean_bms_rr), "-",
                            formatC(postmean_bms_rr, digits = 3, format = "f")),
    FDR            = fdr_label,
    `P(+|incl.)`   = ifelse(is.na(p_pos_cond), "-",
                             paste0(formatC(p_pos_cond * 100, digits = 0, format = "f"), "%")),
    `Sign stab.`   = ifelse(is.na(sign_stab), "-",
                             paste0(formatC(sign_stab   * 100, digits = 0, format = "f"), "%")),
    `Marg. RR`     = ifelse(is.na(marg_rr), "-",
                             paste0(formatC(marg_rr,  digits = 3, format = "f"),
                                    " (", formatC(marg_lci, digits = 3, format = "f"),
                                    "–", formatC(marg_uci, digits = 3, format = "f"), ")")),
    .rr_num        = postmean_rr,
    .stab_type     = stab_type_val,
    .hc            = high_confidence,
    .is_primary    = finding == "primary"
  )

disp_s3 <- tab_s3 %>%
  dplyr::select(-`.rr_num`, -`.stab_type`, -`.hc`, -`.is_primary`) %>%
  mutate(`ICD subgroup` = { v <- `ICD subgroup`; v[duplicated(v)] <- ""; v })

icd_br_s3 <- which(disp_s3$`ICD subgroup` != "")

ftS3 <- flextable(disp_s3) %>%
  { ft <- .
    if (length(icd_br_s3) > 1)
      ft <- border(ft, i = icd_br_s3[-1], border.top = thick, part = "body")
    ft } %>%
  # No Variable colouring in S3 — FDR column carries that information
  { ft <- . ; ft } %>%
  # RR BAS colour
  { ft <- .
    rr <- tab_s3$.rr_num
    if (any(!is.na(rr) & rr > 1)) ft <- bg(ft, i = which(!is.na(rr) & rr > 1), j = "RR BAS", bg = COL_POS)
    if (any(!is.na(rr) & rr < 1)) ft <- bg(ft, i = which(!is.na(rr) & rr < 1), j = "RR BAS", bg = COL_NEG)
    ft } %>%
  # FDR colour
  { ft <- .
    fdr_vals <- disp_s3$FDR
      fdr_cols <- colorRampPalette(c("#1B3A5C", "#5B9BD5"))(length(fdr_thresholds))
      col_map  <- setNames(fdr_cols,
                           sprintf("\u2264%.0f%%", sort(fdr_thresholds) * 100))
    for (lab in names(col_map)) {
      idx <- which(fdr_vals == lab)
      if (length(idx) > 0) {
        ft <- color(ft, i = idx, j = "FDR", color = col_map[lab])
        ft <- bold(ft,  i = idx, j = "FDR", bold  = TRUE)
      }
    }; ft } %>%
  ft_base_style() %>%
  align(align = "left",
        j = c("ICD subgroup","Variable","Domain"), part = "all") %>%
  align(align = "center",
        j = c("PIP BAS","PIP BMS","dPIP","RR BAS","RR BMS",
               "FDR","P(+|incl.)","Sign stab."), part = "all") %>%
  align(align = "left", j = "Marg. RR", part = "all") %>%
  set_header_labels(dPIP = "\u0394PIP") %>%
  width(j = "ICD subgroup",  width = 1.30) %>%
  width(j = "Variable",      width = 2.00) %>%
  width(j = "Domain",        width = 1.10) %>%
  width(j = "PIP BAS",       width = 0.60) %>%
  width(j = "PIP BMS",       width = 0.60) %>%
  width(j = "dPIP",          width = 0.55) %>%
  width(j = "RR BAS",        width = 1.50) %>%
  width(j = "RR BMS",        width = 0.65) %>%
  width(j = "FDR",           width = 0.55) %>%
  width(j = "P(+|incl.)",    width = 0.60) %>%
  width(j = "Sign stab.",    width = 0.60) %>%
  width(j = "Marg. RR",      width = 1.10) %>%
  add_footer_lines(paste0(
    "Notes. All predictors with PIP\u202f\u2265\u202f", pip_supplementary,
    " (BAS). Bold navy Variable = primary finding (FDR \u2264 ",
    min(fdr_thresholds) * 100, "%). Gold bold = high-confidence (PIP \u2265 ",
    pip_high_confidence * 100, "%). ",
    "PIP BMS / \u0394PIP = method sensitivity (BMS sensitivity check). ",
    "RR = rate ratio with 95% posterior CI. ",
    "FDR: dark navy \u2264", min(fdr_thresholds) * 100,
    "%; blue \u2264", max(fdr_thresholds) * 100, "%. ",
    "Stability: Collin.-like = collinearity-like; Sign-instab. = sign-instability; ",
    "Spec.-sensitive = specification-sensitive; - = stable. ",
    "\u2020 = sign-instability; \u2021 = collinearity-like appended to RR. ",
    "P(+|incl.) = posterior prob. positive sign given inclusion; ",
    "Sign stab. = |P(+) - P(-)| across models covering ", sign_mass_threshold * 100, "% posterior mass. ",
    "Marg. RR = rate ratio from univariate model (log(SMR) ~ Xj + YEAR) with 95% CI."
  )) %>%
  fontsize(size = 7.5, part = "footer") %>%
  font(fontname = FONT, part = "footer") %>%
  color(color = "#444444", part = "footer") %>%
  set_caption(caption = as_paragraph(
    as_chunk("Supplementary Table 3. ",
             props = fp_text(bold = TRUE,  font.size = 10, font.family = FONT)),
    as_chunk("Full BMA results for regional predictors of URTI incidence, Poland 2015\u20132019.",
             props = fp_text(bold = FALSE, font.size = 10, font.family = FONT))
  ))

save_portrait(ftS3, paste0(outdir_bma, "TableS3_BMA_full.docx"))
cat("Saved: TableS3_BMA_full.docx\n")

# ============================================================
# 12. TABLE S4 — TOP-5 BMA MODEL REFITS PER ICD
# ============================================================

ft_list_s4 <- list()

for (icd in siatka) {
  bas_obj <- bas_mod_list[[icd]]
  if (is.null(bas_obj)) next

  icd_label <- icd_df$icd_lab[icd_df$icd_dict == icd]
  if (length(icd_label) == 0) icd_label <- icd

  topn  <- min(topn_heatmap_models, length(bas_obj$postprobs))
  ord   <- order(bas_obj$postprobs, decreasing = TRUE)
  sel   <- ord[seq_len(topn)]
  post  <- bas_obj$postprobs[sel]

  inc_mat <- which.matrix(bas_obj$which, bas_obj$n.vars)[sel, , drop = FALSE]
  nx <- length(bas_obj$namesx); p <- ncol(inc_mat)
  if (p == nx) colnames(inc_mat) <- norm_intercept(bas_obj$namesx) else
    colnames(inc_mat) <- c("(Intercept)", norm_intercept(bas_obj$namesx))[seq_len(p)]

  cum10  <- round(sum(post[seq_len(min(10,  topn))]) * 100, 1)
  cum50  <- round(sum(post[seq_len(min(50,  topn))]) * 100, 1)
  cumall <- round(sum(post) * 100, 1)

  term_list  <- apply(inc_mat, 1, function(row)
    setdiff(norm_intercept(colnames(inc_mat)[which(row == 1)]),
            c("(Intercept)", "YEAR")))
  model_sigs <- sort(tapply(post, sapply(term_list, paste, collapse = "+"), sum),
                     decreasing = TRUE)
  top5 <- head(model_sigs, topn_models_refit)

  yname  <- if (!is.null(bas_obj$y.name)) bas_obj$y.name else "y"
  dat_lm <- as.data.frame(cbind(bas_obj$Y, bas_obj$X))
  colnames(dat_lm) <- c(yname, bas_obj$namesx)

  term_sets <- lapply(names(top5), function(sig)
    if (sig == "") character(0) else str_split(sig, "\\+")[[1]])
  models <- lapply(term_sets, function(tv) {
    if (length(tv) == 0) return(NULL)
    tryCatch(lm(as.formula(paste(yname, "~", paste(tv, collapse = "+"))),
                data = dat_lm), error = function(e) NULL)
  })

  all_vars <- sort(unique(unlist(term_sets)))
  var_labs <- vapply(all_vars, function(v) {
    bl <- labels_df_en$short_lab[match(v, labels_df_en$term)]
    if (is.na(bl)) bl <- v
    if (v %in% to_log) paste0(bl, " (10%\u2191)")
    else if (v %in% names(effect_scales)) paste0(bl, " (+", effect_scales[v], ")")
    else paste0(bl, " (+1)")
  }, FUN.VALUE = character(1))

  # build text table + parallel numeric matrix for colouring
  var_domains <- vapply(all_vars, function(v) {
    d <- labels_df_en$domain[match(v, labels_df_en$term)]
    if (is.na(d)) "-" else as.character(d)
  }, FUN.VALUE = character(1))

  tbl_s4     <- data.frame(Variable = var_labs, Domain = var_domains,
                            stringsAsFactors = FALSE)
  tbl_s4_num <- data.frame(Variable = var_labs, Domain = var_domains,
                            stringsAsFactors = FALSE)

  for (j in seq_along(models)) {
    m        <- models[[j]]
    col_name <- sprintf("M%d\n(%.1f%%)", j, top5[j] * 100)
    if (is.null(m)) {
      tbl_s4[[col_name]]     <- ""
      tbl_s4_num[[col_name]] <- NA_real_
      next
    }
    ti      <- broom::tidy(m); ti$term <- norm_intercept(ti$term)
    tbl_s4[[col_name]] <- vapply(seq_along(all_vars), function(k) {
      v   <- all_vars[k]; hit <- ti[ti$term == v, ]
      if (nrow(hit) == 0) return("")
      rr_res <- coef_to_rr(hit$estimate[1], hit$std.error[1], v)
      if (is.na(rr_res$rr)) return("")
      rr_lci <- rr_res$rr - 1.96 * rr_res$rr_se
      rr_uci <- rr_res$rr + 1.96 * rr_res$rr_se
      paste0(sprintf("%.3f", rr_res$rr),
             stars_p(hit$p.value[1]),
             "\n(", sprintf("%.3f", rr_lci),
             "\u2013", sprintf("%.3f", rr_uci), ")")
    }, FUN.VALUE = character(1))
    tbl_s4_num[[col_name]] <- vapply(seq_along(all_vars), function(k) {
      v   <- all_vars[k]; hit <- ti[ti$term == v, ]
      if (nrow(hit) == 0) return(NA_real_)
      rr_res <- coef_to_rr(hit$estimate[1], hit$std.error[1], v)
      if (is.na(rr_res$rr)) return(NA_real_)
      rr_res$rr
    }, FUN.VALUE = numeric(1))
  }

  fit_stats <- lapply(models, function(m) {
    if (is.null(m)) return(list(r2 = NA, adjr2 = NA, n = NA))
    s <- summary(m); list(r2 = s$r.squared, adjr2 = s$adj.r.squared, n = nobs(m))
  })
  add_stat_row <- function(label, vals, fmt = "%.3f") {
    row <- data.frame(Variable = label, stringsAsFactors = FALSE)
    for (j in seq_along(vals)) {
      cn <- sprintf("M%d\n(%.1f%%)", j, top5[j] * 100)
      row[[cn]] <- if (is.na(vals[[j]])) "" else sprintf(fmt, vals[[j]])
    }; row
  }
  n_var_rows <- nrow(tbl_s4)  # number of variable rows before adding fit stats
  tbl_s4 <- bind_rows(
    tbl_s4,
    add_stat_row("R\u00b2",          lapply(fit_stats, `[[`, "r2")),
    add_stat_row("Adjusted R\u00b2", lapply(fit_stats, `[[`, "adjr2")),
    add_stat_row("n",                lapply(fit_stats, `[[`, "n"), fmt = "%d")
  )

  model_cols <- sprintf("M%d\n(%.1f%%)", seq_along(models), top5 * 100)

  ft_s4_i <- flextable(tbl_s4) %>%
    ft_base_style() %>%
    { ft <- .
      sr <- (nrow(tbl_s4) - 2):nrow(tbl_s4)
      border(ft, i = sr[1], border.top = thick, part = "body") } %>%
    # colour variable rows by RR direction per model column
    { ft <- .
      for (col in model_cols) {
        if (!col %in% names(tbl_s4_num)) next
        rr_col <- tbl_s4_num[[col]]
        ip  <- which(!is.na(rr_col) & rr_col > 1 & seq_along(rr_col) <= n_var_rows)
        in_ <- which(!is.na(rr_col) & rr_col < 1 & seq_along(rr_col) <= n_var_rows)
        if (length(ip)  > 0) ft <- bg(ft, i = ip,  j = col, bg = COL_POS)
        if (length(in_) > 0) ft <- bg(ft, i = in_, j = col, bg = COL_NEG)
      }
      # domain group borders
      dv <- tbl_s4$Domain[seq_len(n_var_rows)]
      br <- which(c(TRUE, dv[-1] != dv[-length(dv)]))
      if (length(br) > 1) ft <- border(ft, i = br[-1], border.top = thick, part = "body")
      ft } %>%
    align(align = "left",   j = c("Variable","Domain"), part = "all") %>%
    align(align = "center",
          j = setdiff(names(tbl_s4), c("Variable","Domain")), part = "all") %>%
    width(j = "Variable", width = 1.80) %>%
    width(j = "Domain",   width = 1.10) %>%
    { ft <- .; for (col in setdiff(names(tbl_s4), c("Variable","Domain")))
      ft <- width(ft, j = col, width = 0.90); ft } %>%
    add_footer_lines(paste0(
      icd_label,
      ". Top ", topn_models_refit,
      " unique model configurations by aggregated posterior mass. ",
      "Posterior coverage: top-10 = ", cum10, "%; top-50 = ", cum50,
      "%; top-", topn, " = ", cumall, "%. ",
      "RR from OLS refit on log(SMR) with 95% CI via delta method. ",
      "* p<0.05; ** p<0.01; *** p<0.001. ",
      "Red = RR\u202f>\u202f1; blue = RR\u202f<\u202f1."
    )) %>%
    fontsize(size = 7.5, part = "footer") %>%
    font(fontname = FONT, part = "footer") %>%
    color(color = "#444444", part = "footer")

  ft_list_s4[[icd]] <- ft_s4_i
}

doc_s4 <- read_docx()
for (icd in names(ft_list_s4)) {
  icd_label <- icd_df$icd_lab[icd_df$icd_dict == icd]
  if (length(icd_label) == 0) icd_label <- icd
  doc_s4 <- body_add_par(doc_s4,
                         paste0("Supplementary Table 4. Top-", topn_models_refit,
                                " BMA model refits \u2014 ", icd_label),
                         style = "heading 2")
  doc_s4 <- body_add_flextable(doc_s4, ft_list_s4[[icd]])
  doc_s4 <- body_add_par(doc_s4, "", style = "Normal")
}
print(doc_s4, target = paste0(outdir_bma, "TableS4_top5_models.docx"))
cat("Saved: TableS4_top5_models.docx\n")

# ============================================================
# 13. FIGURES S3-S9 — PIP BAR + TOP-500 HEATMAP, ONE PER ICD SUBGROUP
#     Iterates icd_order (7 subgroups incl. Total URTIs) so every
#     subgroup gets its own numbered supplementary figure.
# ============================================================

icd_dict_by_lab <- setNames(icd_df$icd_dict, icd_df$icd_lab)
fig_num_s3to9   <- setNames(3:9, icd_order)   # icd_order has exactly 7 entries

fig_slug <- function(lab) {
  lab %>% tolower() %>%
    gsub("[^a-z0-9]+", "_", .) %>%
    gsub("^_|_$", "", .)
}

for (icd_lab_i in icd_order) {

  icd <- icd_dict_by_lab[[icd_lab_i]]
  fig_n <- fig_num_s3to9[[icd_lab_i]]

  bas_obj <- bas_mod_list[[icd]]
  comb    <- results_list[[icd]]
  if (is.null(bas_obj) | is.null(comb)) {
    cat(sprintf("  SKIPPED Figure S%d (%s): no fitted model found\n", fig_n, icd_lab_i))
    next
  }

  icd_label <- icd_lab_i

  df_pip <- comb %>%
    filter(!grepl("^Intercept$|^\\(Intercept\\)$|^YEAR$|^WOJ$", vars_orig)) %>%
    mutate(
      short_lab = { sl <- labels_df_en$short_lab[match(vars_orig, labels_df_en$term)]
                    ifelse(is.na(sl), vars_orig, sl) },
      short_lab = factor(short_lab, levels = short_lab[order(probne0, decreasing = TRUE)]),
      direction = case_when(postmean_rr > 1 ~ "Positive",
                            postmean_rr < 1 ~ "Negative", TRUE ~ "Zero")
    )

  # Compute adaptive PIP cutoff per FDR threshold for this ICD
  # Sequential Bayesian FDR: add variables by descending PIP until
  # cumulative mean(1-PIP) > tau. The cutoff is the PIP of the last
  # variable selected — i.e. the minimum PIP in the selected set.
  pips_sorted <- sort(df_pip$probne0, decreasing = TRUE)
  fdr_pip_cuts <- sapply(sort(fdr_thresholds), function(tau) {
    selected <- character(0)
    cut <- NA_real_
    for (k in seq_along(pips_sorted)) {
      if (mean(1 - pips_sorted[seq_len(k)]) > tau) break
      cut <- pips_sorted[k]   # last PIP still inside FDR <= tau
    }
    cut  # minimum PIP of selected set = threshold line position
  })
  names(fdr_pip_cuts) <- sprintf("\u2264%.0f%%", sort(fdr_thresholds) * 100)

  # line styles per threshold
  fdr_line_cols  <- colorRampPalette(c("#1B3A5C", "#5B9BD5"))(length(fdr_thresholds))
  fdr_line_types <- c("solid", "dashed", "dotted")[seq_along(fdr_thresholds)]

  fdr_hlines <- data.frame(
    tau     = names(fdr_pip_cuts),
    pip_cut = fdr_pip_cuts,
    col     = fdr_line_cols,
    lty     = fdr_line_types,
    stringsAsFactors = FALSE
  ) %>% filter(!is.na(pip_cut))

  p_pip <- ggplot(df_pip, aes(x = short_lab, y = probne0, fill = direction)) +
    geom_col(width = 0.7) +
    # FDR threshold lines — one per threshold, drawn individually
    { lapply(seq_len(nrow(fdr_hlines)), function(i)
        geom_hline(yintercept = fdr_hlines$pip_cut[i],
                   colour     = fdr_hlines$col[i],
                   linetype   = fdr_hlines$lty[i],
                   linewidth  = 0.5)) } +
    scale_fill_manual(values = c(Positive="#C0392B",Negative="#2471A3",Zero="#AAB7B8"),
                      name = NULL) +
    scale_y_continuous(labels = percent_format(accuracy = 1),
                       limits = c(0, 1), expand = c(0, 0.02)) +
    labs(subtitle = paste0(
           paste(sapply(seq_len(nrow(fdr_hlines)), function(i)
             sprintf("%s line = FDR %s adaptive PIP cutoff",
                     c("Solid","Dashed","Dotted")[i], fdr_hlines$tau[i])),
             collapse = "; ")
         ),
         x = NULL, y = "Posterior inclusion probability (BAS)") +
    theme_npj_panel() +
    theme(axis.text.x     = element_text(angle = 45, hjust = 1, size = 5),
          legend.position = "right",
          legend.text     = element_text(size = 5.5, family = FONT),
          plot.subtitle   = element_text(size = 5, colour = "#555555"))

  topn    <- min(topn_heatmap_models, length(bas_obj$postprobs))
  ord     <- order(bas_obj$postprobs, decreasing = TRUE)[seq_len(topn)]
  post500 <- bas_obj$postprobs[ord]
  cumprob <- cumsum(post500)

  inc_mat <- which.matrix(bas_obj$which, bas_obj$n.vars)[ord, , drop = FALSE]
  nx <- length(bas_obj$namesx); p <- ncol(inc_mat)
  if (p == nx) colnames(inc_mat) <- bas_obj$namesx else
    colnames(inc_mat) <- c("(Intercept)", bas_obj$namesx)[seq_len(p)]
  inc_mat <- inc_mat[, !colnames(inc_mat) %in% c("(Intercept)","YEAR"), drop = FALSE]

  pip_order <- df_pip$vars_orig[order(df_pip$probne0, decreasing = TRUE)]
  pip_order <- intersect(pip_order, colnames(inc_mat))
  inc_mat   <- inc_mat[, pip_order, drop = FALSE]
  col_labs  <- labels_df_en$short_lab[match(colnames(inc_mat), labels_df_en$term)]
  col_labs  <- ifelse(is.na(col_labs), colnames(inc_mat), col_labs)
  colnames(inc_mat) <- col_labs

  a <- 10
  heat_df <- as.data.frame(inc_mat) %>%
    mutate(.rank = seq_len(nrow(.))) %>%
    pivot_longer(-.rank, names_to = "term", values_to = "inc") %>%
    mutate(term     = factor(term, levels = col_labs),
           term_idx = as.integer(term),
           xmin = term_idx - 0.5, xmax = term_idx + 0.5,
           ymin = log10(.rank - 0.49 + a), ymax = log10(.rank + 0.49 + a),
           inc_lab = factor(ifelse(inc == 1, "yes", "no"), levels = c("no","yes")))

  y_vals   <- c(1, 2, 5, 10, 20, 50, 100, 200, 500)
  y_vals   <- y_vals[y_vals <= topn]
  y_breaks <- log10(y_vals + a)
  cum_labs <- sprintf("%.1f%%", cumprob[y_vals] * 100)

  p_heat <- ggplot(heat_df) +
    geom_rect(aes(xmin=xmin,xmax=xmax,ymin=ymin,ymax=ymax,fill=inc_lab),
              colour="white", linewidth=0.15) +
    scale_fill_manual(values=c(no="grey95",yes=COL_HEADER),guide="none") +
    scale_x_continuous(breaks=seq_along(col_labs),labels=col_labs,expand=c(0,0)) +
    scale_y_continuous(
      limits   = c(log10(0.51+a), log10(topn+0.49+a)),
      breaks   = y_breaks, labels = y_vals, expand = c(0,0),
      sec.axis = dup_axis(name   = "Cumulative posterior mass",
                          breaks = y_breaks, labels = cum_labs)) +
    labs(x=NULL, y="Model rank (offset-log scale)",
         subtitle=sprintf("Top %d models (navy = included)", topn)) +
    theme_npj_panel() +
    theme(axis.text.x        = element_text(angle=45, hjust=1, size=4.5),
          axis.text.y        = element_text(size=5),
          axis.title.y.right = element_text(size=5.5, colour="#555555"),
          plot.subtitle      = element_text(size=5.5, colour="#555555"))

  # Lowercase the label but preserve the URTI acronym (tolower() would
  # otherwise turn "Indeterminate URTIs" into "indeterminate urtis").
  icd_label_lc <- gsub("URTI", "\u0001URTI\u0001", icd_label)
  icd_label_lc <- tolower(icd_label_lc)
  icd_label_lc <- gsub("\u0001urti\u0001", "URTI", icd_label_lc)

  fig_title <- sprintf(
    "Figure S%d. Bayesian model averaging results for %s: posterior inclusion probabilities and model space exploration.",
    fig_n, icd_label_lc
  )

  fig_sN <- p_pip / p_heat +
    plot_layout(heights=c(1,1.6)) +
    plot_annotation(
      title   = fig_title,
      caption = paste0(
        "Top: PIP from BAS. Red=positive, blue=negative. ",
        sprintf("Dashed = FDR\u2264%.0f%% threshold. ", min(fdr_thresholds)*100),
        "Bottom: inclusion in top-",topn," models. Navy=included. ",
        "Right axis = cumulative posterior mass. n=80."
      ),
      theme = theme(
        plot.title   = element_text(size = 7, face = "bold", family = FONT,
                                    colour = COL_HEADER, margin = margin(b = 3)),
        plot.caption = element_text(size = 5.5, family = FONT, colour = "#555555", hjust = 0)
      )
    )

  fname <- sprintf("FigureS%d_BMA_%s.png", fig_n, fig_slug(icd_label))
  ggsave(paste0(outdir_bma, fname),
         fig_sN, width = 18.3, height = 20, units = "cm", dpi = 300, bg = "white")
  cat(sprintf("  Saved: %s\n", fname))
}

# ============================================================
# 14. FIGURE S10 — BAS vs BMS SCATTER
# ============================================================

df_scatter <- bind_rows(lapply(siatka, function(icd) {
  if (is.null(results_list[[icd]])) return(NULL)
  icd_label <- icd_df$icd_lab[icd_df$icd_dict == icd]
  if (length(icd_label) == 0) icd_label <- icd
  results_list[[icd]] %>%
    filter(!grepl("^Intercept$|^\\(Intercept\\)$|^YEAR$|^WOJ$", vars_orig),
           !is.na(PIP_BMS)) %>%
    mutate(
      icd_lab   = icd_label,
      short_lab = { sl <- labels_df_en$short_lab[match(vars_orig, labels_df_en$term)]
                    ifelse(is.na(sl), vars_orig, sl) },
      # drop trailing unit/parenthetical, e.g. "SO2 concentration (\u00b5g/m\u00b3\u00b7yr mean)" -> "SO2 concentration"
      short_lab = trimws(gsub("\\s*\\([^)]*\\)\\s*$", "", short_lab)),
      direction = case_when(postmean_rr > 1 ~ "Positive",
                            postmean_rr < 1 ~ "Negative", TRUE ~ "Zero"),
      stab      = stability
    )
})) %>%
  mutate(icd_lab = factor(icd_lab, levels = icd_order))

figS10 <- ggplot(df_scatter,
                aes(x=probne0, y=PIP_BMS, colour=direction, shape=stab)) +
  geom_abline(slope=1,intercept=0,   linetype="dashed",colour="#AABCCE",linewidth=0.4) +
  geom_abline(slope=1,intercept= 0.25,linetype="dotted",colour="#AABCCE",linewidth=0.3) +
  geom_abline(slope=1,intercept=-0.25,linetype="dotted",colour="#AABCCE",linewidth=0.3) +
  geom_point(size=1.5, alpha=0.85) +
  geom_text_repel(data=.%>%filter(probne0>0.40|PIP_BMS>0.40),
                  aes(label=short_lab), size=1.7, family=FONT,
                  colour="#333333", max.overlaps=20,
                  box.padding=0.35, point.padding=0.25, force=3,
                  min.segment.length=0, segment.size=0.2, seed=42) +
  scale_colour_manual(values=c(Positive="#C0392B",Negative="#2471A3",Zero="#AAB7B8"),
                      name="Direction") +
  scale_shape_manual(
    values=c("-"=19,"collinearity-like"=15,"sign-instability"=17,
             "specification-sensitive"=4),
    name="Stability") +
  scale_x_continuous(labels=percent_format(accuracy=1),limits=c(0,1)) +
  scale_y_continuous(labels=percent_format(accuracy=1),limits=c(0,1)) +
  facet_wrap(~icd_lab, ncol=4) +
  labs(title   = "Figure S10. BAS vs BMS posterior inclusion probabilities",
       caption = paste0("BAS = primary model. BMS = sensitivity check. ",
                        "Dashed = perfect agreement. Dotted = |\u0394PIP|=0.25. ",
                        "Labels: PIP>0.40 in either sampler. Shape = stability."),
       x="PIP (BAS)", y="PIP (BMS)") +
  theme_npj_panel() +
  theme(legend.position="bottom",
        legend.text =element_text(size=5.5,family=FONT),
        legend.title=element_text(size=6,  family=FONT),
        axis.text   =element_text(size=5),
        strip.text  =element_text(size=5.5))

ggsave(paste0(outdir_bma,"FigureS10_BAS_BMS_scatter.png"),
       figS10, width=18.3, height=16, units="cm", dpi=300, bg="white")
cat("Saved: FigureS10_BAS_BMS_scatter.png\n")


# ============================================================
# ============================================================
# ============================================================
# 15. FIGURE S11 -- CORRELATION HEATMAP
# Full symmetric matrix: predictors + log(SIR) per ICD
# ============================================================

# Build wide dataset: one row per voivodeship-year
cor_base <- df %>%
  filter(YEAR != "total") %>%
  pivot_wider(
    id_cols     = c(WOJ, YEAR, any_of(vars$term)),
    names_from  = icd10,
    values_from = SMR,
    names_prefix = "SIR_"
  ) %>%
  mutate(across(starts_with("SIR_"), log))

pred_cols <- intersect(vars$term, colnames(cor_base))
pred_cols <- pred_cols[sapply(pred_cols, function(v) is.numeric(cor_base[[v]]))]
sir_cols  <- grep("^SIR_", colnames(cor_base), value = TRUE)
all_cols  <- c(pred_cols, sir_cols)
n_obs     <- nrow(cor_base)

# correlation + p-values
cor_mat <- cor(cor_base[, all_cols], use = "pairwise.complete.obs")

# p-values via t-test approximation: t = r*sqrt((n-2)/(1-r^2))
pval_mat <- matrix(NA_real_, nrow = nrow(cor_mat), ncol = ncol(cor_mat),
                   dimnames = dimnames(cor_mat))
for (i in seq_len(nrow(cor_mat))) {
  for (j in seq_len(ncol(cor_mat))) {
    if (i == j) next
    r  <- cor_mat[i, j]
    n  <- sum(complete.cases(cor_base[, c(all_cols[i], all_cols[j])]))
    t  <- r * sqrt((n - 2) / (1 - r^2))
    pval_mat[i, j] <- 2 * pt(abs(t), df = n - 2, lower.tail = FALSE)
  }
}

stars_mat <- matrix("", nrow = nrow(pval_mat), ncol = ncol(pval_mat))
stars_mat[pval_mat < 0.05  & !is.na(pval_mat)] <- "*"
stars_mat[pval_mat < 0.01  & !is.na(pval_mat)] <- "**"
stars_mat[pval_mat < 0.001 & !is.na(pval_mat)] <- "***"

# Labels
pred_labs <- labels_df_en$short_lab[match(pred_cols, labels_df_en$term)]
pred_labs <- ifelse(is.na(pred_labs), pred_cols, pred_labs)
sir_icd   <- sub("^SIR_", "", sir_cols)
sir_labs  <- icd_df$icd_lab[match(sir_icd, icd_df$icd_dict)]
sir_labs  <- ifelse(is.na(sir_labs), sir_icd, sir_labs)
sir_short <- dplyr::recode(sir_labs,
  "Otitis media"                = "SIR: Otitis",
  "Indeterminate URTIs"         = "SIR: Indet.",
  "Sinusitis"                   = "SIR: Sinus.",
  "Pharyngitis and tonsillitis" = "SIR: Pharyng.",
  "Laryngitis and tracheitis"   = "SIR: Laryng.",
  "Influenza"                   = "SIR: Influenza",
  "Total URTIs"                 = "SIR: Total"
)
all_labs <- c(pred_labs, sir_short)
rownames(cor_mat)   <- all_labs
colnames(cor_mat)   <- all_labs
rownames(stars_mat) <- all_labs
colnames(stars_mat) <- all_labs

# Order: predictors by domain, SIR in icd_order at end
dom_ord  <- labels_df_en$domain[match(pred_cols, labels_df_en$term)]
dom_ord  <- ifelse(is.na(dom_ord), "Other", dom_ord)
pred_ord <- order(match(dom_ord, domain_order), pred_cols)

# Order SIR columns by icd_order
sir_order_idx <- match(icd_order,
  icd_df$icd_lab[match(sir_icd, icd_df$icd_dict)])
sir_order_idx <- sir_order_idx[!is.na(sir_order_idx)]
sir_short_ord <- sir_short[sir_order_idx]
sir_short_ord <- sir_short_ord[!is.na(sir_short_ord)]

col_order <- c(pred_labs[pred_ord], sir_short_ord)
cor_mat   <- cor_mat[col_order, col_order]
stars_mat <- stars_mat[col_order, col_order]

n_pred  <- length(pred_cols)
n_sir   <- length(sir_short_ord)
n_total <- nrow(cor_mat)

# Domain divider positions (between predictor groups)
dom_vec_ord <- dom_ord[pred_ord]
dom_cuts    <- which(c(TRUE, dom_vec_ord[-1] != dom_vec_ord[-length(dom_vec_ord)]))
div_pos     <- dom_cuts[-1] - 0.5   # vertical lines (x positions)
# horizontal equivalents (reversed y axis): position = n_total + 1 - x
div_pos_h   <- n_total + 1 - div_pos

# Long format
cor_long <- as.data.frame(as.table(cor_mat)) %>%
  rename(xlab = Var1, ylab = Var2, r = Freq) %>%
  mutate(
    xi      = as.integer(factor(xlab, levels = col_order)),
    yi      = as.integer(factor(ylab, levels = col_order)),
    xlab    = factor(xlab, levels = col_order),
    ylab    = factor(ylab, levels = rev(col_order)),
    is_diag = xi == yi,
    high    = abs(r) >= cor_threshold & !is_diag,
    stars   = stars_mat[cbind(as.character(ylab), as.character(xlab))],
    r_lab   = ifelse(is_diag, "",
                     formatC(r, digits = 2, format = "f")),
    cell_lab = ifelse(is_diag, "",
                      paste0(r_lab, ifelse(is.na(stars), "", stars))),
    txt_alpha = pmin(1, pmax(0.08, abs(r)))
  )

figS11 <- ggplot(cor_long, aes(x = xlab, y = ylab)) +
  # tiles
  geom_tile(aes(fill = r), colour = "white", linewidth = 0.12) +
  # high-correlation solid border
  geom_tile(data = subset(cor_long, high),
            fill = NA, colour = "#1B3A5C", linewidth = 0.55) +
  # text with stars
  geom_text(data = subset(cor_long, !is_diag),
            aes(label = cell_lab, alpha = txt_alpha),
            size = 1.55, family = FONT, colour = "black",
            show.legend = FALSE) +
  # domain dividers — vertical solid lines between predictor groups
  geom_vline(xintercept = div_pos,
             colour = "#888888", linewidth = 0.35) +
  # same dividers horizontal (reversed y)
  geom_hline(yintercept = div_pos_h,
             colour = "#888888", linewidth = 0.35) +
  # separator predictor | SIR — vertical
  geom_vline(xintercept = n_pred + 0.5,
             colour = COL_HEADER, linewidth = 0.8) +
  # separator predictor | SIR — horizontal
  geom_hline(yintercept = n_sir + 0.5,
             colour = COL_HEADER, linewidth = 0.8) +
  scale_fill_gradient2(
    low = "#2471A3", mid = "white", high = "#C0392B",
    midpoint = 0, limits = c(-1, 1), na.value = "grey95",
    name = "Pearson r",
    guide = guide_colorbar(barwidth = 0.4, barheight = 6,
                           title.position = "top", title.hjust = 0.5)
  ) +
  scale_alpha_identity() +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    x = NULL, y = NULL,
    title = "Figure S11. Pearson correlation matrix for candidate predictors and URTI outcomes",
    caption = paste0(
      "n = ", n_obs, " voivodeship-year observations. ",
      "Predictors ordered by domain; solid grey lines = domain boundaries. ",
      "SIR columns = log(SIR) per ICD subgroup separated by navy line. ",
      "Text alpha proportional to |r|. Navy border = |r| >= ", cor_threshold, ". ",
      "* p<0.05; ** p<0.01; *** p<0.001."
    )
  ) +
  theme_npj_panel() +
  theme(
    axis.text.x     = element_text(angle = 45, hjust = 1, size = 4,
                                   family = FONT, colour = "#333333"),
    axis.text.y     = element_text(size = 4, family = FONT,
                                   colour = "#333333"),
    axis.ticks      = element_blank(),
    panel.grid      = element_blank(),
    panel.border    = element_blank(),
    legend.position = "right",
    legend.text     = element_text(size = 5.5, family = FONT),
    legend.title    = element_text(size = 6,   family = FONT),
    plot.title      = element_text(size = 7, face = "bold",
                                   colour = COL_HEADER, family = FONT),
    plot.caption    = element_text(size = 5.5, colour = "#555555",
                                   hjust = 0, family = FONT),
    plot.margin     = margin(3, 3, 3, 3)
  )

ggsave(paste0(outdir_bma, "FigureS11_correlation_heatmap.png"),
       figS11,
       width = 22, height = 22,
       units = "cm", dpi = 300, bg = "white")
cat("Saved: FigureS11_correlation_heatmap.png\n")


# ── CSV backups ───────────────────────────────────────────────────────────────
write.csv(bas_res_raw, paste0(outdir_bma,"bas_results_full.csv"),    row.names=FALSE)
write.csv(stability_summary, paste0(outdir_bma,"stability_summary.csv"), row.names=FALSE)

cat("\n============================================================\n")
cat("All outputs saved.\n")
cat("Main:  Figure1, Table1, Table2\n")
cat("Supp:  FigureS1 (SIR trends), FigureS2 (predictor maps),\n")
cat("       FigureS3-S9 (BMA per ICD: otitis, indeterminate, sinusitis,\n")
cat("                    pharyngitis, laryngitis, influenza, total),\n")
cat("       FigureS10 (BAS vs BMS scatter), FigureS11 (Pearson correlation matrix)\n")
cat("       TableS1, TableS2, TableS3, TableS4\n")
cat("============================================================\n")
