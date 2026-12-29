# this script makes the paper figures from the models in 0203 and 05
# goodness I love having fast-running models (trauma from chapter 2 will be revisited)

# sections:
#   0. initialize
#   1. helpers (split violin, p-value labels, panel data, panel plot, model curves)
#   2. Figure 3, bottom-up: growth efficiency, pupation, pupal mass -> figures/figure3_bottomUp.png
#   3. Figure 2, mortality: death from all causes -> figures/figure2_mortality.png
#   4. Figure 4, top-down: parasitism, pan traps, clay decoys -> figures/figure4_topDown.png
#      (panel D is a photo: save it as figures/decoyPhoto.jpg and it gets added)
#   5. Figure 1, network (bipartite) -> figures/figure1_network.png
#   6. caterpillar tables + checks -> figures/catTable.csv, figures/catTable2.csv
#   7. presentation versions (black backgrounds, all commented out)

# 0. initialize ####

rm(list = ls())
source("analysis/05_makePanTrapModels.R")

library(ggplot2)
library(ggthemes)
library(patchwork)
library(ggpp)
library(RColorBrewer)
library(ggtext)
library(ggbeeswarm)
library(emmeans)

# family order for every panel (Caprifoliaceae is the baseline family in the models)
fam.levels <- c("Overall", "Caprifoliaceae", "Oleaceae", "Rosaceae")

# native, exotic
cols.ne <- c("#9CB380", "#586A6A")

# 1. helpers ####

# split violin ####

GeomSplitViolin <- ggproto("GeomSplitViolin", GeomViolin,
                           draw_group = function(self, data, ..., draw_quantiles = NULL) {
                             data <- transform(data, xminv = x - violinwidth * (x - xmin), xmaxv = x + violinwidth * (xmax - x))
                             grp <- data[1, "group"]
                             newdata <- plyr::arrange(transform(data, x = if (grp %% 2 == 1) xminv else xmaxv), if (grp %% 2 == 1) y else -y)
                             newdata <- rbind(newdata[1, ], newdata, newdata[nrow(newdata), ], newdata[1, ])
                             newdata[c(1, nrow(newdata) - 1, nrow(newdata)), "x"] <- round(newdata[1, "x"])
                             
                             if (length(draw_quantiles) > 0 & !scales::zero_range(range(data$y))) {
                               stopifnot(all(draw_quantiles >= 0), all(draw_quantiles <=
                                                                         1))
                               quantiles <- ggplot2:::create_quantile_segment_frame(data, draw_quantiles)
                               aesthetics <- data[rep(1, nrow(quantiles)), setdiff(names(data), c("x", "y")), drop = FALSE]
                               aesthetics$alpha <- rep(1, nrow(quantiles))
                               both <- cbind(quantiles, aesthetics)
                               quantile_grob <- GeomPath$draw_panel(both, ...)
                               ggplot2:::ggname("geom_split_violin", grid::grobTree(GeomPolygon$draw_panel(newdata, ...), quantile_grob))
                             }
                             else {
                               ggplot2:::ggname("geom_split_violin", GeomPolygon$draw_panel(newdata, ...))
                             }
                           })

geom_split_violin <- function(mapping = NULL, data = NULL, stat = "ydensity", position = "identity", ...,
                              draw_quantiles = NULL, trim = TRUE, scale = "area", na.rm = FALSE,
                              show.legend = NA, inherit.aes = TRUE) {
  layer(data = data, mapping = mapping, stat = stat, geom = GeomSplitViolin,
        position = position, show.legend = show.legend, inherit.aes = inherit.aes,
        params = list(trim = trim, scale = scale, draw_quantiles = draw_quantiles, na.rm = na.rm, ...))
}

# p-value labels ####

# "*P* < 0.001" or "*P* = 0.012"
fmt_p <- function(p) {
  ifelse(p < 0.001, "*P* < 0.001", paste0("*P* = ", round(p, 3)))
}

# overall native vs exotic p from emmeans
overall_p <- function(model) {
  as.data.frame(emmeans(model, pairwise ~ hostNative)$contrasts)$p.value
}

# per-family p's from glht, unadjusted
fam_p <- function(gl) {
  summary(gl, test = adjusted(type = "none"))$test$pvalues
}

# labels in fam.levels order; families blank when there's no gl (additive model won)
make_siglab <- function(model, gl = NULL) {
  fam <- if (is.null(gl)) rep(NA, 3) else fam_p(gl)
  p <- c(overall_p(model), fam)
  data.frame(hostFamily = factor(fam.levels, levels = fam.levels),
             pValue = ifelse(is.na(p), "", fmt_p(p)))
}

# panel data ####
# species-centered response (each value minus its caterpillar species' mean),
# stacked with an "Overall" copy, plus mean +/- 1.96 SE by family x origin,
# plus the p-value labels from the model
# gl = NULL for models where the additive version won

fig_data <- function(df, yvar, model, gl = NULL) {
  pts <- df %>%
    group_by(catSpecies) %>%
    mutate(resid = .data[[yvar]] - mean(.data[[yvar]])) %>%
    ungroup() %>%
    mutate(hostFamily = as.character(hostFamily))
  
  pts <- pts %>%
    mutate(hostFamily = "Overall") %>%
    rbind(pts) %>%
    mutate(hostFamily = factor(hostFamily, levels = fam.levels),
           hostNative = factor(hostNative, levels = c("native", "exotic")))
  
  summ <- pts %>%
    group_by(hostFamily, hostNative) %>%
    summarise(n = n(),
              rate = mean(resid),
              se = sd(resid)/sqrt(n()),
              .groups = "drop") %>%
    mutate(q95 = rate + (1.96 * se),
           q05 = rate - (1.96 * se))
  
  list(pts = pts, summ = summ, siglab = make_siglab(model, gl))
}

# panel plot ####
# violin = TRUE for continuous responses (split violins + raw points + black bars)
# violin = FALSE for binary responses (colored bars only)
# panel-specific tweaks (axis position, axis text, titles) get added after

plot_fig <- function(fd, ylab, violin = FALSE, violin.width = .9, lab.y = NULL) {
  
  # p-value labels sit just above the highest thing in the panel
  if (is.null(lab.y)) {
    yr <- if (violin) range(fd$pts$resid) else range(c(fd$summ$q05, fd$summ$q95))
    lab.y <- yr[2] + 0.12 * diff(yr)
  }
  fd$siglab$y <- lab.y
  
  p <- ggplot(data = fd$summ, aes(x = hostFamily, y = rate, group = hostNative)) +
    geom_hline(aes(yintercept = 0), color = "grey20", alpha = 1) +
    geom_vline(aes(xintercept = 1.5), color = "black",
               alpha = 1, linewidth = 1.5)
  
  if (violin) {
    p <- p +
      geom_split_violin(data = fd$pts,
                        aes(x = hostFamily, y = resid, fill = hostNative),
                        inherit.aes = F,
                        drop = F, width = violin.width, alpha = .8) +
      geom_point(data = fd$pts[fd$pts$hostNative == "native", ],
                 aes(x = hostFamily, y = resid), inherit.aes = F,
                 position = position_jitternudge(width = 0.1,
                                                 seed = 1234, x = -0.15,
                                                 nudge.from = "jittered"),
                 color = "darkgreen", alpha = .3, size = 1.2) +
      geom_point(data = fd$pts[fd$pts$hostNative == "exotic", ],
                 aes(x = hostFamily, y = resid), inherit.aes = F,
                 position = position_jitternudge(width = 0.1,
                                                 seed = 1234, x = 0.15,
                                                 nudge.from = "jittered"),
                 color = "darkblue", alpha = .3, size = 1.2) +
      geom_errorbar(aes(ymin = q05, ymax = q95),
                    width = .3, linewidth = 1.2,
                    position = position_dodge(width = .5)) +
      geom_point(size = 3,
                 position = position_dodge(width = .5))
  } else {
    p <- p +
      geom_errorbar(aes(ymin = q05, ymax = q95, color = hostNative),
                    width = .4, linewidth = 1.2,
                    position = position_dodge(width = .5)) +
      geom_point(position = position_dodge(width = .5),
                 aes(color = hostNative), size = 3)
  }
  
  p +
    geom_richtext(data = fd$siglab,
                  aes(y = y, x = hostFamily,
                      label = pValue),
                  inherit.aes = F, label.size = NA,
                  fill = NA, family = "serif", size = 5) +
    theme_tufte() +
    ylab(ylab) +
    scale_fill_manual(values = cols.ne,
                      name = "Hostplant\norigin",
                      labels = c("Native", "Exotic")) +
    scale_color_manual(values = cols.ne) +
    theme(text = element_text(size = 18),
          legend.position = "none",
          axis.ticks = element_blank(),
          axis.title.x = element_blank())
}

# model curves ####
# population-level prediction across `grid` values of xvar, with every other
# predictor held at its mean (scaled ones at 0, clay color averaged over),
# and xvar's interaction terms evaluated at the other term's mean
# returns the linear predictor and its 95% CI; back-transform outside

curve_fit <- function(model, grid, xvar = "ratio", offset = 0) {
  fe <- fixef(model)$cond
  X <- model.matrix(model)[, names(fe), drop = F]
  V <- vcov(model)$cond[names(fe), names(fe)]
  ref <- colMeans(X)
  
  int.col <- grep(paste0("^", xvar, ":"), names(fe), value = T)
  other <- sub(paste0("^", xvar, ":"), "", int.col)
  
  Xg <- t(sapply(grid, function(r) {
    x <- ref
    x[xvar] <- r
    x[int.col] <- r * ref[other]
    x
  }))
  
  eta <- drop(Xg %*% fe) + offset
  se <- sqrt(rowSums((Xg %*% V) * Xg))
  
  data.frame(ratio = grid,
             fit = eta,
             lwr = eta - 1.96 * se,
             upr = eta + 1.96 * se)
}

# 2. bottom-up figure (Figure 3) ####

# growth efficiency ####
# response is ge with the year and initial-weight effects removed
# (both are in m.ge and initial weight matters, so raw ge would mix them in)
# additive model won, so only an overall p

fe.ge <- fixef(m.ge)$cond
mm.ge <- model.matrix(m.ge)
covs.ge <- c("year2022", "log(initialWeight)")

geCats$ge_adj <- geCats$ge -
  drop(scale(mm.ge[, covs.ge], scale = F) %*% fe.ge[covs.ge])

fd.ge <- fig_data(geCats, "ge_adj", m.ge)

vio1 <- plot_fig(fd.ge, "Residual growth efficiency\n", violin = T) +
  scale_x_discrete(position = "top") +
  theme(axis.text.x = element_markdown(face = c("bold",
                                                "plain", "plain", "plain")))

vio1

# pupation (unparasitized survival) ####

fd.pupa <- fig_data(pupest, "isPupal", m.pupa, gl.pupa)

bp2 <- plot_fig(fd.pupa, "Residual pupation rate\n") +
  theme(axis.text.x = element_blank())

bp2

# pupal weight ####
# raw grams on the plot; model is on log weight

fd.pw <- fig_data(pwp2, "pWeight", m.pw, gl.pw)

vio2 <- plot_fig(fd.pw, "Residual pupal mass (g)\n", violin = T, violin.width = 1.2) +
  theme(axis.text.x = element_blank())

vio2

# assemble and save ####

bu1 <- vio1 + theme(axis.text.x = element_markdown(size = 22))
bu2 <- vio2
bu3 <- bp2

# A = growth efficiency, B = pupation, C = pupal mass
bufig <- bu1/bu3/bu2 +
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(size = 20, face = "bold", family = "serif"))

bufig

ggsave("figures/figure3_bottomUp.png", plot = bufig, height = 11, width = 8.5, unit = "in")

# 3. mortality figure (Figure 2) ####

fd.death <- fig_data(cc[cc$isMissing == 0, ], "isDeceased", m.death, gl.death)

bp.death <- plot_fig(fd.death, "Residual total mortality rate\n") +
  scale_x_discrete(position = "top") +
  theme(axis.text.x = element_markdown(face = c("bold",
                                                "plain", "plain", "plain"),
                                       size = 18))

bp.death

ggsave("figures/figure2_mortality.png", plot = bp.death, height = 4, width = 8.5, unit = "in")

# 4. top-down figure (Figure 4) ####

# parasitism ####
# additive model won, so only an overall p

fd.toid <- fig_data(toidest, "isToid", m.toid)

bp1 <- plot_fig(fd.toid, "Residual emergence rate\n") +
  scale_x_discrete(position = "top") +
  ggtitle("Parasitoid emergence rate") +
  theme(plot.title = element_text(size = 18, face = "italic"),
        axis.text.x = element_markdown(face = c("bold",
                                                "plain", "plain", "plain"),
                                       size = 14))

bp1

# pan traps ####

rat <- seq(min(td.mush$ratio), max(td.mush$ratio), by = 0.01)
off.days <- log(mean(td.mush$daysOut))

# where exotic and native volume are actually equal on the scaled axis
# (ratio is scale(vol.exo - vol.nat), so a difference of 0 isn't at 0)
eq.tf <- -attr(td.mush$ratio, "scaled:center")/attr(td.mush$ratio, "scaled:scale")

curve.w <- curve_fit(m.tf.wasps, rat, offset = off.days) %>%
  mutate(across(c(fit, lwr, upr), exp))

curve.f <- curve_fit(m.tf.flies, rat, offset = off.days) %>%
  mutate(across(c(fit, lwr, upr), exp))

tf <- ggplot(data = td.mush, aes(x = ratio, y = flies)) +
  geom_jitter(color = "darkblue", shape = 19, 
              position = position_jitter(seed = 1234)) +
  geom_ribbon(data = curve.f,
              aes(ymin = lwr, ymax = upr, x = ratio),
              inherit.aes = F,
              alpha = .1, fill = "blue") +
  geom_line(data = curve.f, aes(x = ratio, y = fit), inherit.aes = F,
            color = "darkblue", linewidth = 1.1) +
  geom_jitter(aes(y = wasps), color = "gold3", 
              position = position_jitter(seed = 1234)) +
  geom_ribbon(data = curve.w,
              aes(ymin = lwr, ymax = upr, x = ratio),
              inherit.aes = F,
              alpha = .1, fill = "gold4") +
  geom_line(data = curve.w, aes(x = ratio, y = fit), inherit.aes = F,
            color = "gold4", linewidth = 1.1) +
  theme_tufte() +
  ylab("Parasitoids captured\n") +
  xlab("\nVegetation provenance") +
  ggtitle("Adult parasitoid abundance") +
  scale_x_continuous(breaks = eq.tf + c(-2, 0, 2),
                     labels = c("more\nnative", "equal", "more\nexotic")) +
  scale_y_continuous(trans = "log1p", breaks = c(0, 1, 5, 10, 20)) +
  theme(legend.position = "none",
        text = element_text(size = 18),
        plot.title = element_text(size = 18, face = "italic"),
        axis.ticks.x = element_blank(),
        axis.line.y = element_line())

tf

# clay decoys ####
# scaled separately from the pan traps, so "equal" is in a slightly different spot
eq.clay <- -attr(clays$ratio, "scaled:center")/attr(clays$ratio, "scaled:scale")

clay.fig <- clays %>%
  mutate(ratio = as.numeric(ratio)) %>%
  group_by(block, trap) %>%
  summarise(ratio = mean(ratio),
            checks = n(),
            struck = mean(strikesB),
            .groups = "drop")

rat.c <- seq(min(clay.fig$ratio), max(clay.fig$ratio), by = 0.01)

curve.c <- curve_fit(m.clay, rat.c) %>%
  mutate(across(c(fit, lwr, upr), plogis))

clayplot <- ggplot(data = clay.fig, aes(x = ratio, y = struck)) +
  geom_ribbon(data = curve.c,
              aes(ymin = lwr, ymax = upr, x = ratio),
              inherit.aes = F,
              alpha = .15, fill = "maroon") +
  geom_line(data = curve.c, aes(x = ratio, y = fit), inherit.aes = F,
            color = "red", linewidth = 1.1) +
  geom_point(alpha = .6) +
  theme_tufte() +
  ylab("Proportion attacked\n") +
  xlab("\nVegetation provenance") +
  scale_x_continuous(breaks = eq.clay + c(-1.5, 0, 1.5),
                     labels = c("more\nnative", "equal", "more\nexotic")) +
  ggtitle("Bird attacks") +
  theme(text = element_text(size = 18),
        legend.position = "none",
        plot.title = element_text(size = 18, face = "italic"),
        axis.line = element_line())

clayplot

# assemble and save ####

# A = parasitism, B = pan traps, C = clay decoys, D = photo of attacked decoys
# without the photo, D's spot stays blank
if (file.exists("figures/decoyPhoto.jpg")) {
  photo <- wrap_elements(plot = grid::rasterGrob(jpeg::readJPEG("figures/decoyPhoto.jpg")))
} else {
  photo <- plot_spacer()
  message("no figures/decoyPhoto.jpg, so Figure 4 has no panel D")
}

tdfig <- bp1 + tf + clayplot + photo +
  plot_layout(ncol = 2) +
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(size = 20, face = "bold", family = "serif"))

tdfig

ggsave("figures/figure4_topDown.png", plot = tdfig, height = 8, width = 11, unit = "in")

# 5. network figure (Figure 1) ####
# Species, families, colors and labels are now looked up by code, so the
# figure adapts when species enter or leave cats.good.

cc.bip <- cc %>%
  filter(!treeSpecies %in% c("BERTH", "EUOAL", "CELOR", "RHOSC")) %>%
  filter(catSpecies %in% cats.good$catSpecies) %>%
  filter(!catSpecies %in% "MICROX") %>%
  mutate(treeSpecies = ifelse(treeSpecies %in% c("MALFL", "MALPR", "MALPU", "MALSI"),
                              "MALXX", treeSpecies)) %>%
  mutate(treeSpecies = ifelse(treeSpecies %in% c("VIBOP", "SAMCA"),
                              "VIBDE", treeSpecies)) %>%
  group_by(catSpecies, treeSpecies) %>%
  summarise(total = n(), .groups = "drop") %>%
  pivot_wider(id_cols = catSpecies,
              names_from = treeSpecies,
              values_from = total,
              values_fill = 0) %>%
  column_to_rownames("catSpecies") %>%
  as.matrix() %>%
  log1p()

# plants: family (1 = Caprifoliaceae, 2 = Rosaceae, 3 = Oleaceae), native (1/0),
# label, and color (one color per family x native/exotic, as before)
plants <- tribble(
  ~treeSpecies, ~hostFamily, ~hostNative, ~label,
  "VIBAC",      1,           1,           "V. acerifolium",
  "VIBDE",      1,           1,           "V. dentatum",
  "VIBLE",      1,           1,           "V. lentago",
  "LONMO",      1,           0,           "L. morrowii",
  "VIBDI",      1,           0,           "V. dilatatum",
  "VIBPL",      1,           0,           "V. plicatum",
  "VIBSI",      1,           0,           "V. sieboldii",
  "AMEXX",      2,           1,           "Amelanchier spp.",
  "CRAXX",      2,           1,           "Crataegus spp.",
  "PRUSE",      2,           1,           "P. serotina",
  "RUBXX",      2,           1,           "Rubus spp.",
  "MALXX",      2,           0,           "Malus spp.",
  "ROSMU",      2,           0,           "R. multiflora",
  "FRAAM",      3,           1,           "F. americana",
  "LIGOB",      3,           0,           "L. obtusifolium"
)

plant.cols <- c("1_1" = "#020887", "1_0" = "#585A87",
                "2_1" = "#840032", "2_0" = "#844D5F",
                "3_1" = "#FFA630", "3_0" = "#F1D7B5")

# keep only plants that have caterpillars in the network
spec.high <- plants %>%
  filter(treeSpecies %in% colnames(cc.bip)) %>%
  arrange(hostFamily, -hostNative, treeSpecies) %>%
  mutate(color = plant.cols[paste(hostFamily, hostNative, sep = "_")])

# any plant in the data but missing from the table above shows up here
setdiff(colnames(cc.bip), plants$treeSpecies) # should print character(0)

# caterpillars: family letter and label, by code
# d = Drepanidae, e = Erebidae, g = Geometridae, n = Noctuidae,
# not = Notodontidae; others in case new species enter
cat.info <- tribble(
  ~catSpecies, ~catFamily, ~label,
  "PSEUCY", "d",   "Pseu. cy.",
  "CATOUL", "e",   "Cato. ul.",
  "HYPESC", "e",   "Hype. sc.",
  "ORGYLE", "e",   "Orgy. le.",
  "PYRRIS", "e",   "Pyrr. is.",
  "ZALEHO", "e",   "Zale ho.",
  "ZALEXX", "e",   "Zale lu.",
  "ZANCXX", "e",   "Zanc.",
  "ANTETH", "g",   "Ante. th.",
  "BISTBE", "g",   "Bist. be.",
  "CAMPPE", "g",   "Camp. pe.",
  "ECTRCR", "g",   "Ectr. cr.",
  "ENNOSU", "g",   "Enno. su.",
  "EUPIMI", "g",   "Eupi. mi.",
  "EUPISW", "g",   "Eupi. sw.",
  "EUTRCL", "g",   "Eutr. cl.",
  "HYPAUN", "g",   "Hypa. un.",
  "IRIDEP", "g",   "Irid. ep.",
  "IRIDLA", "g",   "Irid. la.",
  "LAMBFI", "g",   "Lamb. fi.",
  "LOMOSE", "g",   "Lomo. se.",
  "LOMOVE", "g",   "Lomo. ve.",
  "MELACA", "g",   "Mela. ca.",
  "MESORU", "g",   "Meso. ru.",
  "METAHY", "g",   "Meta. hy.",
  "NEMARE", "g",   "Nema. re.",
  "PALEVE", "g",   "Pale. ve.",
  "PROCLI", "g",   "Proc. li.",
  "PROTPO", "g",   "Prot. po.",
  "ACHADI", "n",   "Acha. di.",
  "ACROCL", "n",   "Acro. cl.",
  "ACROIN", "n",   "Acro. in.",
  "ACROSU", "n",   "Acro. su.",
  "CROCNO", "n",   "Croc. no.",
  "ELAPVE", "n",   "Elap. ve.",
  "EUPSXX", "n",   "Eups.",
  "HIMEFI", "n",   "Hime. fi.",
  "LITHXX", "n",   "Lith.",
  "MORRCO", "n",   "Morr. co.",
  "MORRLA", "n",   "Morr. la.",
  "ORTHRU", "n",   "Orth.",
  "PALTAN", "e",   "Palt. an.",
  "HETEGU", "not", "Hete. gu.",
  "SCHIBA", "not", "Schi. ba.",
  "SCHIUN", "not", "Schi. un."
)

cat.cols <- c(d = "#152F15", e = "#31572C", g = "#4F772D",
              n = "#90A955", not = "#ECF39E")

# any network caterpillar missing from the table above shows up here
setdiff(rownames(cc.bip), cat.info$catSpecies) # should print character(0)

spec.low <- cat.info %>%
  filter(catSpecies %in% rownames(cc.bip)) %>%
  arrange(catFamily, catSpecies) %>%
  mutate(colors = cat.cols[catFamily]) %>%
  as.data.frame()

cc.bip <- cc.bip[spec.low$catSpecies, spec.high$treeSpecies]

row.names(cc.bip) <- spec.low$label
colnames(cc.bip) <- spec.high$label

# draw the network ####
# plotweb can't be turned on its side or take the family bars, so this draws
# the same thing in ggplot: box heights are the row/column sums of cc.bip,
# link widths are the cells of cc.bip
# caterpillars on the left (x = 0), plants on the right (x = 1)

# top and bottom of each box, stacked from the top (y = 1) down to 0
# gaps = share of the height that is blank space between boxes
box_ends <- function(w, gaps) {
  h <- (1 - gaps) * w/sum(w)
  top <- 1 - (cumsum(h) - h) - gaps * (seq_along(w) - 1)/(length(w) - 1)
  data.frame(top = unname(top), bot = unname(top - h))
}

box.low <- cbind(spec.low, box_ends(rowSums(cc.bip), gaps = .45))
box.high <- cbind(as.data.frame(spec.high), box_ends(colSums(cc.bip), gaps = .3))

# one four-cornered link per caterpillar x plant combination
# each box's links are stacked in the order of the boxes on the other side
links <- expand.grid(low = 1:nrow(cc.bip), high = 1:ncol(cc.bip)) %>%
  mutate(w = cc.bip[cbind(low, high)]) %>%
  filter(w > 0) %>%
  group_by(low) %>%
  arrange(high, .by_group = T) %>%
  mutate(h = (box.low$top - box.low$bot)[low] * w/sum(w),
         low.top = box.low$top[low] - (cumsum(h) - h),
         low.bot = low.top - h) %>%
  group_by(high) %>%
  arrange(low, .by_group = T) %>%
  mutate(h = (box.high$top - box.high$bot)[high] * w/sum(w),
         high.top = box.high$top[high] - (cumsum(h) - h),
         high.bot = high.top - h) %>%
  ungroup() %>%
  mutate(id = row_number())

link.poly <- links %>%
  group_by(id) %>%
  reframe(x = c(0, 1, 1, 0),
          y = c(low.top, high.top, high.bot, low.bot))

# family bars: moths on the left, plants on the right (split native/exotic)
# labels too long for their bar are abbreviated
fam.names <- c(d = "D.", e = "Erebidae", g = "Geometridae",
               n = "Noctuidae", not = "Not.")

bar.low <- box.low %>%
  group_by(catFamily, colors) %>%
  summarise(top = max(top), bot = min(bot), .groups = "drop") %>%
  mutate(label = fam.names[catFamily])

bar.high <- box.high %>%
  group_by(hostFamily, hostNative, color) %>%
  summarise(top = max(top), bot = min(bot), .groups = "drop") %>%
  arrange(hostFamily, -hostNative) %>%
  group_by(hostFamily) %>%
  # native and exotic bars meet halfway between their boxes
  mutate(mid = (min(top) + max(bot))/2,
         bot = ifelse(hostNative == 1, mid, bot),
         top = ifelse(hostNative == 0, mid, top)) %>%
  ungroup() %>%
  mutate(label = ifelse(hostFamily == 3,
                        ifelse(hostNative == 1, "nat.", "exo."),
                        ifelse(hostNative == 1, "native", "exotic")))

fam.high <- bar.high %>%
  group_by(hostFamily) %>%
  summarise(y = (max(top) + min(bot))/2) %>%
  mutate(label = c("Caprifoliaceae", "Rosaceae", "Oleaceae")[hostFamily])

# italics for names, but not for "spp."
box.high <- box.high %>%
  mutate(rich = ifelse(grepl(" spp.", label, fixed = T),
                       paste0("*", sub(" spp.", "", label, fixed = T), "* spp."),
                       paste0("*", label, "*")))

netfig <- ggplot() +
  geom_polygon(data = link.poly, aes(x = x, y = y, group = id),
               fill = "grey80", color = "grey25", linewidth = .2) +
  # boxes
  geom_rect(data = box.low, aes(xmin = -.22, xmax = 0, ymin = bot, ymax = top),
            fill = box.low$colors, color = "grey25", linewidth = .2) +
  geom_rect(data = box.high, aes(xmin = 1, xmax = 1.22, ymin = bot, ymax = top),
            fill = box.high$color, color = "grey25", linewidth = .2) +
  # species names
  geom_text(data = box.low, aes(x = -.24, y = (top + bot)/2, label = label),
            hjust = 1, family = "serif", fontface = "italic", size = 4) +
  geom_richtext(data = box.high, aes(x = 1.23, y = (top + bot)/2, label = rich),
                hjust = 0, family = "serif", size = 4.5,
                fill = NA, label.color = NA) +
  # family bars
  geom_rect(data = bar.low, aes(xmin = -.62, xmax = -.59, ymin = bot, ymax = top),
            fill = bar.low$colors, color = "grey25", linewidth = .2) +
  geom_text(data = bar.low, aes(x = -.68, y = (top + bot)/2, label = label),
            angle = 90, family = "serif", size = 5.5) +
  geom_rect(data = bar.high, aes(xmin = 1.74, xmax = 1.77, ymin = bot, ymax = top),
            fill = bar.high$color, color = "grey25", linewidth = .2) +
  geom_text(data = bar.high, aes(x = 1.83, y = (top + bot)/2, label = label),
            angle = 270, family = "serif", size = 5) +
  geom_text(data = fam.high, aes(x = 1.97, y = y, label = label),
            angle = 270, family = "serif", size = 5.5) +
  scale_x_continuous(limits = c(-.74, 2.03), expand = c(0, 0)) +
  scale_y_continuous(expand = c(.01, .01)) +
  theme_void()

netfig

ggsave("figures/figure1_network.png", plot = netfig, height = 10, width = 8.5, unit = "in", bg = "white")

# 6. caterpillar tables + checks ####

# caterpillars per caterpillar family in the network
yo <- cbind.data.frame(spec.low, tot = rowSums(exp(cc.bip) - 1))

yy <- yo %>%
  group_by(catFamily) %>%
  summarise(total = sum(tot))

table(cc$catSpecies, cc$hostNative)

write.csv(as.data.frame(table(cc$catSpecies)),
          file = "figures/catTable.csv",
          row.names = F)

write.csv(as.data.frame(table(cc$catSpecies, cc$hostNative)) %>%
            pivot_wider(id_cols = Var1,
                        names_from = Var2,
                        values_from = Freq,
                        values_fill = 0),
          file = "figures/catTable2.csv",
          row.names = T)

# 7. presentation versions ####
# black backgrounds for talks; not part of the paper. uncomment to use
# (column names updated to the fig_data() objects: pts$resid, summ$rate)

# pupal weight, overall only
# ggplot(data = fd.pw$pts[fd.pw$pts$hostFamily == "Overall", ], aes(x = 1, y = resid, fill = hostNative)) +
#   geom_hline(aes(yintercept = 0), color = "white", alpha = 1) +
#   geom_split_violin(drop = F, width = .9, alpha = .8, color = "white") +
#   geom_point(data = fd.pw$pts[fd.pw$pts$hostFamily == "Overall" & fd.pw$pts$hostNative == "native", ],
#              position = position_jitternudge(width = 0.1,
#                                              seed = 1234, x = -0.15,
#                                              nudge.from = "jittered"),
#              color = "lightgreen", alpha = .5, size = 1.5) +
#   geom_point(data = fd.pw$pts[fd.pw$pts$hostFamily == "Overall" & fd.pw$pts$hostNative == "exotic", ],
#              position = position_jitternudge(width = 0.1,
#                                              seed = 1234, x = 0.15,
#                                              nudge.from = "jittered"),
#              color = "lightblue", alpha = .5, size = 1.5) +
#   theme_tufte() +
#   scale_fill_manual(values = cols.ne) +
#   geom_errorbar(data = fd.pw$summ[fd.pw$summ$hostFamily == "Overall", ],
#                 aes(ymin = q05, ymax = q95, x = 1,
#                     group = hostNative, color = hostNative),
#                 width = .2, linewidth = 1.4,
#                 position = position_dodge(width = .5),
#                 inherit.aes = F) +
#   geom_point(data = fd.pw$summ[fd.pw$summ$hostFamily == "Overall", ],
#              aes(y = rate, group = hostNative, x = 1, color = hostNative),
#              size = 5,
#              position = position_dodge(width = .5),
#              inherit.aes = F) +
#   scale_color_manual(values = c("darkgreen", "#170C6A")) +
#   theme(legend.position = "none",
#         axis.text = element_text(size = 18, color = "white"),
#         plot.background = element_rect(fill = "black"),
#         axis.ticks = element_blank(),
#         axis.title.x = element_blank())

# parasitism, by family
# ggplot(data = fd.toid$summ[fd.toid$summ$hostFamily != "Overall", ], aes(x = hostFamily, y = rate, group = hostNative)) +
#   geom_hline(aes(yintercept = 0),color = "white", alpha = 1) +
#   geom_errorbar(aes(ymin = q05, ymax = q95, color = hostNative),
#                 width = .25, linewidth = 1.3, alpha = .8,
#                 position = position_dodge(width = .5)) +
#   geom_point(position = position_dodge(width = .5),
#              aes(color = hostNative), size = 5, alpha = .9) +
#   theme_tufte() +
#   scale_color_manual(values = c("lightgreen", "lightblue")) +
#   theme(legend.position = "none",
#         axis.text = element_text(size = 18, color = "white"),
#         plot.background = element_rect(fill = "black"),
#         axis.ticks = element_blank(),
#         axis.title.x = element_blank(),
#         axis.text.x = element_text(color = "white", size = 24, face = "bold"))

# pupation, overall only
# ggplot(data = fd.pupa$summ[fd.pupa$summ$hostFamily == "Overall", ], aes(x = hostFamily, y = rate, group = hostNative)) +
#   geom_hline(aes(yintercept = 0),color = "white", alpha = 1) +
#   geom_errorbar(aes(ymin = q05, ymax = q95, color = hostNative),
#                 width = .25, linewidth = 1.3, alpha = .8,
#                 position = position_dodge(width = .5)) +
#   geom_point(position = position_dodge(width = .5),
#              aes(color = hostNative), size = 5, alpha = .9) +
#   theme_tufte() +
#   scale_color_manual(values = c("lightgreen", "lightblue")) +
#   theme(legend.position = "none",
#         axis.text = element_text(size = 18, color = "white"),
#         plot.background = element_rect(fill = "black"),
#         axis.ticks = element_blank(),
#         axis.title.x = element_blank())

# clay decoys
# ggplot(data = clay.fig, aes(x = ratio, y = struck)) +
#   geom_ribbon(data = curve.c, aes(ymin = lwr, ymax = upr, x = ratio),
#               inherit.aes = F, alpha = .5, fill = "pink") +
#   geom_line(data = curve.c, aes(x = ratio, y = fit), inherit.aes = F,
#             color = "maroon", linewidth = 1.1) +
#   geom_point(aes(size = checks), color = "pink") +
#   theme_tufte() +
#   ylab("Proportion of decoys attacked\n") +
#   xlab("\nVegetation provenance") +
#   scale_x_continuous(breaks = eq.clay + c(-1.5, 0, 1.5),
#                      labels = c("more\nnative", "equal", "more\nexotic")) +
#   theme(text = element_text(size = 18, color = "white"),
#         legend.position = "none",
#         axis.text = element_text(color = "white", size = 18),
#         axis.ticks.x = element_blank(),
#         axis.ticks.y = element_line(color = "white"),
#         axis.line = element_line(color = "white"),
#         axis.title.x = element_blank(),
#         plot.background = element_rect(fill = "black"))