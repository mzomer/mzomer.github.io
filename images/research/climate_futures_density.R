suppressMessages({library(tidyverse)})
args = commandArgs(trailingOnly = TRUE)
csv = args[1]; out = args[2]; per = args[3]; win = args[4]
cols = c("Warm–wet" = args[5], "Hot–dry" = args[6]); al = as.numeric(args[7])
d = read_csv(csv, show_col_types = FALSE) %>%
  filter(park == "jotr", period == per, window == win, future %in% c("HotDry_ec-earth3_ssp370", "WarmWet_fgoals-g3_ssp370")) %>%
  mutate(type = factor(if_else(str_detect(future, "^WarmWet"), "Warm–wet", "Hot–dry"), levels = names(cols)))
p = ggplot(d, aes(pr_mm, colour = type, fill = type, group = future)) +
  geom_density(alpha = al, linewidth = 1) +
  scale_colour_manual(values = cols, name = NULL) +
  scale_fill_manual(values = cols, name = NULL) +
  scale_x_continuous(limits = c(0, 600), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Annual precipitation (mm)", y = NULL) +
  theme_minimal(base_size = 15) +
  theme(legend.position = "inside", legend.position.inside = c(0.98, 0.98), legend.justification = c(1, 1), legend.background = element_rect(fill = "white", colour = NA), plot.background = element_rect(fill = "white", colour = NA),
        axis.text.y = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major = element_blank(), plot.margin = margin(2, 16, 6, 8))
ggsave(out, p, width = 5.2, height = 3.4, dpi = 300, bg = "white")
cat("ok\n")
