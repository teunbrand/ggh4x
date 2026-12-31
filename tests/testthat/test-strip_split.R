test_that("split strips fit their placement in an incomplete wrap", {
  panels <- data.frame(
    group = factor(rep(c("Long label", "R", "C"), c(2, 2, 1)),
                   levels = c("Long label", "R", "C")),
    condition = c("L", "P", "L", "P", "L"),
    value = seq_len(5)
  )
  plot <- ggplot(panels, aes(value, value)) + geom_point()
  opposite_axis <- c(left = "top", right = "top", top = "left", bottom = "left")

  for (placement in c("inside", "outside")) {
    for (side in names(opposite_axis)) {
      wrapped <- plot +
        facet_wrap2(
          vars(group, condition), nrow = 3, ncol = 2,
          strip = strip_split(c(side, opposite_axis[[side]]))
        ) +
        theme(
          strip.placement = placement,
          strip.text.y.left = element_text(angle = 0),
          strip.text.y.right = element_text(angle = 0)
        )
      table <- ggplotGrob(wrapped)
      prefix <- paste0("^strip-", substr(side, 1L, 1L), "-")
      strips <- grep(prefix, table$layout$name)
      expect_length(strips, 3L)

      if (side == "right") {
        panel_indices <- grep("^panel-", table$layout$name)
        occupied <- !vapply(
          table$grobs[panel_indices], inherits, logical(1), "zeroGrob"
        )
        panel_layout <- table$layout[panel_indices[occupied], ]
        right_edge <- tapply(panel_layout$r, panel_layout$t, max)
        strip_layout <- table$layout[strips, ]
        gap <- if (placement == "inside") 1L else 3L
        expect_equal(
          strip_layout$l,
          as.integer(right_edge[as.character(strip_layout$t)]) + gap
        )
      }

      if (side %in% c("left", "right")) {
        locations <- table$layout$l[strips]
        sizes <- table$widths[sort(unique(locations))]
        grob_size <- grid::grobWidth
        convert_size <- grid::convertWidth
      } else {
        locations <- table$layout$t[strips]
        sizes <- table$heights[sort(unique(locations))]
        grob_size <- grid::grobHeight
        convert_size <- grid::convertHeight
      }
      required <- vapply(table$grobs[strips], function(grob) {
        convert_size(grob_size(grob), "cm", valueOnly = TRUE)
      }, numeric(1))
      expect_equal(
        convert_size(sizes, "cm", valueOnly = TRUE),
        as.numeric(tapply(required, locations, max))
      )
    }
  }
})
