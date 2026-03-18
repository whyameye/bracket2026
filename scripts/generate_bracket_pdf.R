# =============================================================================
# generate_bracket_pdf.R
#
# Draws a standard NCAA tournament bracket visualization and saves it as a PDF.
#
# Function: generate_bracket_pdf(picks, title, filename)
#
# Arguments:
#   picks    - Named list with elements: first_four, r64, r32, s16, e8, f4, champion
#   title    - Character string for the bracket title
#   filename - Output filename (without .pdf); written to output/{filename}.pdf
#
# Layout:
#   Left side (x = 0..5):  East (top), South (bottom)
#   Right side (x = 10..5): Midwest (top, mirrored), West (bottom, mirrored)
#   Center (x ~5):          Final Four and Championship
# =============================================================================

library(ggplot2)
library(grid)

# -----------------------------------------------------------------------------
# Seed numbers for each of the 32 first-round slots (slots 1–32)
# Indexed 1-based; each entry is c(top_seed, bottom_seed)
# -----------------------------------------------------------------------------
SLOT_SEEDS <- list(
  # East region (slots 1-8)
  c(1, 16), c(8, 9), c(5, 12), c(4, 13),
  c(6, 11), c(3, 14), c(7, 10), c(2, 15),
  # South region (slots 9-16)
  c(1, 16), c(8, 9), c(5, 12), c(4, 13),
  c(6, 11), c(3, 14), c(7, 10), c(2, 15),
  # Midwest region (slots 17-24)
  c(1, 16), c(8, 9), c(5, 12), c(4, 13),
  c(6, 11), c(3, 14), c(7, 10), c(2, 15),
  # West region (slots 25-32)
  c(1, 16), c(8, 9), c(5, 12), c(4, 13),
  c(6, 11), c(3, 14), c(7, 10), c(2, 15)
)

# Team names for the 32 first-round slots (top team, bottom team)
SLOT_TEAMS <- list(
  # East region (slots 1-8): Duke(1), Ohio St(8), St. John's(5), Kansas(4),
  #   Louisville(6), Michigan St(3), UCLA(7), UConn(2)
  c("Duke",          "Siena"),
  c("Ohio State",    "TCU"),
  c("St. John's",    "Northern Iowa"),
  c("Kansas",        "Cal Baptist"),
  c("Louisville",    "South Florida"),
  c("Michigan State","North Dakota State"),
  c("UCLA",          "UCF"),
  c("UConn",         "Furman"),
  # South region (slots 9-16): Florida(1), Clemson(8), Vanderbilt(5), Nebraska(4),
  #   N.Carolina(6), Illinois(3), Saint Mary's(7), Houston(2)
  c("Florida",       "FF Lehigh/Prairie View"),
  c("Clemson",       "Iowa"),
  c("Vanderbilt",    "McNeese"),
  c("Nebraska",      "Troy"),
  c("North Carolina","VCU"),
  c("Illinois",      "Pennsylvania"),
  c("Saint Mary's",  "Texas A&M"),
  c("Houston",       "Idaho"),
  # West region (slots 17-24): Arizona(1), Villanova(8), Wisconsin(5), Arkansas(4),
  #   BYU(6), Gonzaga(3), Miami(7), Purdue(2)
  c("Arizona",       "Long Island"),
  c("Villanova",     "Utah State"),
  c("Wisconsin",     "High Point"),
  c("Arkansas",      "Hawai'i"),
  c("BYU",           "FF NC State/Texas"),
  c("Gonzaga",       "Kennesaw State"),
  c("Miami Hurricanes","Missouri"),
  c("Purdue",        "Queens"),
  # Midwest region (slots 25-32): Michigan(1), Georgia(8), Texas Tech(5), Alabama(4),
  #   Tennessee(6), Virginia(3), Kentucky(7), Iowa St(2)
  c("Michigan",      "FF Howard/UMBC"),
  c("Georgia",       "Saint Louis"),
  c("Texas Tech",    "Akron"),
  c("Alabama",       "Hofstra"),
  c("Tennessee",     "FF SMU/Miami OH"),
  c("Virginia",      "Wright State"),
  c("Kentucky",      "Santa Clara"),
  c("Iowa State",    "Tennessee State")
)

# First Four matchup labels (used when teams haven't been replaced yet)
FIRST_FOUR_LABELS <- c(
  "NC State/Texas",      # slot 21 bottom (index 1) — West BYU 11-seed
  "Howard/UMBC",         # slot 25 bottom (index 2) — Midwest Michigan 16-seed
  "SMU/Miami OH",        # slot 29 bottom (index 3) — Midwest Tennessee 11-seed
  "Lehigh/Prairie View"  # slot 9  bottom (index 4) — South Florida 16-seed
)

# =============================================================================
# generate_bracket_pdf()
# =============================================================================
generate_bracket_pdf <- function(picks, title, filename) {

  # ---------------------------------------------------------------------------
  # 0. Validate / unpack picks
  # ---------------------------------------------------------------------------
  stopifnot(
    is.list(picks),
    all(c("first_four", "r64", "r32", "s16", "e8", "f4", "champion") %in% names(picks))
  )
  stopifnot(length(picks$first_four) == 4)
  stopifnot(length(picks$r64)        == 32)
  stopifnot(length(picks$r32)        == 16)
  stopifnot(length(picks$s16)        == 8)
  stopifnot(length(picks$e8)         == 4)
  stopifnot(length(picks$f4)         == 2)
  stopifnot(length(picks$champion)   == 1)

  # ---------------------------------------------------------------------------
  # 1. Coordinate system
  #
  # The page is 17 x 11 inches (landscape). We use a coordinate system where:
  #   x: 0 (far left) .. 100 (far right)
  #   y: 0 (bottom)   .. 100 (top)
  #
  # Rounds on the LEFT side advance left -> right (R64 at x=0, E8 at x=16)
  # Rounds on the RIGHT side advance right -> left (R64 at x=100, E8 at x=84)
  # Final Four and Championship occupy the center.
  #
  # Each matchup slot occupies a vertical band:
  #   - Each team box has height BOX_H
  #   - Vertical gap between the two teams in a matchup: BOX_GAP
  #   - Each R64 matchup occupies: 2*BOX_H + BOX_GAP = MATCH_H
  #   - Between consecutive R64 matchups: MATCH_SEP
  #
  # For 8 slots per region half, with an inter-region gap:
  #   Top region: slots 1-8,  bottom y starting at Y_TOP_START
  #   Bot region: slots 9-16, bottom y starting at Y_BOT_START
  # ---------------------------------------------------------------------------

  PAGE_W <- 17   # inches
  PAGE_H <- 11   # inches

  # Visual constants (in coordinate units 0-100)
  BOX_H      <- 1.85    # height of one team label box
  BOX_GAP    <- 0.0     # gap between two teams within a matchup (they share a line)
  MATCH_H    <- 2 * BOX_H + BOX_GAP  # total height of one matchup (= 3.7)
  MATCH_SEP  <- 1.3     # vertical space between consecutive matchups in same region

  # Round x-positions for LEFT side (R64..E8 left-to-right)
  # Layout: 4 left rounds + center region + 4 right rounds across 100 units.
  # Center corridor = 100 - 8*COL_W for the FF + Championship boxes.
  # With COL_W=11, center = 100 - 8*11 = 12 units -- too narrow.
  # With COL_W=10, center = 100 - 8*10 = 20 units -- fits 3 small boxes.
  # We use COL_W=10.5 and BOX_W=9.5 (1 unit gap between rounds for lines).
  COL_W <- 10.5
  BOX_W <- 9.8    # box width: leaves ~0.7 unit gap per side for connectors

  LX <- c(
    r64  = 0,
    r32  = COL_W,
    s16  = COL_W * 2,
    e8   = COL_W * 3
  )
  BOX_W_R64 <- BOX_W
  BOX_W_R32 <- BOX_W
  BOX_W_S16 <- BOX_W
  BOX_W_E8  <- BOX_W

  # Round x-positions for RIGHT side (mirrored, R64..E8 right-to-left)
  # RX[round] = left edge of that round's boxes on the right side
  RX <- c(
    r64  = 100 - BOX_W,
    r32  = 100 - COL_W - BOX_W,
    s16  = 100 - 2 * COL_W - BOX_W,
    e8   = 100 - 3 * COL_W - BOX_W
  )
  # RX["e8"] = 100 - 3*10.5 - 9.8 = 100 - 31.5 - 9.8 = 58.7  (left edge of right E8 box)
  # LX["e8"] + BOX_W = 3*10.5 + 9.8 = 31.5 + 9.8 = 41.3      (right edge of left E8 box)
  # Center corridor: 41.3 to 58.7 = 17.4 units wide

  # Final Four and Championship boxes sit in the center corridor.
  # Corridor: left E8 right edge at (LX["e8"]+BOX_W), right E8 left edge at RX["e8"]
  # Layout left-to-right: [left FF box] [gap] [Championship] [gap] [right FF box]
  # All three boxes are placed symmetrically around x=50.
  CENTER_CORRIDOR_L <- LX["e8"] + BOX_W   # ~41.3
  CENTER_CORRIDOR_R <- RX["e8"]            # ~58.7
  CORRIDOR_W <- CENTER_CORRIDOR_R - CENTER_CORRIDOR_L  # ~17.4 units

  CHP_W  <- 5.0    # Championship box width
  FF_W   <- 5.0    # Final Four box width
  # Three boxes fit side-by-side with small gaps:
  # Total boxes = 3 * 5 = 15; corridor = 17.4; leftover = 2.4 → 0.6 gap each side + 0.6 between
  FF_BOX_GAP <- (CORRIDOR_W - 3 * FF_W) / 4  # equal spacing

  FF_LX  <- CENTER_CORRIDOR_L + FF_BOX_GAP               # left FF left edge
  CHP_X  <- FF_LX + FF_W + FF_BOX_GAP                    # championship left edge
  FF_RX  <- CHP_X + CHP_W + FF_BOX_GAP                   # right FF left edge

  # ---------------------------------------------------------------------------
  # Y positioning for 8 slots per region (top region = upper half of page)
  # We want:
  #   - A title margin at top (~5 units)
  #   - East   region: rows 1-8, occupying the upper portion
  #   - South  region: rows 9-16, occupying the lower portion
  #   - A center gap between the two regions
  # ---------------------------------------------------------------------------

  # Total height budget per half-page (two regions stacked)
  TITLE_H   <- 7.0          # space at top for title + round labels
  REGION_LABEL_H <- 2.5     # space above first slot for the region name
  INTER_REGION_GAP <- 3.0   # gap between East bottom and South top

  # Each region: 8 matchups.  Heights per matchup = MATCH_H, between = MATCH_SEP
  # region_height = 8 * MATCH_H + 7 * MATCH_SEP
  REGION_H <- 8 * MATCH_H + 7 * MATCH_SEP

  # Available y space for both regions (0 = bottom, 100 = top)
  # Top margin for title
  Y_TOP    <- 100 - TITLE_H
  # East region occupies: Y_EAST_TOP down to Y_EAST_BOT
  Y_EAST_TOP  <- Y_TOP - REGION_LABEL_H
  Y_EAST_BOT  <- Y_EAST_TOP - REGION_H
  # South region occupies: Y_SOUTH_TOP down to Y_SOUTH_BOT
  Y_SOUTH_TOP <- Y_EAST_BOT - INTER_REGION_GAP
  Y_SOUTH_BOT <- Y_SOUTH_TOP - REGION_H

  # ---------------------------------------------------------------------------
  # Helper: y-center of the top team box for a given slot (1-indexed within region)
  # slot_in_region: 1..8
  # region_top_y: y coordinate of the top of the first slot in this region
  # ---------------------------------------------------------------------------
  slot_top_team_y <- function(slot_in_region, region_top_y) {
    # Slots run top to bottom; slot 1 is at the top
    offset <- (slot_in_region - 1) * (MATCH_H + MATCH_SEP)
    y_top_of_matchup <- region_top_y - offset
    y_top_of_matchup - BOX_H / 2   # center of top team box
  }
  slot_bot_team_y <- function(slot_in_region, region_top_y) {
    slot_top_team_y(slot_in_region, region_top_y) - BOX_H
  }
  slot_mid_y <- function(slot_in_region, region_top_y) {
    # y midpoint between the two teams (where the connector line ends)
    y_top <- slot_top_team_y(slot_in_region, region_top_y)
    y_bot <- slot_bot_team_y(slot_in_region, region_top_y)
    (y_top + y_bot) / 2
  }

  # ---------------------------------------------------------------------------
  # Data frames we will build up and then pass to ggplot
  # ---------------------------------------------------------------------------
  boxes_df  <- data.frame()   # rectangles
  labels_df <- data.frame()   # team name text
  lines_df  <- data.frame()   # connector lines
  rlabels_df <- data.frame()  # round/region header text

  # ---------------------------------------------------------------------------
  # Helper: append a team box + label
  #   x, y     = center of the box
  #   w, h     = box width/height
  #   team     = team name string
  #   seed     = integer seed number (NA for rounds > R64)
  #   is_winner = logical — bold/highlight winners
  #   hjust    = text hjust (0 = left-aligned inside box)
  # ---------------------------------------------------------------------------
  add_box <- function(x_left, y_center, w, h, team, seed = NA,
                      is_winner = FALSE, align = "left") {
    # box rectangle
    new_box <- data.frame(
      xmin      = x_left,
      xmax      = x_left + w,
      ymin      = y_center - h / 2,
      ymax      = y_center + h / 2,
      is_winner = is_winner,
      stringsAsFactors = FALSE
    )
    boxes_df <<- rbind(boxes_df, new_box)

    # label text
    seed_str <- if (!is.na(seed)) paste0("(", seed, ") ") else ""
    label    <- paste0(seed_str, team)
    if (align == "left") {
      tx    <- x_left + 0.5
      hjust <- 0
    } else {
      tx    <- x_left + w - 0.5
      hjust <- 1
    }
    new_label <- data.frame(
      x         = tx,
      y         = y_center,
      label     = label,
      is_winner = is_winner,
      hjust     = hjust,
      stringsAsFactors = FALSE
    )
    labels_df <<- rbind(labels_df, new_label)
  }

  # ---------------------------------------------------------------------------
  # Helper: add a horizontal + vertical connector line segment from a match
  # outcome box to the next-round box edge
  # ---------------------------------------------------------------------------
  add_hline <- function(x1, x2, y) {
    lines_df <<- rbind(lines_df, data.frame(x = x1, xend = x2, y = y, yend = y))
  }
  add_vline <- function(x, y1, y2) {
    lines_df <<- rbind(lines_df, data.frame(x = x, xend = x, y = y1, yend = y2))
  }

  # ---------------------------------------------------------------------------
  # Helper: resolve winner name for a given round/slot
  #   round: "r64", "r32", "s16", "e8", "f4", "champion"
  #   idx:   1-based index within that round's vector
  # ---------------------------------------------------------------------------
  winner <- function(round, idx) {
    picks[[round]][idx]
  }

  # ---------------------------------------------------------------------------
  # 2. Build the bracket structure
  #
  # We define a function that draws one "side" (left or right) for one region.
  # It handles all 5 rounds (R64..E8) for 8 first-round matchups.
  #
  # Parameters:
  #   slot_offset: 0-based offset into r64 picks (0=East, 8=South, 16=Midwest, 24=West)
  #   r32_offset, s16_offset, e8_offset: analogous offsets
  #   region_top_y: y of top of the first R64 matchup in this region
  #   side: "left" or "right" (controls box x and connector direction)
  # ---------------------------------------------------------------------------

  draw_region <- function(slot_offset, r32_offset, s16_offset, e8_offset,
                          region_top_y, side, region_name) {

    is_left  <- (side == "left")
    x_r64    <- if (is_left) LX["r64"] else RX["r64"]
    x_r32    <- if (is_left) LX["r32"] else RX["r32"]
    x_s16    <- if (is_left) LX["s16"] else RX["s16"]
    x_e8     <- if (is_left) LX["e8"]  else RX["e8"]
    bw       <- BOX_W_R64   # same width for all rounds in this design

    # Region label
    rlabels_df <<- rbind(rlabels_df, data.frame(
      x         = if (is_left) x_r64 + bw / 2 else x_r64 + bw / 2,
      y         = region_top_y + BOX_H + 1.0,
      label     = region_name,
      type      = "region",
      stringsAsFactors = FALSE
    ))

    # ---- R64: 8 matchups ------------------------------------------------
    # Matchup pairs for R64 bracket structure:
    # Within 8 slots: pairs are (1,2),(3,4),(5,6),(7,8) -> 4 R32 matchups
    # Within 4 R32 slots: pairs (1,2),(3,4) -> 2 S16 matchups
    # Within 2 S16 slots: pair (1,2) -> 1 E8 matchup

    for (s in 1:8) {
      slot_global <- slot_offset + s  # global slot index (1..32)

      top_team    <- SLOT_TEAMS[[slot_global]][1]
      bot_team    <- SLOT_TEAMS[[slot_global]][2]
      seeds       <- SLOT_SEEDS[[slot_global]]
      top_seed    <- seeds[1]
      bot_seed    <- seeds[2]

      # Substitute First Four winners where applicable
      # Slot 1 bottom  -> first_four[2] (Howard/UMBC winner)
      # Slot 5 bottom  -> first_four[1] (NC State/Texas winner)
      # Slot 17 bottom -> first_four[4] (Lehigh/Prairie View winner)
      # Slot 21 bottom -> first_four[3] (SMU/Miami OH winner)
      # These slots have "FF ..." as placeholder; replace with actual winner
      if (grepl("^FF ", bot_team)) {
        ff_idx <- switch(as.character(slot_global),
          "9"  = 4,   # South Florida (1-seed) vs Lehigh/Prairie View FF winner
          "21" = 1,   # West BYU (6-seed)      vs NC State/Texas FF winner
          "25" = 2,   # Midwest Michigan (1-seed) vs Howard/UMBC FF winner
          "29" = 3,   # Midwest Tennessee (6-seed) vs SMU/Miami OH FF winner
          NA
        )
        if (!is.na(ff_idx)) {
          bot_team <- picks$first_four[ff_idx]
          bot_seed <- 16  # First Four winners are always a 16 or 11 seed
          # Adjust seed for 11-seed First Four games
          if (slot_global == 21) bot_seed <- 11
          if (slot_global == 29) bot_seed <- 11
        }
      }

      r64_winner <- winner("r64", slot_global)

      y_top <- slot_top_team_y(s, region_top_y)
      y_bot <- slot_bot_team_y(s, region_top_y)
      y_mid <- (y_top + y_bot) / 2

      # Top team box
      top_is_winner <- (!is.na(r64_winner) && r64_winner == top_team)
      add_box(x_r64, y_top, bw, BOX_H, top_team, top_seed,
              is_winner = top_is_winner,
              align = if (is_left) "left" else "right")

      # Bottom team box
      bot_is_winner <- (!is.na(r64_winner) && r64_winner == bot_team)
      add_box(x_r64, y_bot, bw, BOX_H, bot_team, bot_seed,
              is_winner = bot_is_winner,
              align = if (is_left) "left" else "right")

      # Connector lines from R64 to R32:
      # A horizontal line extends from the right edge of top box, goes right,
      # meets the vertical line at the midpoint between the pair's two y-mids.
      # For right side, lines extend leftward instead.
      connector_x <- if (is_left) x_r64 + bw else x_r64  # edge of box
      next_x      <- if (is_left) x_r32        else x_r32 + bw  # edge of next-round box

      # Horizontal lines from each team box edge to connector x
      add_hline(connector_x, next_x, y_top)
      add_hline(connector_x, next_x, y_bot)
      # Vertical line connecting the two horizontal lines
      add_vline(next_x, y_bot, y_top)
    }

    # ---- R32: 4 matchups ------------------------------------------------
    # Matchup s in R32 comes from R64 slots (2s-1) and (2s): their y-mids
    for (s in 1:4) {
      r64_s1   <- 2 * s - 1   # R64 slot index within region (1-based)
      r64_s2   <- 2 * s

      y_top    <- slot_mid_y(r64_s1, region_top_y)
      y_bot    <- slot_mid_y(r64_s2, region_top_y)
      y_mid    <- (y_top + y_bot) / 2

      r32_global <- r32_offset + s
      r32_winner <- winner("r32", r32_global)

      # Determine which team names are in this R32 matchup
      # They are the R64 winners for those two slots
      r64_w1 <- winner("r64", slot_offset + r64_s1)
      r64_w2 <- winner("r64", slot_offset + r64_s2)

      top_is_winner <- (!is.na(r32_winner) && !is.na(r64_w1) && r32_winner == r64_w1)
      bot_is_winner <- (!is.na(r32_winner) && !is.na(r64_w2) && r32_winner == r64_w2)

      add_box(x_r32, y_top, bw, BOX_H,
              ifelse(!is.na(r64_w1), r64_w1, "?"),
              seed = NA, is_winner = top_is_winner,
              align = if (is_left) "left" else "right")
      add_box(x_r32, y_bot, bw, BOX_H,
              ifelse(!is.na(r64_w2), r64_w2, "?"),
              seed = NA, is_winner = bot_is_winner,
              align = if (is_left) "left" else "right")

      connector_x <- if (is_left) x_r32 + bw else x_r32
      next_x      <- if (is_left) x_s16       else x_s16 + bw

      add_hline(connector_x, next_x, y_top)
      add_hline(connector_x, next_x, y_bot)
      add_vline(next_x, y_bot, y_top)
    }

    # ---- Sweet 16: 2 matchups -------------------------------------------
    for (s in 1:2) {
      r32_s1   <- 2 * s - 1
      r32_s2   <- 2 * s

      # y positions: midpoints of the two R32 matchups that feed this S16 slot
      r64_s1_of_r32_s1 <- 2 * r32_s1 - 1
      r64_s2_of_r32_s1 <- 2 * r32_s1
      r64_s1_of_r32_s2 <- 2 * r32_s2 - 1
      r64_s2_of_r32_s2 <- 2 * r32_s2

      y_r32_1 <- (slot_mid_y(r64_s1_of_r32_s1, region_top_y) +
                  slot_mid_y(r64_s2_of_r32_s1, region_top_y)) / 2
      y_r32_2 <- (slot_mid_y(r64_s1_of_r32_s2, region_top_y) +
                  slot_mid_y(r64_s2_of_r32_s2, region_top_y)) / 2

      y_top <- y_r32_1
      y_bot <- y_r32_2

      s16_global <- s16_offset + s
      s16_winner <- winner("s16", s16_global)

      r32_w1 <- winner("r32", r32_offset + r32_s1)
      r32_w2 <- winner("r32", r32_offset + r32_s2)

      top_is_winner <- (!is.na(s16_winner) && !is.na(r32_w1) && s16_winner == r32_w1)
      bot_is_winner <- (!is.na(s16_winner) && !is.na(r32_w2) && s16_winner == r32_w2)

      add_box(x_s16, y_top, bw, BOX_H,
              ifelse(!is.na(r32_w1), r32_w1, "?"),
              seed = NA, is_winner = top_is_winner,
              align = if (is_left) "left" else "right")
      add_box(x_s16, y_bot, bw, BOX_H,
              ifelse(!is.na(r32_w2), r32_w2, "?"),
              seed = NA, is_winner = bot_is_winner,
              align = if (is_left) "left" else "right")

      connector_x <- if (is_left) x_s16 + bw else x_s16
      next_x      <- if (is_left) x_e8        else x_e8 + bw

      add_hline(connector_x, next_x, y_top)
      add_hline(connector_x, next_x, y_bot)
      add_vline(next_x, y_bot, y_top)
    }

    # ---- Elite 8: 1 matchup --------------------------------------------
    # y positions: midpoints of the two S16 matchups
    y_s16_1 <- (
      (slot_mid_y(1, region_top_y) + slot_mid_y(2, region_top_y)) / 2 +
      (slot_mid_y(3, region_top_y) + slot_mid_y(4, region_top_y)) / 2
    ) / 2
    y_s16_2 <- (
      (slot_mid_y(5, region_top_y) + slot_mid_y(6, region_top_y)) / 2 +
      (slot_mid_y(7, region_top_y) + slot_mid_y(8, region_top_y)) / 2
    ) / 2

    y_top <- y_s16_1
    y_bot <- y_s16_2

    e8_global  <- e8_offset
    e8_winner  <- winner("e8", e8_global)

    s16_w1 <- winner("s16", s16_offset + 1)
    s16_w2 <- winner("s16", s16_offset + 2)

    top_is_winner <- (!is.na(e8_winner) && !is.na(s16_w1) && e8_winner == s16_w1)
    bot_is_winner <- (!is.na(e8_winner) && !is.na(s16_w2) && e8_winner == s16_w2)

    add_box(x_e8, y_top, bw, BOX_H,
            ifelse(!is.na(s16_w1), s16_w1, "?"),
            seed = NA, is_winner = top_is_winner,
            align = if (is_left) "left" else "right")
    add_box(x_e8, y_bot, bw, BOX_H,
            ifelse(!is.na(s16_w2), s16_w2, "?"),
            seed = NA, is_winner = bot_is_winner,
            align = if (is_left) "left" else "right")

    # Connector from E8 to Final Four:
    # Connector from E8 to Final Four:
    # Horizontal lines from the E8 box outer edge to a vertical bar at the FF box near edge.
    # The vertical bar links the two E8 matchup participants.
    # A center horizontal line then runs from the vertical bar's midpoint into the FF box.
    connector_x <- if (is_left) x_e8 + bw else x_e8      # outer edge of E8 box
    ff_near_x   <- if (is_left) FF_LX      else FF_RX + FF_W  # near edge of FF box

    e8_mid <- (y_top + y_bot) / 2
    # Two horizontal lines (one per E8 team) from E8 box edge to the vertical bar
    add_hline(connector_x, ff_near_x, y_top)
    add_hline(connector_x, ff_near_x, y_bot)
    # Vertical bar at the FF near edge connecting the two horizontal lines
    add_vline(ff_near_x, y_bot, y_top)
    # Center horizontal line from bar midpoint into the FF box interior
    ff_far_x <- if (is_left) FF_LX + FF_W / 2 else FF_RX + FF_W / 2
    add_hline(ff_near_x, ff_far_x, e8_mid)
  }

  # ---------------------------------------------------------------------------
  # 3. Final Four and Championship boxes
  # ---------------------------------------------------------------------------
  draw_center <- function() {
    # Compute E8 midpoint y for each region using the same helper as draw_region.
    # This ensures the FF box positions align exactly with the E8 connector lines.
    e8_mid_y_for_region <- function(region_top_y) {
      y_s16_1 <- (
        (slot_mid_y(1, region_top_y) + slot_mid_y(2, region_top_y)) / 2 +
        (slot_mid_y(3, region_top_y) + slot_mid_y(4, region_top_y)) / 2
      ) / 2
      y_s16_2 <- (
        (slot_mid_y(5, region_top_y) + slot_mid_y(6, region_top_y)) / 2 +
        (slot_mid_y(7, region_top_y) + slot_mid_y(8, region_top_y)) / 2
      ) / 2
      # The E8 box centers are at y_s16_1 (top) and y_s16_2 (bottom).
      # The midpoint between them is the E8 connector arrival y.
      list(top = y_s16_1, bot = y_s16_2, mid = (y_s16_1 + y_s16_2) / 2)
    }

    east_e8    <- e8_mid_y_for_region(Y_EAST_TOP)
    south_e8   <- e8_mid_y_for_region(Y_SOUTH_TOP)
    # Midwest and West use same region_top_y as East and South (mirrored layout)
    midwest_e8 <- e8_mid_y_for_region(Y_EAST_TOP)
    west_e8    <- e8_mid_y_for_region(Y_SOUTH_TOP)

    # FF box y-positions: the two E8 mids for each side become the two FF team
    # box centers. This ensures visual alignment with the incoming E8 connectors.
    ff_left_top  <- east_e8$mid
    ff_left_bot  <- south_e8$mid
    ff_right_top <- midwest_e8$mid
    ff_right_bot <- west_e8$mid

    ff_left_mid  <- (ff_left_top  + ff_left_bot)  / 2
    ff_right_mid <- (ff_right_top + ff_right_bot) / 2

    f4_w1      <- winner("f4", 1)
    f4_w2      <- winner("f4", 2)
    e8_east_w  <- winner("e8", 1)
    e8_south_w <- winner("e8", 2)
    e8_mw_w    <- winner("e8", 3)
    e8_west_w  <- winner("e8", 4)
    champ      <- winner("champion", 1)

    # ---- Left FF column (East on top, South on bottom) ----
    ll_top_win <- (!is.na(f4_w1) && !is.na(e8_east_w)  && f4_w1 == e8_east_w)
    ll_bot_win <- (!is.na(f4_w1) && !is.na(e8_south_w) && f4_w1 == e8_south_w)
    add_box(FF_LX, ff_left_top, FF_W, BOX_H,
            ifelse(!is.na(e8_east_w), e8_east_w, "?"),
            is_winner = ll_top_win, align = "left")
    add_box(FF_LX, ff_left_bot, FF_W, BOX_H,
            ifelse(!is.na(e8_south_w), e8_south_w, "?"),
            is_winner = ll_bot_win, align = "left")
    # Vertical bar at the right edge of left FF box, linking the two team y's
    add_vline(FF_LX + FF_W, ff_left_bot, ff_left_top)
    # Connector from vertical bar to Championship left edge (midpoint y)
    add_hline(FF_LX + FF_W, CHP_X, ff_left_mid)

    # ---- Right FF column (Midwest on top, West on bottom) ----
    rl_top_win <- (!is.na(f4_w2) && !is.na(e8_mw_w)   && f4_w2 == e8_mw_w)
    rl_bot_win <- (!is.na(f4_w2) && !is.na(e8_west_w) && f4_w2 == e8_west_w)
    add_box(FF_RX, ff_right_top, FF_W, BOX_H,
            ifelse(!is.na(e8_mw_w), e8_mw_w, "?"),
            is_winner = rl_top_win, align = "right")
    add_box(FF_RX, ff_right_bot, FF_W, BOX_H,
            ifelse(!is.na(e8_west_w), e8_west_w, "?"),
            is_winner = rl_bot_win, align = "right")
    # Vertical bar at the LEFT edge of right FF box (toward center), linking the two teams
    add_vline(FF_RX, ff_right_bot, ff_right_top)
    # Connector from Championship right edge to right FF vertical bar (midpoint y)
    add_hline(CHP_X + CHP_W, FF_RX, ff_right_mid)

    # ---- Championship box (center, between the two FF boxes) ----
    # Place two team boxes (F4 winner 1 on top, F4 winner 2 on bottom)
    # vertically centered in the space between ff_left_mid and ff_right_mid.
    # Since both regions use same y-geometry, ff_left_mid == ff_right_mid numerically
    # only if East and Midwest regions are identical height — which they are (same Y_EAST_TOP).
    # So chp_y is just the single midpoint (same value either way).
    chp_y <- (ff_left_mid + ff_right_mid) / 2

    chp_top_win <- (!is.na(champ) && !is.na(f4_w1) && champ == f4_w1)
    chp_bot_win <- (!is.na(champ) && !is.na(f4_w2) && champ == f4_w2)

    # Offset the two championship team boxes slightly from the midpoint
    chp_offset <- BOX_H * 0.65
    add_box(CHP_X, chp_y + chp_offset, CHP_W, BOX_H,
            ifelse(!is.na(f4_w1), f4_w1, "?"),
            is_winner = chp_top_win, align = "left")
    add_box(CHP_X, chp_y - chp_offset, CHP_W, BOX_H,
            ifelse(!is.na(f4_w2), f4_w2, "?"),
            is_winner = chp_bot_win, align = "left")

    # Vertical connecting bar between the two championship team boxes (left edge)
    add_vline(CHP_X,
              chp_y - chp_offset - BOX_H / 2,
              chp_y + chp_offset + BOX_H / 2)

    # Champion label above the championship box
    rlabels_df <<- rbind(rlabels_df, data.frame(
      x     = CHP_X + CHP_W / 2,
      y     = chp_y + chp_offset + BOX_H / 2 + 1.0,
      label = paste0("CHAMPION\n", ifelse(!is.na(champ), champ, "?")),
      type  = "champion",
      stringsAsFactors = FALSE
    ))
  }

  # ---------------------------------------------------------------------------
  # 4. Round header labels (drawn at the top, one per column)
  # ---------------------------------------------------------------------------
  draw_round_labels <- function() {
    # Place round labels below the title, within the TITLE_H band.
    # Title sits at y=98.5 (vjust=1); round labels sit ~2.5 units below that.
    y_label <- 100 - TITLE_H + 2.0

    round_names <- c("R64", "R32", "Sweet 16", "Elite 8", "Final Four", "Championship", "Final Four", "Elite 8", "Sweet 16", "R32", "R64")

    round_xs <- c(
      LX["r64"] + BOX_W_R64 / 2,
      LX["r32"] + BOX_W_R32 / 2,
      LX["s16"] + BOX_W_S16 / 2,
      LX["e8"]  + BOX_W_E8  / 2,
      FF_LX  + FF_W  / 2,
      CHP_X  + CHP_W / 2,
      FF_RX  + FF_W  / 2,
      RX["e8"]  + BOX_W_E8  / 2,
      RX["s16"] + BOX_W_S16 / 2,
      RX["r32"] + BOX_W_R32 / 2,
      RX["r64"] + BOX_W_R64 / 2
    )

    for (i in seq_along(round_names)) {
      rlabels_df <<- rbind(rlabels_df, data.frame(
        x     = round_xs[i],
        y     = y_label,
        label = round_names[i],
        type  = "round",
        stringsAsFactors = FALSE
      ))
    }
  }

  # ---------------------------------------------------------------------------
  # 5. Invoke all drawing routines
  # ---------------------------------------------------------------------------

  # East region: slots 1-8, r32 1-4, s16 1-2, e8 1
  draw_region(
    slot_offset = 0, r32_offset = 0, s16_offset = 0, e8_offset = 1,
    region_top_y = Y_EAST_TOP,
    side = "left",
    region_name = "EAST"
  )

  # South region: slots 9-16, r32 5-8, s16 3-4, e8 2
  draw_region(
    slot_offset = 8, r32_offset = 4, s16_offset = 2, e8_offset = 2,
    region_top_y = Y_SOUTH_TOP,
    side = "left",
    region_name = "SOUTH"
  )

  # West region: slots 17-24, r32 9-12, s16 5-6, e8 3
  draw_region(
    slot_offset = 16, r32_offset = 8, s16_offset = 4, e8_offset = 3,
    region_top_y = Y_EAST_TOP,
    side = "right",
    region_name = "WEST"
  )

  # Midwest region: slots 25-32, r32 13-16, s16 7-8, e8 4
  draw_region(
    slot_offset = 24, r32_offset = 12, s16_offset = 6, e8_offset = 4,
    region_top_y = Y_SOUTH_TOP,
    side = "right",
    region_name = "MIDWEST"
  )

  draw_center()
  draw_round_labels()

  # ---------------------------------------------------------------------------
  # 6. Build the ggplot
  # ---------------------------------------------------------------------------

  # Color palette
  COL_BOX_DEFAULT  <- "white"
  COL_BOX_WINNER   <- "#EBF5EB"   # very light green for winners
  COL_BOX_BORDER   <- "#AAAAAA"   # thin gray outline
  COL_LINE         <- "#BBBBBB"   # connector lines
  COL_TEXT_DEFAULT <- "#333333"
  COL_TEXT_WINNER  <- "#1A5C1A"   # dark green for winner text
  COL_REGION_LABEL <- "#1A3A6B"   # dark navy for region labels
  COL_ROUND_LABEL  <- "#555555"
  COL_CHAMP_LABEL  <- "#8B0000"   # dark red for champion
  COL_TITLE        <- "#111111"

  p <- ggplot() +
    # ---- Background ----
    theme_void() +
    theme(
      plot.background  = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      plot.margin      = margin(2, 2, 2, 2, unit = "pt")
    ) +
    # Use a Cartesian coordinate system; the physical page dimensions set by
    # ggsave determine the actual aspect ratio. xlim/ylim pin the data range.
    coord_cartesian(xlim = c(0, 100), ylim = c(0, 100), expand = FALSE) +
    scale_x_continuous(limits = c(0, 100)) +
    scale_y_continuous(limits = c(0, 100))

  # ---- Bracket line segments ----
  if (nrow(lines_df) > 0) {
    p <- p + geom_segment(
      data = lines_df,
      aes(x = x, y = y, xend = xend, yend = yend),
      color     = COL_LINE,
      linewidth = 0.35,
      lineend   = "square"
    )
  }

  # ---- Team boxes ----
  if (nrow(boxes_df) > 0) {
    p <- p + geom_rect(
      data = boxes_df,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
          fill = is_winner),
      color     = COL_BOX_BORDER,
      linewidth = 0.25
    ) +
    scale_fill_manual(
      values = c(`FALSE` = COL_BOX_DEFAULT, `TRUE` = COL_BOX_WINNER),
      guide  = "none"
    )
  }

  # ---- Team name labels ----
  # Split into winner / non-winner for styling
  if (nrow(labels_df) > 0) {
    ldf_norm <- labels_df[!labels_df$is_winner, ]
    ldf_win  <- labels_df[ labels_df$is_winner, ]

    if (nrow(ldf_norm) > 0) {
      p <- p + geom_text(
        data = ldf_norm,
        aes(x = x, y = y, label = label, hjust = hjust),
        vjust    = 0.5,
        size     = 1.85,
        color    = COL_TEXT_DEFAULT,
        family   = "sans",
        fontface = "plain"
      )
    }
    if (nrow(ldf_win) > 0) {
      p <- p + geom_text(
        data = ldf_win,
        aes(x = x, y = y, label = label, hjust = hjust),
        vjust    = 0.5,
        size     = 1.85,
        color    = COL_TEXT_WINNER,
        family   = "sans",
        fontface = "bold"
      )
    }
  }

  # ---- Region / round / champion labels ----
  if (nrow(rlabels_df) > 0) {
    # Round labels
    rl_round <- rlabels_df[rlabels_df$type == "round", ]
    if (nrow(rl_round) > 0) {
      p <- p + geom_text(
        data = rl_round,
        aes(x = x, y = y, label = label),
        hjust    = 0.5, vjust = 0.5,
        size     = 2.2,
        color    = COL_ROUND_LABEL,
        family   = "sans",
        fontface = "bold"
      )
    }

    # Region labels
    rl_region <- rlabels_df[rlabels_df$type == "region", ]
    if (nrow(rl_region) > 0) {
      p <- p + geom_text(
        data = rl_region,
        aes(x = x, y = y, label = label),
        hjust    = 0.5, vjust = 0,
        size     = 2.8,
        color    = COL_REGION_LABEL,
        family   = "sans",
        fontface = "bold"
      )
    }

    # Champion label
    rl_champ <- rlabels_df[rlabels_df$type == "champion", ]
    if (nrow(rl_champ) > 0) {
      p <- p + geom_text(
        data = rl_champ,
        aes(x = x, y = y, label = label),
        hjust    = 0.5, vjust = 0,
        size     = 2.5,
        color    = COL_CHAMP_LABEL,
        family   = "sans",
        fontface = "bold",
        lineheight = 0.9
      )
    }
  }

  # ---- Title ----
  p <- p + annotate(
    "text",
    x        = 50,
    y        = 98.5,
    label    = title,
    hjust    = 0.5,
    vjust    = 1,
    size     = 4.5,
    color    = COL_TITLE,
    family   = "sans",
    fontface = "bold"
  )

  # ---- Divider line between East and South / Midwest and West ----
  div_y <- (Y_EAST_BOT + Y_SOUTH_TOP) / 2
  p <- p + geom_hline(yintercept = div_y, color = "#DDDDDD", linewidth = 0.3,
                      linetype = "dashed")

  # ---------------------------------------------------------------------------
  # 7. Save to PDF
  # ---------------------------------------------------------------------------
  # Resolve output directory relative to the working directory (or script location)
  out_dir <- normalizePath(file.path("output"), mustWork = FALSE)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

  out_path <- file.path(out_dir, paste0(filename, ".pdf"))
  message("Saving bracket to: ", out_path)

  ggsave(
    filename = out_path,
    plot     = p,
    device   = "pdf",
    width    = PAGE_W,
    height   = PAGE_H,
    units    = "in"
  )

  invisible(out_path)
}

# Null-coalescing operator (base R doesn't have it before 4.4)
`%||%` <- function(a, b) if (!is.null(a)) a else b


# =============================================================================
# Test call — generates a sample bracket with plausible dummy picks
# =============================================================================

# =============================================================================
# Model bracket picks (deterministic — always pick the statistical favorite)
# =============================================================================
model_picks <- list(
  # First Four: c(NC State/Texas winner, Howard/UMBC winner, SMU/MiamiOH winner, Lehigh/PV winner)
  first_four = c("NC State", "UMBC", "SMU", "Lehigh"),

  r64 = c(
    # East (slots 1-8): Duke, Ohio St, St. John's, Kansas, Louisville, Mich St, UCLA, UConn
    "Duke", "Ohio State", "St. John's", "Kansas", "Louisville", "Michigan State", "UCLA", "UConn",
    # South (slots 9-16): Florida, Clemson, Vanderbilt, Nebraska, N.Carolina, Illinois, Saint Mary's, Houston
    "Florida", "Clemson", "Vanderbilt", "Nebraska", "North Carolina", "Illinois", "Saint Mary's", "Houston",
    # West (slots 17-24): Arizona, Utah State*, Wisconsin, Arkansas, BYU, Gonzaga, Miami, Purdue
    "Arizona", "Utah State", "Wisconsin", "Arkansas", "BYU", "Gonzaga", "Miami Hurricanes", "Purdue",
    # Midwest (slots 25-32): Michigan, Georgia, Texas Tech, Alabama, Tennessee, Virginia, Kentucky, Iowa St
    "Michigan", "Georgia", "Texas Tech", "Alabama", "Tennessee", "Virginia", "Kentucky", "Iowa State"
  ),

  r32 = c(
    # East: Duke/Ohio St, St.John's/Kansas, Mich St/Louisville, UConn/UCLA
    "Duke", "St. John's", "Michigan State", "UConn",
    # South: Florida/Clemson, Vanderbilt/Nebraska, Illinois/N.Carolina, Houston/Saint Mary's
    "Florida", "Vanderbilt", "Illinois", "Houston",
    # West: Arizona/Utah St, Arkansas/Wisconsin, Gonzaga/BYU, Purdue/Miami
    "Arizona", "Arkansas", "Gonzaga", "Purdue",
    # Midwest: Michigan/Georgia, Alabama/TX Tech, Virginia/Tennessee, Iowa St/Kentucky
    "Michigan", "Alabama", "Virginia", "Iowa State"
  ),

  s16 = c(
    # East: Duke/St.John's, Mich St/UConn
    "Duke", "Michigan State",
    # South: Florida/Vanderbilt, Houston/Illinois
    "Florida", "Houston",
    # West: Arizona/Arkansas, Purdue/Gonzaga
    "Arizona", "Purdue",
    # Midwest: Michigan/Alabama, Virginia/Iowa St
    "Michigan", "Virginia"
  ),

  e8 = c(
    "Duke",     # East:    Duke def Michigan State
    "Florida",  # South:   Florida def Houston
    "Arizona",  # West:    Arizona def Purdue
    "Michigan"  # Midwest: Michigan def Virginia
  ),

  f4 = c(
    "Duke",    # East/South: Duke def Florida
    "Michigan" # West/Midwest: Michigan def Arizona
  ),

  champion = "Duke"
)

# =============================================================================
# Claude's picks (Option B — human judgment with season context)
# Key divergences from model:
#   First Four: Miami OH upsets SMU; Prairie View upsets Lehigh
#   West R64: Villanova over Utah State (mild upset)
#   South E8: Houston upsets Florida (tournament pedigree)
#   West S16: Gonzaga upsets Purdue (Purdue's tournament history)
#   East S16: UConn upsets Michigan State (defending champ aura)
#   Midwest S16: Iowa State upsets Virginia (late-season form)
# =============================================================================
claude_picks <- list(
  first_four = c("NC State", "UMBC", "Miami OH", "Prairie View"),

  r64 = c(
    # East (same as model)
    "Duke", "Ohio State", "St. John's", "Kansas", "Louisville", "Michigan State", "UCLA", "UConn",
    # South (same as model; Florida's 16-seed is Prairie View)
    "Florida", "Clemson", "Vanderbilt", "Nebraska", "North Carolina", "Illinois", "Saint Mary's", "Houston",
    # West: Villanova over Utah State (mild upset); BYU's 11-seed is NC State
    "Arizona", "Villanova", "Wisconsin", "Arkansas", "BYU", "Gonzaga", "Miami Hurricanes", "Purdue",
    # Midwest (same as model; Tennessee's 11-seed is Miami OH)
    "Michigan", "Georgia", "Texas Tech", "Alabama", "Tennessee", "Virginia", "Kentucky", "Iowa State"
  ),

  r32 = c(
    # East: same
    "Duke", "St. John's", "Michigan State", "UConn",
    # South: same
    "Florida", "Vanderbilt", "Illinois", "Houston",
    # West: Arizona over Villanova, Arkansas over Wisconsin, Gonzaga over BYU, Purdue over Miami
    "Arizona", "Arkansas", "Gonzaga", "Purdue",
    # Midwest: same
    "Michigan", "Alabama", "Virginia", "Iowa State"
  ),

  s16 = c(
    # East: Duke; UConn upsets Michigan State
    "Duke", "UConn",
    # South: Florida; Houston (both same)
    "Florida", "Houston",
    # West: Arizona; Gonzaga upsets Purdue
    "Arizona", "Gonzaga",
    # Midwest: Michigan; Iowa State upsets Virginia
    "Michigan", "Iowa State"
  ),

  e8 = c(
    "Duke",     # East:    Duke def UConn
    "Houston",  # South:   Houston UPSETS Florida (big pick!)
    "Arizona",  # West:    Arizona def Gonzaga
    "Michigan"  # Midwest: Michigan def Iowa State
  ),

  f4 = c(
    "Duke",    # East/South: Duke def Houston
    "Michigan" # West/Midwest: Michigan def Arizona
  ),

  champion = "Duke"
)

generate_bracket_pdf(
  picks    = model_picks,
  title    = "2026 NCAA Tournament - Model Picks (Statistical Favorite at Each Step)",
  filename = "model_bracket_2026"
)

generate_bracket_pdf(
  picks    = claude_picks,
  title    = "2026 NCAA Tournament - Claude's Picks (Season Data + Judgment)",
  filename = "claude_bracket_2026"
)
