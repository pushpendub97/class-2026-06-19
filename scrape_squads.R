# scrape_squads.R
# This script scrapes player details (name, age, date of birth, position, national team, and club team)
# for the 2026 FIFA World Cup from Wikipedia and saves the data to a CSV file.

# Load required libraries
if (!requireNamespace("rvest", quietly = TRUE)) {
  install.packages("rvest", repos = "https://cloud.r-project.org")
}
if (!requireNamespace("xml2", quietly = TRUE)) {
  install.packages("xml2", repos = "https://cloud.r-project.org")
}

library(rvest)
library(xml2)

# URL of the Wikipedia page for 2026 FIFA World Cup squads
url <- "https://en.wikipedia.org/wiki/2026_FIFA_World_Cup_squads"

message("Fetching page content from: ", url)
page <- read_html(url)

# The squad tables and country headings are inside the main parser content division.
# We locate the container of the first wikitable to identify the correct DOM parent node.
first_table <- html_node(page, "table.wikitable")
if (is.na(first_table)) {
  stop("Could not locate squad tables on the page.")
}
parser_output <- xml_parent(first_table)
children <- html_children(parser_output)

message("Parsing sections and tables...")
current_country <- NA
all_players <- list()

for (i in seq_along(children)) {
  child <- children[i]
  name <- xml_name(child)
  
  # Check if the node is an h3 heading (national team heading)
  # MediaWiki structure can wrap headings in <div class="mw-heading mw-heading3">
  is_h3 <- FALSE
  heading_text <- ""
  
  if (name == "h3") {
    is_h3 <- TRUE
    heading_text <- html_text(child, trim = TRUE)
  } else if (name == "div" && !is.na(xml_attr(child, "class")) && grepl("mw-heading3", xml_attr(child, "class"))) {
    h3_sub <- html_node(child, "h3")
    if (!is.na(h3_sub)) {
      is_h3 <- TRUE
      heading_text <- html_text(h3_sub, trim = TRUE)
    }
  }
  
  # If it is a heading, update the current national team name
  if (is_h3) {
    # Skip statistics sections at the end of the Wikipedia page
    stats_headings <- c(
      "Age", "Player representation by club", "Player representation by league system", 
      "Player representation by club confederation", "Average age of squads", 
      "Coach representation by country"
    )
    if (heading_text %in% stats_headings) {
      current_country <- NA
    } else {
      current_country <- heading_text
    }
  }
  
  # If it is a squad table, extract player details
  if (name == "table" && !is.na(xml_attr(child, "class")) && grepl("wikitable", xml_attr(child, "class")) && !is.na(current_country)) {
    rows <- html_nodes(child, "tr.nat-fs-player")
    
    for (row in rows) {
      cells <- html_children(row)
      if (length(cells) < 7) next
      
      # 1. Position
      pos <- html_text(cells[2], trim = TRUE)
      # Strip hidden sorting prefixes (e.g., "1GK" -> "GK")
      pos <- gsub("^[0-9]+", "", pos)
      
      # 2. Player Name
      player_name <- html_text(cells[3], trim = TRUE)
      player_name <- gsub("\\s+", " ", player_name) # clean whitespace
      
      # 3. Date of birth (DOB) and Age
      dob_cell <- cells[4]
      # Try to extract from standard ISO class element (.bday)
      bday_node <- html_node(dob_cell, ".bday")
      dob <- if (!is.na(bday_node)) html_text(bday_node, trim = TRUE) else NA
      
      # Fallback to extract ISO date from text via regex if .bday is missing
      full_dob_text <- html_text(dob_cell, trim = TRUE)
      if (is.na(dob)) {
        dob_match <- regmatches(full_dob_text, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}", full_dob_text))
        if (length(dob_match) > 0) {
          dob <- dob_match[1]
        }
      }
      
      # Extract age from text like "...(aged 26)"
      age_match <- regmatches(full_dob_text, regexpr("aged\\s+([0-9]+)", full_dob_text))
      age <- NA
      if (length(age_match) > 0) {
        age <- gsub("aged\\s+", "", age_match[1])
      } else {
        # Fallback: look for age digits in parentheses
        paren_match <- regmatches(full_dob_text, regexpr("\\(([^)]+)\\)", full_dob_text))
        if (length(paren_match) > 0) {
          age_digits <- regmatches(paren_match[1], regexpr("[0-9]+", paren_match[1]))
          if (length(age_digits) > 0) {
            age <- age_digits[1]
          }
        }
      }
      
      # 4. Club Team
      club_cell <- cells[7]
      club <- html_text(club_cell, trim = TRUE)
      club <- gsub("\\s+", " ", club) # clean whitespace
      
      all_players[[length(all_players) + 1]] <- data.frame(
        Player = player_name,
        Position = pos,
        DateOfBirth = dob,
        Age = as.integer(age),
        NationalTeam = current_country,
        Club = club,
        stringsAsFactors = FALSE
      )
    }
    
    # Reset current country to prevent duplicate matching
    current_country <- NA
  }
}

# Combine all lists into a single data frame
squads_df <- do.call(rbind, all_players)

# Save to CSV file
output_file <- "world_cup_2026_players.csv"
write.csv(squads_df, output_file, row.names = FALSE, fileEncoding = "UTF-8")

message("Successfully scraped ", nrow(squads_df), " players.")
message("Data written to: ", output_file)
