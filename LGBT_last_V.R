# Run from the repository root: Rscript LGBT_last_V.R
survey <- read.csv("LGBT_ALL_1.csv", na.strings = c("", "NA"))
survey <- subset(survey, CountryCode != "Average")
key <- c("CountryCode", "subset", "question_code", "answer")
stopifnot(!anyDuplicated(survey[key]),
          all(is.na(survey$percentage) | survey$percentage %in% 0:100))

sizes <- read.csv("datasets/LGBT_Survey_SubsetSize.csv", check.names = FALSE)
groups <- setdiff(names(sizes), c("CountryID", "N"))
stopifnot(all(rowSums(sizes[groups]) == sizes$N))

output <- "Images/validated"
dir.create(output, recursive = TRUE, showWarnings = FALSE)
point_color <- "#28647E"

save_chart <- function(filename, draw) {
  png(file.path(output, filename), width = 1100, height = 680, res = 120)
  on.exit(dev.off())
  par(mar = c(5, 12, 4, 2))
  draw()
}

total <- sizes[sizes$CountryID == "EU Total", ]
stopifnot(nrow(total) == 1)
save_chart("respondent-counts.png", function() {
  barplot(rev(as.numeric(unlist(total[groups]))), names.arg = rev(groups),
          horiz = TRUE, las = 1, col = "#28647E", border = NA,
          main = "2012 survey respondents by subgroup", xlab = "Respondents")
})

countries <- subset(sizes, CountryID != "EU Total")
countries <- countries[order(countries$N), ]
save_chart("respondents-by-country.png", function() {
  par(mar = c(6, 5, 4, 2))
  barplot(countries$N, names.arg = countries$CountryID, las = 2,
          col = point_color, border = NA,
          main = "2012 survey respondents by country", ylab = "Respondents")
})

plot_country_responses <- function(question, answers, filename, title, axis_title) {
  responses <- subset(survey, question_code == question & answer %in% answers)
  responses <- responses[!is.na(responses$percentage), ]
  labels <- sort(unique(responses$subset))
  save_chart(filename, function() {
    par(mar = c(11, 5, 4, 2))
    boxplot(percentage ~ subset, data = responses, ylim = c(0, 100),
            las = 2, col = "#E3EDF0", outline = FALSE, main = title,
            xlab = "", ylab = axis_title)
    # Each point is one published country-subgroup percentage.
    positions <- match(responses$subset, labels)
    points(positions + rep(seq(-0.16, 0.16, length.out = 13),
                           length.out = nrow(responses)),
           responses$percentage, pch = 16, cex = 0.55, col = point_color)
  })
  responses
}

gender <- plot_country_responses("c2_b", "Yes", "gender-discrimination.png",
                                 "Reported discrimination or harassment on gender grounds",
                                 "Published share answering Yes (%)")
orientation <- plot_country_responses("c2_c", "Yes", "orientation-discrimination.png",
                                      "Reported discrimination or harassment on sexual orientation grounds",
                                      "Published share answering Yes (%)")
health <- plot_country_responses("c10", "Difficulty in gaining access to healthcare",
                                 "healthcare-access.png", "Reported difficulty gaining access to healthcare",
                                 "Published share selecting this answer (%)")
transport <- plot_country_responses("e3", "Public transport", "public-transport.png",
                                    "Avoiding being open on public transport",
                                    "Published share selecting this answer (%)")

stopifnot(nrow(gender) == 135, nrow(orientation) == 135)
example <- subset(transport, CountryCode %in% c("Austria", "Croatia") &
                           subset %in% c("Gay", "Lesbian"))
example <- example[order(example$CountryCode, example$subset), ]
stopifnot(identical(as.integer(example$percentage), c(74L, 53L, 89L, 83L)))
print(example[c("CountryCode", "subset", "percentage")], row.names = FALSE)

# Use reported sample counts, keeping all five subgroup columns.
save_chart("subgroups-by-country.png", function() {
  par(mar = c(7, 5, 5, 2))
  palette <- c("#28647E", "#A44255", "#8A611C", "#4C753F", "#654B85")
  barplot(t(as.matrix(countries[groups])), names.arg = countries$CountryID,
          las = 2, col = palette, border = NA, ylim = c(0, 25500),
          main = "Survey sample composition by country", ylab = "Respondents")
  legend("topleft", groups, fill = palette, ncol = 2, bty = "n", cex = 0.8)
})

published_rows <- function(question, country, group = NULL) {
  rows <- survey[survey$question_code == question &
                   survey$CountryCode == country & !is.na(survey$percentage), ]
  if (!is.null(group)) rows <- rows[rows$subset == group, ]
  rows
}

plot_incident_locations <- function() {
  locations <- published_rows("fa1_10", "Czech Republic", "Lesbian")
  locations <- locations[order(locations$percentage), ]
  locations$answer <- sub("In a street, square, car parking lot or other public place",
                          "Street, square or other public place", locations$answer, fixed = TRUE)
  locations$answer <- sub("At an LGBT specific venue (e.g. club, bar) or event (e.g. pride)",
                          "LGBT-specific venue or event", locations$answer, fixed = TRUE)
  par(mar = c(5, 19, 5, 2))
  barplot(locations$percentage, names.arg = locations$answer, horiz = TRUE,
          las = 1, cex.names = 0.72, col = point_color, border = NA, xlim = c(0, 100),
          main = "Location of the last reported incident",
          xlab = "Published response percentage")
  mtext("Czech Republic | Lesbian subgroup", side = 3, line = 0.2)
}
save_chart("incident-locations.png", plot_incident_locations)

home <- "At my home"
public <- "In a street, square, car parking lot or other public place"
incident <- survey[survey$question_code == "fa1_10" & survey$subset == "Gay" &
                     survey$CountryCode %in% c("Czech Republic", "Finland", "Ireland", "Latvia") &
                     survey$answer %in% c(home, public), ]
incident_wide <- xtabs(percentage ~ answer + CountryCode, data = incident)
stopifnot(nrow(incident) == 8,
          all(incident_wide[home, ] == c(10, 10, 15, 4)),
          all(incident_wide[public, ] == c(34, 34, 41, 69)))
save_chart("incident-home-public.png", function() {
  par(mar = c(5, 5, 5, 2))
  barplot(incident_wide[c(home, public), ], beside = TRUE, ylim = c(0, 100),
          col = c("#28647E", "#A44255"), border = NA,
          main = "Home and public locations for the last reported incident",
          ylab = "Published response percentage")
  mtext("Gay subgroup | Selected countries", side = 3, line = 0.2)
  legend("topleft", c("At home", "Street, square or other public place"),
         fill = c("#28647E", "#A44255"), bty = "n", cex = 0.8)
})

public_openness <- plot_country_responses("b1_g", "Very widespread",
  "public-figures-openness.png", "Perceived openness among public figures",
  "Published share answering Very widespread (%)")
public_support <- plot_country_responses("b2_c", "Strongly agree",
  "public-figures-support.png", "Would public figures speaking in support help?",
  "Published share answering Strongly agree (%)")
cyprus <- subset(public_support, CountryCode == "Cyprus" & subset == "Gay")
austria <- subset(health, CountryCode == "Austria")
stopifnot(nrow(cyprus) == 1, cyprus$percentage == 74,
          all(austria$percentage[match(c("Lesbian", "Gay", "Transgender"),
                                       austria$subset)] == c(2, 2, 8)))

# The 3D plot preserves the question and response axes of the original graphic.
# Separate subgroup points use published percentages directly.
settings <- c(c4_a = "Job search", c4_b = "At work", c4_c = "Housing",
              c4_e = "Social services", c4_f = "School/university")
answers <- c("Yes", "No", "Don`t know")
daily <- survey[survey$CountryCode == "Czech Republic" &
                  survey$question_code %in% names(settings) &
                  survey$answer %in% answers & !is.na(survey$percentage), ]
groups_3d <- sort(unique(daily$subset))
palette_3d <- setNames(c("#28647E", "#A44255", "#8A611C", "#4C753F", "#654B85"), groups_3d)
save_chart("czech-daily-life-3d.png", function() {
  par(mar = c(1, 1, 6, 1))
  x <- seq_along(settings)
  y <- seq_along(answers)
  projection <- persp(x, y, matrix(0, length(x), length(y)), zlim = c(0, 100),
                      theta = 35, phi = 24, expand = 0.85,
                      xlab = "", ylab = "", zlab = "Published percentage",
                      ticktype = "detailed", col = "#EAF0F3", border = "#C4D0D7",
                      main = "Reported discrimination in daily life | Czech Republic")
  mtext("Each point shows a published subgroup percentage", line = 0.4, cex = 0.8)
  x_pos <- match(daily$question_code, names(settings))
  y_pos <- match(daily$answer, answers)
  offsets <- seq(-0.18, 0.18, length.out = length(groups_3d))
  points(trans3d(x_pos + offsets[match(daily$subset, groups_3d)], y_pos,
                 daily$percentage, projection),
         pch = 19, cex = 1.05, col = palette_3d[daily$subset])
  legend("topleft", groups_3d, col = palette_3d, pch = 19, bty = "n", cex = 0.75)
  legend("bottomleft",
         c(paste(x, settings, sep = "  "), paste(y, answers, sep = "  ")),
         title = "Setting (x) and response (y)", ncol = 2, bty = "n", cex = 0.7)
})
