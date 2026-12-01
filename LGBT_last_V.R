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
