# Load the original dataset
movies_raw <- read.csv("movies.csv",
                       stringsAsFactors = FALSE,
                       na.strings = c("", "NA"),
                       fileEncoding = "UTF-8")
# 1. Inspect the data

dim(movies_raw)       # rows and columns
names(movies_raw)     # column names
str(movies_raw)       # data type of each column
head(movies_raw)      # first 6 rows
summary(movies_raw)   # quick statistics for every column
#make a working copy so the raw data stays safe
movies <- movies_raw
#observations
#released is chr, so R sees it as text, not a date. We'll convert it later.
#budget has 2,171 NAs and gross has 189. These are the biggest missing-data problems, and we'll deal with them in later steps.
#name shows N.unique: 7512, but there are 7,668 rows. So about 156 titles appear more than once. a later step checks whether those are duplicates.
#The smallest budget is 3,000 and the smallest gross is 309. Neither is zero, so there are no obvious fake zeros, but 309 is a suspiciously small gross. We'll come back to it.

# 2. check for duplicates


sum(duplicated(movies))
#check whether the same movie is listed twice, even if other details differ.
sum(duplicated(movies[, c("name", "year", "director")]))
#summary() output. For name it showed:
#Length: 7668, meaning 7,668 rows
#N.unique: 7512, meaning 7,512 different titles--->needs investigation
repeated <- movies[movies$name %in% movies$name[duplicated(movies$name)], ]
#order(repeated$name) sorts by title so the repeats sit next to each other
head(repeated[order(repeated$name), c("name", "year", "director")], 10)
#conclusions:
#Each pair has a different year and a different director, so these are different films. They are not duplicates and we keep them. 
#That also explains why both sum(duplicated(...)) checks  print 0.


#3. Missing values 

missing_summary <- data.frame(
  column      = names(movies),
  n_missing   = colSums(is.na(movies)),
  pct_missing = round(100 * colMeans(is.na(movies)), 2),
  row.names   = NULL
)


#filling nas

#company, writer and star are names. Guessing from the same director's other films is right only 12%, 22% and 9% of the time, so a filled name is almost always wrong.
#Together they affect only 21 rows (0.27% of the data), so dropping those rows is the better choice.


nrow(movies)      
rows_to_drop <- is.na(movies$company) | is.na(movies$writer) | is.na(movies$star)
sum(rows_to_drop)

movies <- movies[!rows_to_drop, ]
nrow(movies)
colSums(is.na(movies))
print(missing_summary[order(-missing_summary$n_missing), ])
#find out whether the 28% of missing budgets are random or follow a pattern
round(tapply(is.na(movies$budget), floor(movies$year / 10) * 10, mean), 2)

#Budgets themselves also change with decade and genre. The median known budget is $10M in the 1980s and $30M in the 2000s, and $70M for Animation against $8.8M for Horror.
#A single filler value of $20M would be far too high for a 1980s horror film and far too low for a modern animated one. 
#That's why we fill each missing budget with the median of its own genre and decade.

#replace na in budget 
#About 27% of budgets (2,043 of 7,479) are now estimates. 
#Estimated values sit at their group's median, so they vary less than real budgets do. 
#Write this in your limitations section, 
#and suggest that Member 4 compare the regression on all rows against only the rows where budget_imputed is FALSE.
movies$decade <- floor(movies$year / 10) * 10
movies$budget_imputed <- is.na(movies$budget)  
table(movies$budget_imputed)                    

#  look at one group 
action_90s <- movies$budget[movies$genre == "Action" & movies$decade == 1990]
sum(!is.na(action_90s))                         
median(action_90s, na.rm = TRUE)                

med_gd  <- ave(movies$budget, movies$genre, movies$decade,
               FUN = function(v) median(v, na.rm = TRUE))
n_gd    <- ave(as.numeric(!is.na(movies$budget)), movies$genre, movies$decade, FUN = sum)
med_g   <- ave(movies$budget, movies$genre, FUN = function(v) median(v, na.rm = TRUE))
med_all <- median(movies$budget, na.rm = TRUE)

fill <- ifelse(n_gd >= 5, med_gd, med_g)
fill[is.na(fill)] <- med_all
movies$budget[movies$budget_imputed] <- fill[movies$budget_imputed]

sum(is.na(movies$budget))                     
head(movies[movies$budget_imputed, c("name", "genre", "year", "budget")])




colSums(is.na(movies))
#filling cols runtime, score and votes:Each missing value gets the median of its own genre.

med_runtime <- ave(movies$runtime, movies$genre, FUN = function(v) median(v, na.rm = TRUE))
movies$runtime[is.na(movies$runtime)] <- med_runtime[is.na(movies$runtime)]

med_score <- ave(movies$score, movies$genre, FUN = function(v) median(v, na.rm = TRUE))
movies$score[is.na(movies$score)] <- med_score[is.na(movies$score)]

med_votes <- ave(movies$votes, movies$genre, FUN = function(v) median(v, na.rm = TRUE))
movies$votes[is.na(movies$votes)] <- med_votes[is.na(movies$votes)]

#filling rating and country


#Missing ratings (71 rows, 0.9%) were dropped, because they can't be reliably predicted and filling them would contaminate the R vs PG-13 comparison. 
#Non-MPAA labels (TV-14, TV-MA, TV-PG, Approved; 15 rows) were treated as missing and dropped. 
#X was merged into NC-17, and Unrated into Not Rated. 
#Not Rated (4.4% of rows) was kept as a category, because it is a real status and not missing data. 
#Limitation: the dropped rows are mostly small, non-US films.
sum(is.na(movies$rating))                      
movies <- movies[!is.na(movies$rating), ]
nrow(movies)                                   

round(100 * prop.table(table(movies$rating)), 2)    

movies$rating[movies$rating %in% "X"]       <- "NC-17"       # X = old name of NC-17
movies$rating[movies$rating %in% "Unrated"] <- "Not Rated"   # same meaning
movies$rating[movies$rating %in% c("TV-14", "TV-MA", "TV-PG", "Approved")] <- NA
sum(is.na(movies$rating))                     
movies <- movies[!is.na(movies$rating), ]
nrow(movies)                                   
table(movies$rating)

sum(is.na(movies$country)) #was removed with rating

#These rows aren't random. 113 of the 162 are from the 1980s, and their median votes are 1,800 against 34,000 for the rest. 
#They're obscure, low-profile films, and you should note this as a limitation. I

#dropping nas of gross
sum(is.na(movies$gross))                     # expect 162
round(100 * mean(is.na(movies$gross)), 2)    # expect 2.14
movies <- movies[!is.na(movies$gross), ]
nrow(movies)  


##afer filling

colSums(is.na(movies))                       
sum(movies$budget_imputed)                   
table(movies$rating)

## 4. Suspicious values investigation ##

#Impossible values for example:	Score of 12, negative budget ->	Fix or drop
#Extreme but possible	A $15K film that grossed $193M ->	Keep and document
#Inconsistent combinations	Tiny gross against a huge budget ->	Investigate, usually keep
#Text inconsistencies	"Film4" and "Film 4" as two companies	-> Standardize

#Check A: impossible values
sum(movies$score < 0 | movies$score > 10)      # IMDb scores run from 0 to 10
sum(movies$budget <= 0 | movies$gross <= 0)    # money must be positive
sum(movies$runtime <= 0)
sum(movies$votes <= 0)
range(movies$year)

#Check B: extreme values (outliers)
#boxplot.stats(x)$out lists the values a boxplot would draw as dots,
#meaning those more than 1.5 × IQR beyond the quartiles.
#Money data behaves the same way, because most films earn little and a few earn hundreds of millions.
n_out <- function(x) length(boxplot.stats(x)$out)
sapply(movies[, c("score", "votes", "runtime", "budget", "gross")], n_out)
sapply(movies[, c("votes", "budget", "gross")], function(x) n_out(log(x)))


#Gross flags 839 films (11%) on the raw scale, but only 141 (1.9%) after taking the log. 
#Most flagged films are normal for money data, which is right-skewed (a few blockbusters, many small films). A flagged value is not an error.

par(mfrow = c(1, 2))
boxplot(movies$gross)
boxplot(log(movies$gross))
par(mfrow = c(1, 1))     # reset to one plot per panel
#gross flags 839 films (11%) on the raw scale and only 141 (1.9%) after log(). 
#The biggest grosses are Avatar ($2.85B), Avengers: Endgame ($2.80B) and Titanic ($2.20B). 
#Those are real blockbusters and not typing mistakes.

#Check C: inconsistent combinations

known <- movies[!movies$budget_imputed, ]          # real budgets only
known$ratio <- known$gross / known$budget

head(known[order(known$ratio),  c("name", "year", "budget", "gross", "ratio")], 3)
head(known[order(-known$ratio), c("name", "year", "budget", "gross", "ratio")], 4)
min(movies$votes)
#The min(movies$votes) line asks whether any score rests on very few votes. A score from 8 votes would be unreliable. Your minimum is 105, so no fix is needed.

#The typical film has a ratio of 1.83, and one film in three earns less than its budget, so a low ratio alone isn't suspicious. 
#What stands out is Trojan War, with a ratio of 0.00002. The next lowest is 0.0005, so it is 25 times more extreme. 
#At the top, Paranormal Activity turned a $15K budget into $193M. That's a famous real case, and so is The Blair Witch Project.

#choice: keep them,possible data issues


#Check D: text problems
sapply(movies[, c("name", "director", "writer", "star", "company", "country", "genre")],
       function(x) sum(x != trimws(x)))                # stray spaces


norm <- function(x) tolower(gsub("[^A-Za-z0-9]", "", x))
for (col in c("company", "country", "director", "writer", "star", "genre")) {
  v <- tapply(movies[[col]], norm(movies[[col]]), function(x) length(unique(x)))
  cat(col, ":", sum(v > 1), "\n")
}


key <- norm(movies$company)
movies$company <- ave(movies$company, key, FUN = function(x) names(which.max(table(x))))
length(unique(movies$company))                         # expect 2229

#Checks run: impossible values (none found), outliers on raw and log scale, gross-to-budget ratio, vote counts, and text consistency.
#All extreme values were kept, because they are plausible real films. Trojan War (gross $309 on a $15M budget) can't be verified from the data, so it's listed as a possible data issue.
#Five company names with variant spellings were standardized.
#The rarest genres (Music, Sport and Musical have 1 film each, Western has 3) aren't errors, but Member 3 should exclude them from the ANOVA.


# 5. data types and categories
#Two year columns that disagree invite mistakes. year and release_year differ in 1,232 films (17%). --->drop release
release_year <- as.integer(sub(".*(\\d{4}).*", "\\1", movies$released))   # temporary, NOT added to movies
sum(release_year != movies$year)      
table(release_year - movies$year)      

movies$release_country <- sub("^.*\\((.*)\\)$", "\\1", movies$released)
movies$released <- NULL

#The released text was parsed and its year compared with year. 
#In 1,232 films (16.7%) the release year was later than year, mostly by one year, and never earlier. year was used as the single time variable throughout, and the separate release year column was not kept to avoid two conflicting year columns.

#turn the categories into factors
movies$rating  <- factor(movies$rating, levels = c("G", "PG", "PG-13", "R", "NC-17", "Not Rated"))
movies$genre   <- factor(movies$genre)
movies$country <- factor(movies$country)
movies$release_country <- factor(movies$release_country)

sum(is.na(movies$rating))          
table(movies$rating)
nlevels(movies$genre)              
nlevels(movies$country)           
nlevels(movies$release_country)    



# 6. Derived variables 

# profit = gross - budget 
# NOTE: where budget_imputed is TRUE the budget was estimated, so profit is an estimate too
movies$profit <- movies$gross - movies$budget
#. Analyses of profit should use rows with budget_imputed = FALSE.

# natural logs of the skewed money columns (all values are > 0, so no -Inf)
movies$log_budget <- log(movies$budget)
movies$log_gross  <- log(movies$gross)

# 7. Save

# 7a. The cleaned dataset (the one version everyone uses)
write.csv(movies, "movies_clean.csv", row.names = FALSE, fileEncoding = "UTF-8")

# 7b. Read it back to prove it saved correctly
check <- read.csv("movies_clean.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
dim(check)                    # expect 7399 20
sum(is.na(check))             # expect 0

# 7c. Missing values in the ORIGINAL data (made at the start of the script)
write.csv(missing_summary, "missing_values_original.csv", row.names = FALSE)

# 7d. Data-quality summary: what happened to the rows
# The four "dropped" numbers come from the outputs printed earlier in this script.
# This line stops with an error if they don't add up, which catches typos.
stopifnot(21 + 71 + 15 + 162 == nrow(movies_raw) - nrow(movies))

quality_summary <- data.frame(
  item = c("Rows in original file",
           "Exact duplicate rows",
           "Dropped: missing company, writer or star",
           "Dropped: missing rating",
           "Dropped: non-MPAA rating (TV-14, TV-MA, TV-PG, Approved)",
           "Dropped: missing gross",
           "Rows in cleaned file",
           "Budgets estimated (median of same genre and decade)",
           "Company names with spelling variants standardized",
           "Films where year differs from release year (year is used)"),
  rows = c(nrow(movies_raw),
           sum(duplicated(movies_raw)),
           21, 71, 15, 162,
           nrow(movies),
           sum(movies$budget_imputed),
           5,
           sum(release_year != movies$year))
)
quality_summary
write.csv(quality_summary, "data_quality_summary.csv", row.names = FALSE)




