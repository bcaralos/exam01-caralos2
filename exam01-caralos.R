Bio118B2 First Long Exam part two
Benedict T. Caralos
September 18 2025

# Load function

 source("https://raw.githubusercontent.com/brisneve/generate_abudance_data/main/generate_abundance_data_01.R")

# Insert SAIS ID No. to generate simulated data

generate_abundance_data('10116887')


# Question 1

function(student_id){
  # Set the seed for reproducibility (optional)
  set.seed(student_id)
  # Generate a list of 20 vectors, each containing 50 random integers between 0 and 20
  random_vectors <- replicate(20, sample(0:20, 10, replace = TRUE))
  # assign  name to each vector
  species <- tolower(c("Mallard", "Teal", "Heron", "Egret", "Bittern",
                       "Grebe", "Coot", "Rail", "Sora", "Ibis",
                       "Gallinule", "Avocet", "Plover", "Shoveler",
                       "Moorhen", "Pintail", "Gadwall", "Stilt",
                       "Phalarope", "Sandpiper"))
  
 
avocet <- c(6, 17, 0, 9, 18, 2, 19, 5, 3, 4)
bittern    <- c(13, 16, 0, 2, 20, 3, 4, 16, 3, 2)
coot       <- c(8, 11, 11, 16, 9, 8, 12, 2, 15, 9)
egret      <- c(12, 17, 20, 14, 19, 11, 9, 3, 8, 3)
gadwall    <- c(7, 10, 16, 10, 17, 8, 9, 6, 17, 5)
gallinule  <- c(17, 17, 17, 20, 19, 3, 14, 10, 4, 4)
grebe      <- c(10, 13, 0, 8, 11, 15, 10, 19, 8, 6)
heron      <- c(20, 3, 5, 8, 9, 10, 18, 1, 8, 3)
ibis       <- c(1, 14, 11, 18, 3, 11, 12, 6, 16, 2)
mallard    <- c(14, 11, 7, 4, 18, 14, 9, 12, 6, 19)
moorhen    <- c(12, 1, 4, 5, 19, 20, 14, 16, 15, 13)
phalarope  <- c(10, 10, 20, 20, 5, 15, 1, 17, 3, 17)
pintail    <- c(4, 17, 3, 7, 10, 2, 5, 6, 2, 8)
plover     <- c(9, 16, 1, 19, 12, 20, 6, 20, 16, 3)
rail       <- c(0, 13, 10, 17, 17, 3, 20, 18, 1, 8)
sandpiper  <- c(13, 0, 1, 7, 18, 5, 5, 18, 5, 5)
shoveler   <- c(1, 3, 5, 19, 8, 16, 6, 6, 14, 7)
sora       <- c(18, 16, 10, 2, 9, 14, 20, 12, 7, 0)
stilt      <- c(14, 6, 3, 18, 10, 12, 20, 17, 5, 5)
teal       <- c(18, 14, 10, 8, 11, 15, 8, 8, 3, 18)


years <- 2011:2020
bird_data <- data.frame(
  Year = years,
  Avocet = avocet,
  Bittern = bittern,
  Coot = coot,
  Egret = egret,
  Gadwall = gadwall,
  Gallinule = gallinule,
  Grebe = grebe,
  Heron = heron,
  Ibis = ibis,
  Mallard = mallard,
  Moorhen = moorhen,
  Phalarope = phalarope,
  Pintail = pintail,
  Plover = plover,
  Rail = rail,
  Sandpiper = sandpiper,
  Shoveler = shoveler,
  Sora = sora,
  Stilt = stilt,
  Teal = teal
)

print(bird_data)





species_q1 <- colnames(bird_data)[
  colSums(bird_data[1:2,-1]>10) == 2
]

print ("Q1 species:")
print(species_q1)


# Question 2

species_2013 <- colnames(bird_data)[
  bird_data[bird_data$Year == 2013, -1] >0
]

species_2014 <- colnames(bird_data)[
  bird_data[bird_data$Year == 2014, -1] >0
]


species_q2 <- setdiff(species_2013, species_2014)
print ("Q2 species:")

print(species_q2)




# Question 3

subset_data <- bird_data[bird_data$Year >= 2015 & bird_data$Year <= 2019, -1]
totals <- colSums(subset_data)
max_species <- names(totals)[which.max(totals)]


print("Q3 species with highest abundance:")

print(max_species)



# Question 4

data_2019 <- bird_data[bird_data$Year == 2019, -1]

min_value <- min(data_2019)

species_q4 <- names(data_2019)[data_2019 == min_value]


print("Q4 species (least frequent in 2019):")

print(species_q4)

print(paste("Minimum abundance in 2019:", min_value))


# Question 5

data_2020 <- bird_data[bird_data$Year == 2020, -1]

mean_2020 <- mean(as.numeric(data_2020))

count_q5 <- sum(data_2020 > mean_2020)


print("Q5: number of species in 2020 above mean abundance:")

print(count_q5)


# Question 6

totals_by_year <- rowSums(bird_data[, -1])

max_year <- bird_data$Year[which.max(totals_by_year)]

print ("Q6: year with highest total abundance:")

print(max_year)



# Question 7

richness <- apply(bird_data[, -1], 1, function(x) sum(x>0))

min_year <- bird_data$Year[which.min(richness)]

print("Q7: year with lowest species richness:")

print(min_year)



# Question 8

install.packages("vegan")

library(vegan)

diversity_by_year_ <- diversity(bird_data[, -1], index="shannon")


shannon <- function(x) {
  p <- x/ sum(x)
  p <- p[p> 0]
  - sum(p * log(p))
}


diversity_by_year_ <- diversity(bird_data[, -1], index = "shannon")

mean_div <- mean(diversity_by_year_)

closest_year <- bird_data$Year[which.min(abs(diversity_by_year_ - mean_div))]

print("Q8 (Base R): year with species diversity closest to average")

print(closest_year)


#Question 9

totals_by_year <- rowSums(bird_data[, -1])

mean_total <- mean(totals_by_year)

years_above_mean <- bird_data$Year[totals_by_year > mean_total]

print("Q9 years with total abundance above average")

print(years_above_mean)



# Question 10

years_below_mean <- totals_by_year < mean_total

avg_div_below <- mean(diversity_by_year_[years_below_mean])

print("Q10 average species diversity (for below average years):")

print(avg_div_below)
