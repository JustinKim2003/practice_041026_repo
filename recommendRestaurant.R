#' Recommending a restaurant
#' 
#' @description
#' Create a function that recommends one restaurant.
#'  
#' @param 'None' (There is no parameter for this function, 
#' as list is already provided.)
#'
#' @returns One of the restaurant from the list.
#'
#' @details
#' We are creating a function that will recommend users with one of the 
#' restaurant. This will allow users who suffer from Decision Fatigue to 
#' select the place to go grab a bite. 
restaurantRecommender <- function(){
  # 1. Collect all the available restaurant near Penn State and make it to a list.
  restaurantList <- c("Big Bowl Noodle House", "Bistrozine", "Cafe Alina", "Carters Table", "El Jefes Taqueria", "Hibachi Express", "India Pavilioon", "Kokoro", "Mezeh", "Pimanti Bros.", "Roots Natural Kitchen", "Sowers Harvest Cafe", "The Waffle Shop", "Subway", "Mosul Grill", "Sip and Slurp", "Penn State Halal Guys", "Bubbas", "Tokyo Sushi and Hibachi", "Kokoro", "Dunkin", "Uncle Chens", "D.P. Dough", "Buffalo Wild Wings", "Tropical Smoothie Cafe", "Chipotle Mexican Grill", "Osaka", "Beijing Restaurant", "Playa Bowls")
  # 2. Use the sample function from R to simulate random variables.
  yourResult <- sample(restaurantList, size = 1, replace = FALSE, prob = NULL)
  # 3. Return the result that recommend one restaurant from the list.
  return(yourResult)
}
