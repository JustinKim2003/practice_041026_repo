#' Creating Monte Carlo Simulation
#' 
#' @description
#' Create a function that takes 4 four parameters and set the (x,y) coordinates randomly according to sample size n. 
#'  
#' @param n num | The type for sample size (10, 100, 1000, 10000)
#' @param xmin num | lower bound of x
#' @param xmax num | upper bound of x
#' @param ymin num | lower bound of y
#' @param ymax num | lower bound of y
#'
#' @returns The visualization of single multiple plots 
#'
#' @details We are creating a small multiple plot showing the results of Monte Carlo
#' Numerical Integration from the function at four different sample sizes: n = 10, n = 100, n = 1000, 
#' and n = 10000. A plot should be noticeable depending if it's above or under the function.
#' 
#' 
#'
#'


##Goal 1. Create a function for -(x-1)^2+1 that generates a random (x,y) coordinates within a certain interval and a given sample size n.
#1. Create a function that consists of x and y.
#chosen_funct <- function(x) {
#  dnorm(x, mean = 0, sd = 1)
#}

#2. Set the minimum and maximum range for both x and y.
#xmin <- -4
#xmax <- 4
#ymin <- 0
#ymax <- 0.4



#3. Create a function that takes 4 four parameters and set the (x,y) coordinates randomly according to sample size n.
#points_generator <- function(n, xmin, xmax, ymin, ymax) {
#    x = runif(n, min = xmin, max = xmax),
#    y = runif(n, min = ymin, max = ymax)
#  )
#} 

#2. Create a vector of sample size for simulation.
#n_values = c(10, 100, 1000, 10000)

#3. Create an empty list to store plot element.
#plot_list <- list()

library(tidyverse)
library(dplyr)
library(ggplot2)
library(patchwork)

set.seed(229) #For replication purposes. 

for (n in n_values){
##Goal 2: Create a function that distinguish if the plot lies under or above the assigned main function. 
points_data <- points_generator(n, xmin, xmax, ymin, ymax) |>
  mutate(
    #1. Use chosen_funct() to calculate the value for f(x) from the assigned main function.
    f_x = chosen_funct(x),
    #2. Check if the generated plot is under the assigned main function. If yes, it is on "on/below".
    #If not, it is on "above".
    flag = if_else(y <= f_x, "on/below", "above")
  )

##Goal 3: Create a function that calculates the estimate of the numerical integration.
  #1. Calculate the area of the rectangle formed from each interval.
  area <- (xmax - xmin) * (ymax - ymin)
  #2. Filter out all the data that is at "on/below".
  below <- points_data |>
    filter(flag == "on/below")
  #3. Count the number of data that are on or below.
  num_below <- nrow(below)
  #4. Find the total probability.
  p_below <- num_below / nrow(points_data)
  #5. Finalized the function and find the estimate.
  est <- area * p_below
  
  
##Goal 4: Create a scatterplot graph that displays the main function curve
#and the randomly generated points that are distinguished by colors based on being below 
#or above the function.  
graph_element <- ggplot(data = points_data,
#1. Create the framework and specify the mappings.       
       mapping = aes(
         x = x,
         y = y,
         color = flag
       )
) +
#2. Use geom_point to create the scatterplot style graph.
  geom_point(size = 2) +
#3. Use stat_function to plot the curve of the main function on the graph.
  stat_function(fun = chosen_funct, color = "black", size = 1) +
#4. Create the content of the graph which includes title and caption for estimate numerical integration.
  labs(
    x = "x",
    y = "y",
    color = "flag",
    title = paste("Monte Carlo Integration Graph, n =", n),
    caption = paste("Est. Numerical Integration: ", est)
  ) +
#5. Create the graph's scales using two different and distinct colors.
  scale_color_manual(
    values = c(
      "#F2665E", "#99CC00"
    )
  ) + 
#6. Create and place the legends at the bottom of the graph.
  theme_bw() + 
  theme(legend.position = "bottom")



##Goal 5: Create a final product that combines all plots from four different sample sizes.
#1. Create a for loop that literates all four sample size.

#2. Store it in the list for each plot.
plot_list[[as.character(n)]] <- graph_element
}
#3. Combine all graph into one using wrap_points from patchwork package.
wrap_plots(plot_list, ncol = 2)

#For final stage, Check and polish the code in according with PCIP method.
ggsave(
  filename = "C:/Users/03sta/Desktop/hatfieldplsstop_plot.png",
  width = 8,
  height = 6,
  dpi = 300
)

