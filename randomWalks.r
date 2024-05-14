library(tidyverse)
library(ggplot2)

random.walk <- function(n, p = 0.5, step.size = 1) {
    step.size <- numeric(n)
    #print(step.size)
    val <- numeric(n)
    #print(val)
    for (i in 1:n) {
        print(i)
        step.size[i] <- rnorm(1, 1, .5)
        val[i] <- 2 * step.size * (rbinom(1, step.size[i], p) - 0.5)
    }
    return(val)
}

random.walk(100)

random.walk.location <- function(n, p = 0.5, step.size = 1) {
    return(cumsum(random.walk(n, p, step.size)))
}

random.walk.values <- function(n, p = 0.5, step.size = 1) {
    temp <- data.frame(
        step = 1:n,
        location = random.walk.location(n, p, step.size),
        expectation.pos = sqrt(1:n),
        expectation.neg = -sqrt(1:n)
        )
    return(temp)
}

random.walk.plot <- function(n, p = 0.5, step.size = 1) {
    plot <- ggplot(data = random.walk.values(n, p, step.size)) +
        geom_line(aes(x = step, y = location)) +
        scale_color_brewer(palette="Accent")
    if(TRUE) {
        plot <- plot + geom_line(aes(x = step, y = expectation.pos))
        plot <- plot + geom_line(aes(x = step, y = expectation.neg))
    }
    return(plot)
}

print(random.walk.plot(1000, step.size = 10))

