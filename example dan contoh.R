library(DistCont)
# check all functions in distcont
ls("package:DistCont")
# Uji normalitas
data <- rnorm(100)
test_result <- normality_test(data)
print(test_result)

# Memoryless property
exp_data <- rexp(100, rate = 0.5)
mem_test <- memoryless_property(exp_data, t = 2)
print(mem_test)

# Plot distribusi
plot_pdf("normal", params = list(mean = 0, sd = 1))
plot_cdf("exponential", params = list(rate = 0.5))
