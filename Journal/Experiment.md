R Notebook
================
Pieleanu Mircea-Adrian, Macoveiciuc Teodor-Mihai, Quan Shan
10/11/2026

# Journal of our project:

## Specs for the devices used:

Teodor Processor Name: Dual-Core Intel Core i7 Processor Speed: 2,5 GHz
Number of Processors: 1 Total Number of Cores: 2 L2 Cache (per Core):
256 KB L3 Cache: 4 MB Hyper-Threading Technology: Enabled Memory: 8 GB

Simon Chip: Apple M2 Total number of cores: 8 (4 performance 4
efficiency) Memory: 24 GB

Mircea Model name: Intel(R) Core(TM) I7-14650HX CPU Family: 6 Thread(s)
per core: 2 Core(s) per socket: 16 \## Failed Experiment We looked at
the experiment of the student and observed this mistakes: 1. Five data
points are not enough to satisfy the Central Limit Theorem (\>=30) 2.
Array sizes were chosen strictly as powers of ten: 100, 1,000, 10,000,
100,000, and 1,000,000.The difference between 100k and 1mil is to big,
he should have choosen steps that were smaller and more useful.
3.Claiming a crossover point at 400,000 elements is an unsupported guess
rather than an empirically measured finding.

``` r
library(ggplot2)
library(dplyr)
```

    ## 
    ## Attaching package: 'dplyr'

    ## The following objects are masked from 'package:stats':
    ## 
    ##     filter, lag

    ## The following objects are masked from 'package:base':
    ## 
    ##     intersect, setdiff, setequal, union

``` r
library(scales)
```

## Our process

We did 2 benchmarks: First one is similar with the experiment of the
student, but we choose more precise steps(100 1000 10000 50000 100000
250000 500000 1000000 2000000) with 30 repetitions. We get the results
in a csv. Second one is the same, but from 1mil to 20 mil(1000000
2000000 5000000 7500000 10000000 15000000 20000000)

We start with the first experiment by loading the normal-scale CSV files
for all three devices (Teo, Mircea, and Simon), tagging each row with
its `Device` name, and combining them into a single dataframe.

``` r
df1 <- read.csv(file.path("data", "Teo_normal.csv"), strip.white = TRUE) %>% mutate(Device = "Teo")
df2 <- read.csv(file.path("data", "measurements_mircea-1.csv"), strip.white = TRUE) %>% mutate(Device = "Mircea")
df3 <- read.csv(file.path("data", "measurements-Simon.csv"), strip.white = TRUE) %>% mutate(Device = "Simon")

df <- bind_rows(df1, df2, df3)
df$Type <- factor(df$Type, levels = c("Sequential", "Parallel", "Built-in"))
```

We compute the mean, standard deviation, standard error, and the 95%
Confidence Interval grouped by `Device`, `Size`, and `Type`.

``` r
df_summary <- df %>%
  group_by(Device, Size, Type) %>%
  summarise(
    N = n(),
    Mean = mean(Time),
    SD = sd(Time),
    SE = SD / sqrt(N),
    CI_lower = Mean - 2 * SE,
    CI_upper = Mean + 2 * SE,
    .groups = "drop"
  )
```

We then plot it

``` r
p <- ggplot(df_summary, aes(x = Size, y = Mean, color = Type, fill = Type)) +
  geom_segment(aes(xend= Size, y = 0, yend = Mean), color = "gray75", linetype = "dashed") +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_ribbon(aes(ymin = CI_lower, ymax = CI_upper), alpha = 0.2, color = NA) +
  facet_wrap(~ Device) +
  scale_x_log10(breaks = unique(df_summary$Size), labels = label_comma()) +
  scale_y_log10() +
  scale_color_brewer(palette = "Set1") +
  scale_fill_brewer(palette = "Set1") +
  theme_bw(base_size = 12) +
  labs(
    title = "95% confidence intervals",
    x = "Array Size N ",
    y = "Execution Time in Seconds",
    color = "Algorithm",
    fill = "Algorithm"
  ) + theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 50, hjust = 0.8)
  ) 
print(p)
```

    ## Warning in scale_y_log10(): log-10 transformation introduced infinite values.

![](Experiment_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
ggsave("quicksort_benchmark_plot.png", p, width = 20, height = 5, dpi = 600)
```

    ## Warning in scale_y_log10(): log-10 transformation introduced infinite values.

1.  **At small sizes (100 to 50,000):** `Paraallel` is significantly
    slower than both `Sequential` and `Built-in` (`~1e-02` vs `~1e-05`
    seconds at N=100, we can see Mircea’s laptop is the slowest one)
    because pthread creation and synchronization of the threads
    overheads the CPU. In this specific scenario we can say that a
    powerful CPU is not always an optimal one.
2.  **In the middle (250,000 to 500,000):** `Parallel` catches up as the
    array size grows (hence the idea of the second experiment to show
    that at larger scale everything catches up). On **Simon** (Apple M2)
    and **Teo** (MacBook Intel i7), `Parallel` crosses below
    `Sequential` and `Built-in` right around 250,000 point. On
    **Mircea**, `Parallel` nearly touches `Sequential` at 500,000
    elements (We could say significantly slower, but is it because of
    the algorithm itself or because of the different architecture/OS?).
3.  **At the end (1,000,000 to 2,000,000):** On **Simon** and **Teo**,
    `Parallel` continues to scale cleanly and becomes the fastest
    algorithm. However, on **Mircea**, `Parallel` curves upward and gets
    slower again at 1M–2M elements because running with
    `THREAD_LEVEL 10` spawns over 2,000 threads, overloading the OS
    scheduler (So we can say that OS really impacts the efficiency. We
    fixed this in Experiment 2 by lowering to `THREAD_LEVEL 3`).

## Experiment 2

The start is the same (1,000,000 to 20,000,000 elements)

``` r
df1 <- read.csv(file.path("data", "Teo_large.csv"), strip.white = TRUE) %>% mutate(Device = "Teo")
df2 <- read.csv(file.path("data", "measurements_large_mircea.csv"), strip.white = TRUE) %>% mutate(Device = "Mircea")
df3 <- read.csv(file.path("data", "measurements-Large-Simon.csv"), strip.white = TRUE) %>% mutate(Device = "Simon")

df <- bind_rows(df1, df2, df3)
df$Type <- factor(df$Type, levels = c("Sequential", "Parallel", "Built-in"))
```

``` r
df_summary <- df %>%
  group_by(Device, Size, Type) %>%
  summarise(
    N = n(),
    Mean = mean(Time),
    SD = sd(Time),
    SE = SD / sqrt(N),
    CI_lower = Mean - 2 * SE,
    CI_upper = Mean + 2 * SE,
    .groups = "drop"
  )
```

``` r
p2 <- ggplot(df_summary, aes(x = Size, y = Mean, color = Type, fill = Type)) +
  geom_segment(aes(xend= Size, y = 0, yend = Mean), color = "gray75", linetype = "dashed") +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_ribbon(aes(ymin = CI_lower, ymax = CI_upper), alpha = 0.2, color = NA) +
  facet_wrap(~ Device) +
  scale_x_log10(
    breaks = unique(df_summary$Size),
    labels = label_comma()
  ) +
  scale_y_log10() +
  scale_color_brewer(palette = "Set1") +
  scale_fill_brewer(palette = "Set1") +
  theme_bw(base_size = 12) +
  labs(
    title = "95% confidence intervals for larger sizes",
    x = "Array Size N",
    y = "Execution Time in Seconds",
    color = "Algorithm",
    fill = "Algorithm"
  ) +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 50, hjust = 0.8)
  )

print(p2)
```

    ## Warning in scale_y_log10(): log-10 transformation introduced infinite values.

![](Experiment_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

``` r
ggsave("quicksort_large_scale_plot.png", p2, width = 20, height = 5, dpi = 600)
```

    ## Warning in scale_y_log10(): log-10 transformation introduced infinite values.

These are our observations from Experiment 2: 1. **Mircea’s crossover
(1,000,000 to 5,000,000):** With `THREAD_LEVEL` reduced to 3,
**Mircea’s** `Parallel` execution no longer stalls; it crosses below
`Sequential` and `Built-in` around 2,500,000–5,000,000 elements and
stays the fastest up to 20,000,000. 2. **Simon & Teo at large scale
(1,000,000 to 20,000,000):** `Parallel` is already significantly faster
at 1M elements and maintains a wide, consistent lead over `Sequential`
and `Built-in` all the way to 20M. **Simon’s** 8-core Apple M2 achieves
the largest parallel speedup (finishing 20M elements in 0.9s vs 3.2s
sequential), while **Teo’s** 2-core Hyper-Threaded i7 achieves a steady
2x speedup. 3. **Built-in `qsort` vs Sequential:** Across all three
machines past 5,000,000 elements, `Built-in` is slightly slower than or
equal to our custom `Sequential` implementation due to C
function-pointer comparison overhead on every swap.

## Extrapolation for larger scale

``` r
df1 <- read.csv(file.path("data", "Teo_large.csv"), strip.white = TRUE) %>% mutate(Device = "Teo")
df2 <- read.csv(file.path("data", "measurements_large_mircea.csv"), strip.white = TRUE) %>% mutate(Device = "Mircea")
df3 <- read.csv(file.path("data", "measurements-Large-Simon.csv"), strip.white = TRUE) %>% mutate(Device = "Simon")

df_all <- bind_rows(df1, df2, df3) %>%
  mutate(
    Type = factor(Type, levels = c("Sequential", "Parallel", "Built-in")),
    Complexity = Size * log2(Size)
  )
```

``` r
df_measured <- df_all %>%
  group_by(Device, Size, Type) %>%
  summarise(
    N = n(),
    Mean = mean(Time),
    SD = sd(Time),
    SE = SD / sqrt(N),
    CI_lower = Mean - 2 * SE,
    CI_upper = Mean + 2 * SE,
    .groups = "drop"
  ) %>%
  mutate(Source = "Measured")
```

We computed the mean, standard deviation, standard error, and the 95%
Confidence Interval grouped by `Device`, `Size`, and `Type`.

``` r
max_measured_size <- max(df_all$Size)
target_sizes <- c(max_measured_size, 50000000, 100000000)

df_extrap <- df_all %>%
  group_by(Device, Type) %>%
  do({
    mod <- lm(Time ~ Complexity + 0, data = .)
    newdata <- data.frame(
      Size = target_sizes,
      Complexity = target_sizes * log2(target_sizes)
    )
    newdata$Mean <- as.numeric(predict(mod, newdata = newdata))
    newdata
  }) %>%
  ungroup() %>%
  select(Device, Size, Type, Mean) %>%
  mutate(Source = "Extrapolated")
```

Here we fit a linear regression model for each `Device` and `Type`
combination to predict the time complexity for massive arrays. Quicksort
scales O(n\*log(n)) so we need the time to be direct proportional with
the complexity. We then enforce the regression line through the origin
with `+0` (For exceptional cases where an array of 0 should take 0
seconds)

``` r
df_plot <- bind_rows(df_measured, df_extrap)
```

``` r
p_final <- ggplot(df_plot, aes(x = Size, y = Mean, color = Type, fill = Type)) +
  geom_segment(aes(xend = Size, y = min(Mean) * 0.8, yend = Mean), 
               color = "gray80", linetype = "dotted") +
  geom_ribbon(data = filter(df_plot, Source == "Measured"),
              aes(ymin = CI_lower, ymax = CI_upper), alpha = 0.2, color = NA) +
  geom_line(aes(linetype = Source), linewidth = 1) +
  geom_point(aes(shape = Source), size = 2.5) +
  facet_wrap(~ Device) +
  scale_x_log10(
    breaks = unique(df_plot$Size),
    labels = label_comma()
  ) +
  scale_y_log10() +
  scale_color_brewer(palette = "Set1") +
  scale_fill_brewer(palette = "Set1") +
  scale_linetype_manual(values = c("Measured" = "solid", "Extrapolated" = "dashed")) +
  scale_shape_manual(values = c("Measured" = 16, "Extrapolated" = 17)) +
  theme_bw(base_size = 12) +
  labs(
    title = "Quicksort Performance: Measured vs. Extrapolated",
    x = "Array Size",
    y = "Execution Time in Seconds",
    color = "Algorithm",
    fill = "Algorithm",
    linetype = "Data Type",
    shape = "Data Type"
  ) +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_final)
```

![](Experiment_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

``` r
ggsave("quicksort_extrapolation_all_devices.png", p_final, width = 16, height = 6, dpi = 300)
```

Observations on the Extrapolation (up to N = 50M): 1. **Complexity &
Fit:** All 3 implementations scale linearly on the log-log plot. The
dashed regression line continue smoothly past 20M without diverging. The
condifence ribbons are not really visible therefore we can conclude it
shows low variance across runs. 2. **Sequential vs. Built-in:** The
overlapping of the 2 methods points out that the sequential Quicksort is
stable. 3. **Parallel scaling & Overhead:** On `Simon's M2` and
`Teo's I7`, `Parallel` is visible faster than a single-threaded
execution. On `Mircea's I7-14650HX`, thread-spawning overhead makes
`Parallel sorting` slower at 1M, breaking even around 5M and, predicted,
it should have a small lead at 100M (Here we can say that at really
massive scales, OS overhead doesn’t really that much therefore a strong
CPU should be used for larger tasks) 4. **Projected Runtime at N =
100M:** We can observe that, except `Mircea's CPU`, the other runtime
executions are way better with `Parallel sorting` than the others.
