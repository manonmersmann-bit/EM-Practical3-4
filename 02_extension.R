df <- df %>%
  group_by(canton) %>%
  mutate(d_mtr = mtr_pct_wlth_top - dplyr::lag(mtr_pct_wlth_top)) %>%
  ungroup() %>%
  mutate(large   = d_mtr <= -0.1,
         x_large = d_log_nomtr_pct_wlth_top * large,
         x_small = d_log_nomtr_pct_wlth_top * !large)

df %>% filter(large) %>% select(canton_abb, year, d_mtr) %>% arrange(d_mtr)

for (v in c("x_large", "x_small")) df <- add_dl(df, v)

rhs_size <- c(terms_dl("x_large"), terms_dl("x_small"),
              "factor(year)", "shr_sum_wlth_over_1000k_2003 * factor(year)")
m_size <- feols(as.formula(paste("d_log_sum_wlth_total ~",
                                 paste(rhs_size, collapse = " + "))),
                data = df, cluster = ~canton)

cum_large <- cum_coefs(m_size, "x_large")
cum_small <- cum_coefs(m_size, "x_small")
cum_large
cum_small

b <- coef(m_size)
a <- setNames(rep(0, length(b)), names(b))
a[paste0("x_large_l", 0:5)] <-  0.01
a[paste0("x_small_l", 0:5)] <- -0.01

diff_5 <- sum(a * b)
se_5   <- sqrt(c(t(a) %*% vcov(m_size) %*% a))
p_5    <- 2 * pnorm(-abs(diff_5 / se_5))
c(difference = diff_5, se = se_5, p = p_5)
