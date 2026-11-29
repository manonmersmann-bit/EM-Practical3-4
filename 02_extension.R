# Classify each tax change as large or small
panel <- panel %>%
  arrange(canton, year) %>%
  group_by(canton) %>%
  mutate(d_mtr = mtr_pct_wlth_top - lag(mtr_pct_wlth_top)) %>%   
  ungroup() %>% 
  mutate(
    large   = d_mtr <= -0.1,                          
    x_large = d_log_nomtr_wlth * large,             
    x_small = d_log_nomtr_wlth * !large               
  )

# which changes count as large?
panel %>% filter(large) %>% select(canton_abb, year, d_mtr) %>% arrange(d_mtr)

#Distributed-lag model with separate effects by size ---
m_size <- feols(
  d_log_wlth ~ f(x_large, 1:2) + l(x_large, 0:6) +
    f(x_small, 1:2) + l(x_small, 0:6) |
    year[shr_sum_wlth_over_1000k_2003],
  data = panel, panel.id = ~canton + year, cluster = ~canton
)

cumul(m_size, "x_large")   
cumul(m_size, "x_small")   

# Test
b  <- coef(m_size)
il <- grep("x_large", names(b), fixed = TRUE)
is <- grep("x_small", names(b), fixed = TRUE)

a <- rep(0, length(b))
a[il[3:8]] <-  0.01     
a[is[3:8]] <- -0.01     

diff_5 <- sum(a * b)
se_5   <- sqrt(c(t(a) %*% vcov(m_size) %*% a))
c(difference = diff_5, se = se_5, p = 2 * pnorm(-abs(diff_5 / se_5)))
