library(tidyverse)
library(haven)
library(readxl)
library(here)

source(here('R/funcs.R'))

# monthly TN, TP, TSS, BOD (tons / mo) and hydro (million m3 / mo), all sources summed,
# for bay segments 1, 2, 3, 4, 6, 7, 55, 1995 to 2021
# segments 6, 7, 55 are kept separate (not combined as remainder lower tampa bay)
# HFC/City of Tampa DPS correction applied (as in mosdat from R/dat_proc.R)

segs <- c(1, 2, 3, 4, 6, 7, 55)

segidall <- tibble(
  bayseg = c(1, 2, 3, 4, 5, 6, 7, 55),
  bay_segment = c('Old Tampa Bay', 'Hillsborough Bay', 'Middle Tampa Bay', 'Lower Tampa Bay', 'Boca Ciega Bay', 'Terra Ceia Bay', 'Manatee River', 'Boca Ciega Bay South')
)

vrs <- c('tn_load', 'tp_load', 'tss_load', 'bod_load', 'hy_load')

# 1995 to 2016 by source ----------------------------------------------------------------------

# kg to tons, m3 to million m3
dat9516 <- read_sas(here('data/raw/tbloadmonthsrcseg9516.sas7bdat')) %>%
  select(
    bayseg = bay_seg,
    year = YEAR,
    month = MONTH,
    source,
    tn_load = tnloadkg,
    tp_load = tploadkg,
    tss_load = tssloadkg,
    bod_load = bodloadkg,
    hy_load = h2oloadm3
  ) %>%
  filter(bayseg %in% segs) %>%
  mutate(
    across(c(tn_load, tp_load, tss_load, bod_load), ~ . / 907.2),
    hy_load = hy_load / 1e6,
    source = case_when(
      source %in% c('GW', 'SPR') ~ 'GWS',
      source %in% 'PO' ~ 'IPS',
      T ~ source
    )
  ) %>%
  summarise(
    across(all_of(vrs), ~ sum(.x, na.rm = T)),
    .by = c(bayseg, year, month, source)
  )

# 2017 to 2021 by source, except NPS hydro ----------------------------------------------------

# non-NPS sources
fls <- list(
  AD = 'ad1721monthsegloads20221026.sas7bdat',
  DPS = 'dps1721monthloads20221026.sas7bdat',
  IPS = 'ips1721monthloads20221025.sas7bdat',
  ML = 'fe1721monthsegloads20230123.sas7bdat', # material losses, TN only
  GWS = 'gw1721monthsegloads20221026.sas7bdat',
  SPR = 'spr1721monthsegloads20221026.sas7bdat'
)

dat1721pt <- fls %>%
  map(function(x){
    out <- read_sas(here('data/raw', x))
    names(out) <- tolower(names(out))
    out %>%
      select(
        bayseg, year, month,
        tn_load = any_of('tnloadtons'),
        tp_load = any_of('tploadtons'),
        tss_load = any_of('tssloadtons'),
        bod_load = any_of('bodloadtons'),
        hy_load = any_of('h2oload10e6m3')
      )
  }) %>%
  enframe(name = 'source') %>%
  unnest('value') %>%
  mutate(
    source = case_when(
      source == 'ML' ~ 'IPS',
      source == 'SPR' ~ 'GWS',
      T ~ source
    )
  ) %>%
  filter(bayseg %in% segs) %>%
  summarise(
    across(all_of(vrs), ~ sum(.x, na.rm = T)),
    .by = c(bayseg, year, month, source)
  )

# NPS loads
# segment totals come from the entity dataset (same source as mosdat in R/dat_proc.R),
# which has 6, 7, 55 combined (coded as 55)
# the 7segs_byentity files have 6, 7, 55 separate and are used to split the combined value
# the 7segs_byentity TN is before the AD/AP TN adjustment (see anlz_nps_psremove() in tbeploads),
# the entity dataset and RA annual dataset (tb_rasegsanntntph2o_8521) are after the adjustment
# TP, TSS, BOD for 6, 7, 55 combined are identical between the entity and 7segs datasets
npsent <- read_sas(here('data/raw/monthly1721entityloaddataset.sas7bdat')) %>%
  filter(source == 'Non-Point Source') %>%
  rename(year = YEAR, month = MONTH) %>%
  summarise(
    tn_load = sum(tnloadtons, na.rm = T),
    tp_load = sum(tploadtons, na.rm = T),
    tss_load = sum(tssloadtons, na.rm = T),
    bod_load = sum(bodloadtons, na.rm = T),
    .by = c(bayseg, year, month)
  ) %>%
  pivot_longer(c(tn_load, tp_load, tss_load, bod_load), names_to = 'var', values_to = 'ent')

npsfls <- list(
  tn_load = 'npsmonth1721_tn7segs_byentity.sas7bdat',
  tp_load = 'npsmonth1721_tp7segs_byentity.sas7bdat',
  tss_load = 'npsmonth1721_tss7segs_byentity.sas7bdat',
  bod_load = 'npsmonth1721_bod7segs_byentity.sas7bdat'
)

# 7segs NPS loads for 6, 7, 55 by month and constituent
nps7segs <- npsfls %>%
  imap(function(x, nm){
    out <- read_sas(here('data/raw', x))
    names(out) <- tolower(names(out))
    out %>%
      rename(bayseg = bay_seg, val = matches('_tons$')) %>%
      filter(bayseg %in% c(6, 7, 55)) %>%
      summarise(val = sum(val, na.rm = T), .by = c(bayseg, year, month)) %>%
      mutate(var = nm)
  }) %>%
  list_rbind()

# TP, TSS, BOD, split RLTB by monthly shares from 7segs (sums equal the entity dataset)
npsrltbother <- nps7segs %>%
  filter(var != 'tn_load') %>%
  mutate(shr = pmax(0, val) / sum(pmax(0, val)), .by = c(year, month, var)) %>%
  left_join(
    npsent %>% filter(bayseg == 55) %>% select(-bayseg),
    by = c('year', 'month', 'var')
  ) %>%
  mutate(val = ent * shr) %>%
  select(bayseg, year, month, var, val)

# TN, the RLTB AD/AP adjustment (2.74 tons / mo) was applied by RP as 0 for Terra Ceia Bay,
# 2.464 tons / mo for Manatee River, and 0.2831 tons / mo for Boca Ciega Bay South,
# inferred from tb_rasegsanntntph2o_8521 (identical every year 2017-2021)
# Terra Ceia Bay is the unadjusted 7segs value
# Boca Ciega Bay South is the 7segs value reduced proportionally within each year by 0.2831 * 12
# Manatee River is the remainder of the entity dataset RLTB total, so monthly RLTB matches mosdat
adj55 <- 0.2831 * 12
npsrltbtn <- nps7segs %>%
  filter(var == 'tn_load' & bayseg %in% c(6, 55)) %>%
  mutate(
    val = ifelse(bayseg == 55, val * (1 - adj55 / sum(val)), val),
    .by = c(bayseg, year)
  )
npsrltbtn <- npsent %>%
  filter(bayseg == 55 & var == 'tn_load') %>%
  select(year, month, ent) %>%
  left_join(
    npsrltbtn %>% summarise(val655 = sum(val), .by = c(year, month)),
    by = c('year', 'month')
  ) %>%
  mutate(bayseg = 7, var = 'tn_load', val = ent - val655) %>%
  select(bayseg, year, month, var, val) %>%
  bind_rows(npsrltbtn)

if(any(npsrltbtn$val < 0))
  warning('negative NPS TN for 6, 7, or 55')

dat1721nps <- bind_rows(
    npsent %>% filter(bayseg %in% 1:4) %>% rename(val = ent),
    npsrltbother,
    npsrltbtn
  ) %>%
  pivot_wider(names_from = var, values_from = val) %>%
  mutate(source = 'NPS')

# 2017 to 2021 NPS hydro ----------------------------------------------------------------------

# total hydro, segments 1-4
toth2o14 <- list(
    read_excel(here('data/raw/H2OMonthlySeg1719.xlsx'), sheet = 'Sheet1') %>%
      mutate(Segment = c(OTB = 1, HB = 2, MTB = 3, LTB = 4)[Segment]),
    read_excel(here('data/raw/TotH2O_2020_Monthly4Seg.xlsx')),
    read_excel(here('data/raw/TotH2O_2021_Monthly4Seg.xlsx'))
  ) %>%
  map(~ select(.x, bayseg = Segment, year = Year, month = Month, tot = matches('^H2O'))) %>%
  bind_rows() %>%
  filter(!is.na(year)) %>%
  mutate(across(everything(), as.numeric))

# total hydro, remainder lower tampa bay (6, 7, 55 combined)
toth2orltb <- bind_rows(
    read_excel(here('data/raw/RALTB_H2O_Monthly_1720.xlsx')) %>%
      select(year = Year, month = Month, tot = matches('^H2O')),
    read_excel(here('data/raw/RLTB21MnthH2O.xlsx')) %>%
      select(year = Year, month = Month, tot = matches('^H2O'))
  ) %>%
  filter(!is.na(year)) %>%
  mutate(across(everything(), as.numeric))

# non-NPS hydro by segment, uncorrected RP values
nonnpsh2o <- dat1721pt %>%
  summarise(nonnps = sum(hy_load), .by = c(bayseg, year, month)) %>%
  complete(bayseg = segs, year = 2017:2021, month = 1:12, fill = list(nonnps = 0))

# NPS hydro segments 1-4 as total minus non-NPS
npsh2o14 <- toth2o14 %>%
  left_join(nonnpsh2o, by = c('bayseg', 'year', 'month')) %>%
  mutate(hy_load = tot - nonnps)

# NPS hydro RLTB combined as total minus non-NPS
npsh2orltb <- toth2orltb %>%
  left_join(
    nonnpsh2o %>%
      filter(bayseg %in% c(6, 7, 55)) %>%
      summarise(nonnps = sum(nonnps), .by = c(year, month)),
    by = c('year', 'month')
  ) %>%
  mutate(hy_load = tot - nonnps)

# split RLTB to 6, 7, 55 using year-specific shares of annual NPS hydro
# annual segment totals from RA annual dataset, minus annual non-NPS
annh2o <- read_sas(here('data/raw/tb_rasegsanntntph2o_8521.sas7bdat')) %>%
  select(bayseg = BAY_SEG, year = YEAR, tot = h2oload10e6m3)

annshr <- annh2o %>%
  filter(bayseg %in% c(6, 7, 55) & year %in% 2017:2021) %>%
  left_join(
    nonnpsh2o %>% summarise(nonnps = sum(nonnps), .by = c(bayseg, year)),
    by = c('bayseg', 'year')
  ) %>%
  mutate(
    npsann = tot - nonnps,
    shr = npsann / sum(npsann),
    .by = year
  )

# alternative split from 1995-2016 shares by calendar month, for comparison only
moshr <- dat9516 %>%
  filter(source == 'NPS' & bayseg %in% c(6, 7, 55)) %>%
  summarise(hy_load = sum(hy_load), .by = c(bayseg, month)) %>%
  mutate(moshr = hy_load / sum(hy_load), .by = month) %>%
  select(bayseg, month, moshr)

npsh2orltbseg <- npsh2orltb %>%
  select(year, month, hyrltb = hy_load) %>%
  left_join(annshr %>% select(bayseg, year, shr), by = 'year', relationship = 'many-to-many') %>%
  left_join(moshr, by = c('bayseg', 'month')) %>%
  mutate(
    hy_load = hyrltb * shr,
    hy_load_alt = hyrltb * moshr
  )

cat('\nAnnual NPS hydro shares for 6, 7, 55 (2017-2021, from RA annual dataset):\n')
print(annshr %>% select(bayseg, year, npsann, shr) %>% pivot_wider(id_cols = year, names_from = bayseg, values_from = shr))

cat('\nAnnual NPS hydro by split method, million m3:\n')
print(
  npsh2orltbseg %>%
    summarise(annual_shares = sum(hy_load), month_shares_9516 = sum(hy_load_alt), .by = c(bayseg, year)) %>%
    arrange(bayseg, year)
)

npsh2o <- bind_rows(
    npsh2o14 %>% select(bayseg, year, month, hy_load),
    npsh2orltbseg %>% select(bayseg, year, month, hy_load)
  )

neg <- filter(npsh2o, hy_load < 0)
if(nrow(neg) > 0){
  cat('\nNegative derived NPS hydro, floored to zero:\n')
  print(neg)
}
npsh2o <- mutate(npsh2o, hy_load = pmax(0, hy_load))

dat1721nps <- dat1721nps %>%
  left_join(npsh2o, by = c('bayseg', 'year', 'month'))

dat1721 <- bind_rows(dat1721pt, dat1721nps)

# combine, HFC correction ---------------------------------------------------------------------

load(here('data/dpsupdate.RData'))

dpscorr <- dpsdiff_fun(dpsupdate, annual = F, total = T, varsel = vrs) %>%
  filter(year < 2022) %>%
  summarise(
    across(ends_with('_diffv'), ~ sum(.x, na.rm = T)),
    .by = c(year, month)
  ) %>%
  mutate(bayseg = 2, source = 'DPS')

bysrc <- bind_rows(dat9516, dat1721) %>%
  mutate(across(all_of(vrs), ~ ifelse(is.na(.x), 0, .x))) %>%
  left_join(dpscorr, by = c('bayseg', 'year', 'month', 'source')) %>%
  mutate(
    tn_load = tn_load + coalesce(tn_load_diffv, 0),
    tp_load = tp_load + coalesce(tp_load_diffv, 0),
    tss_load = tss_load + coalesce(tss_load_diffv, 0),
    bod_load = bod_load + coalesce(bod_load_diffv, 0),
    hy_load = hy_load + coalesce(hy_load_diffv, 0)
  ) %>%
  select(-ends_with('_diffv'))

monthlysegloads9521 <- bysrc %>%
  summarise(
    across(all_of(vrs), sum),
    .by = c(bayseg, year, month)
  ) %>%
  complete(bayseg = segs, year = 1995:2021, month = 1:12) %>%
  left_join(segidall, by = 'bayseg') %>%
  select(year, month, bayseg, bay_segment, all_of(vrs)) %>%
  arrange(bayseg, year, month)

write.csv(monthlysegloads9521, here('data/raw/monthlysegloads9521.csv'), row.names = F)

# checks --------------------------------------------------------------------------------------

cat('\nRows:', nrow(monthlysegloads9521), '(expected', 27 * 12 * 7, ')\n')
cat('NA count:', sum(is.na(monthlysegloads9521)), '\n')

# compare to mosdat, RLTB combined
load(here('data/mosdat.RData'))

cmp <- monthlysegloads9521 %>%
  mutate(bay_segment = ifelse(bayseg %in% c(6, 7, 55), 'Remainder Lower Tampa Bay', bay_segment)) %>%
  summarise(across(c(tn_load, tp_load, tss_load, bod_load), sum), .by = c(year, month, bay_segment)) %>%
  pivot_longer(c(tn_load, tp_load, tss_load, bod_load), names_to = 'var', values_to = 'new') %>%
  inner_join(
    mosdat %>%
      filter(year < 2022 & bay_segment != 'All Segments (- N. BCB)') %>%
      summarise(across(c(tn_load, tp_load, tss_load, bod_load), sum), .by = c(year, month, bay_segment)) %>%
      pivot_longer(c(tn_load, tp_load, tss_load, bod_load), names_to = 'var', values_to = 'mosdat'),
    by = c('year', 'month', 'bay_segment', 'var')
  ) %>%
  mutate(diff = new - mosdat)

cat('\nMax abs monthly difference vs mosdat, by variable and period (tons):\n')
print(
  cmp %>%
    mutate(period = ifelse(year < 2017, '1995-2016', '2017-2021')) %>%
    summarise(maxabsdiff = max(abs(diff)), totnew = sum(new), totmosdat = sum(mosdat), .by = c(var, period))
)

# compare annual TN, TP, hydro to RA annual dataset (no HFC correction there)
annchk <- monthlysegloads9521 %>%
  summarise(across(c(tn_load, tp_load, hy_load), sum), .by = c(bayseg, year)) %>%
  inner_join(
    read_sas(here('data/raw/tb_rasegsanntntph2o_8521.sas7bdat')) %>%
      select(bayseg = BAY_SEG, year = YEAR, tn_ra = TN_tons, tp_ra = TP_tons, hy_ra = h2oload10e6m3),
    by = c('bayseg', 'year')
  ) %>%
  mutate(
    tn_pdiff = 100 * (tn_load - tn_ra) / tn_ra,
    tp_pdiff = 100 * (tp_load - tp_ra) / tp_ra,
    hy_pdiff = 100 * (hy_load - hy_ra) / hy_ra
  )

cat('\nAnnual percent difference vs RA annual dataset, range by segment:\n')
print(
  annchk %>%
    mutate(period = ifelse(year < 2017, '1995-2016', '2017-2021')) %>%
    summarise(
      across(c(tn_pdiff, tp_pdiff, hy_pdiff), ~ paste(round(range(.x), 2), collapse = ' to ')),
      .by = c(bayseg, period)
    ) %>%
    arrange(bayseg, period),
  n = 20
)

# visual check of 2016/2017 seam
toplo <- monthlysegloads9521 %>%
  mutate(date = make_date(year, month, 1)) %>%
  pivot_longer(c(tn_load, hy_load), names_to = 'var', values_to = 'val')

p <- ggplot(toplo, aes(x = date, y = val)) +
  geom_line() +
  geom_vline(xintercept = as.Date('2017-01-01'), linetype = 'dashed', colour = 'red') +
  facet_grid(bay_segment ~ var, scales = 'free_y') +
  theme_bw()
p
