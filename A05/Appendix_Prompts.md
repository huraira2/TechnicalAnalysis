# Appendix - AI Prompts Used

**Assignment 5: Technical Analysis using R, Development Phase** · Paramjeet Singh (664430351) · BDA400

> **AI Assistance Declaration:** I used Claude (Anthropic, Opus 5.5) for
> reviewing my base R translation of the course pseudocode and suggesting test
> cases. Prompts used: listed below. I verified outputs using 48 automated
> tests in `test_indicators.R` (TTR and base R references), an Excel
> recalculation (`verification.xlsx`) and hand spot-checks. All final
> calculations are done by myself. I am responsible for the accuracy and
> originality of this work.

| Item | Detail |
|------|--------|
| AI tool | Claude (Anthropic), model Opus 5.5 |
| Date | 2026-11-28 |
| Data shared with AI | Only the course sample vectors and my own function code |

## P1 - Check SMA and EMA against the pseudocode
```text
Here is my sma() and ema() in base R and the course pseudocode. Do the loop limits and the first EMA value match the pseudocode? Do not use any package.
```
*Key response:* the SMA loop must stop at `length(data) - period + 1` so the last window is complete; the EMA is seeded with `data[1]`.
*What I did:* kept my code; added the tests `length = n - period + 1` and `first EMA = data[1]`.

## P2 - RSI differs from TTR
```text
My rsi() follows the course pseudocode but the first values are different from TTR::RSI. Why?
```
*Key response:* the pseudocode starts the smoothing loop at `period + 1` using `gains[i - 1]`, so the first RSI already contains one smoothing step; TTR uses the plain first average. The two versions converge over time.
*What I did:* kept the pseudocode version (the assignment requires it), added a zero-loss check, and wrote a test that shows the difference is below 0.01 after day 115.

## P3 - Stochastic RSI and NA values
```text
rsi() returns NA for the first values. How should stoch_rsi() handle these before calling my sma(), which needs complete windows?
```
*Key response:* drop the leading NAs, take min/max with the valid values, and guard against max = min.
*What I did:* implemented that, and added a warning + NA result when there are too few RSI values (the course example uses 10 prices with period 14).

## P4 - Edge-case tests
```text
Suggest edge-case tests for my crossover(), crossunder() and linreg() functions.
```
*Key response:* unequal lengths, NA values at the start, offset >= length, length > n, a perfect straight line.
*What I did:* added these tests; checked linreg against `lm()` and Excel SLOPE/INTERCEPT.

## P5 - Trading rules
```text
Give me simple buy/sell rules that use an SMA crossover, RSI and MACD.
```
*Key response:* golden cross / death cross with an RSI filter; exit on MACD weakness.
*What I did:* wrote the rules myself (BUY: SMA20 crosses over SMA50 and RSI < 70; SELL: SMA20 crosses under SMA50 or MACD crosses under signal while RSI > 70) and back-tested them in `trading_demo.R`.

## What I changed myself

| Change | Reason |
|--------|--------|
| Population SD (divide by n) | The pseudocode divides by the number of values; `sd()` divides by n - 1 |
| Zero average loss gives RSI 100 | Avoids division by zero (Inf / NaN) |
| NA-safe crossover/crossunder | Moving averages start with NA values on real data |
| Stoch RSI returns NA for short data | The course example has fewer prices than the RSI period |
| Fixed my wrong hand value for stdev (4.8697 -> 4.9466) | The test caught it; recalculated sqrt(220.2222 / 9) |
