# Currency Exposure of GSK Share Returns

**Tools:** R (lm, sandwich, lmtest, car)
**Context:** MSc Financial Analytics, Queen's University Belfast — Financial Data Analytics

## What I did
- Regressed GSK daily excess returns on FTSE 100 excess returns and 12 GBP exchange-rate log returns, using the 3-month UK T-bill rate as the risk-free rate (about 2,526 daily observations).
- Validated the model with Breusch-Pagan, Durbin-Watson and VIF tests and Newey-West robust standard errors.

## Key findings
- Market beta of about 0.82.
- Statistically significant exposure to GBP/USD, CNY, JPY, INR and KRW, interpreted through translation and competitiveness effects.
