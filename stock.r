# -------------------------------
# Stock Market Dashboard Project
# -------------------------------

# Step 1: Load libraries
library(quantmod)
library(ggplot2)
library(dplyr)

# Step 2: Fetch stock data (Apple, Microsoft, Google)
symbols <- c("AAPL", "MSFT", "GOOG")
getSymbols(symbols, src="yahoo", from="2024-01-01", to="2024-12-31")

# Step 3: Convert to data frame
apple <- data.frame(Date = index(AAPL), coredata(AAPL))
microsoft <- data.frame(Date = index(MSFT), coredata(MSFT))
google <- data.frame(Date = index(GOOG), coredata(GOOG))

# Step 4: Plot Apple stock closing price
p1 <- ggplot(apple, aes(x=Date, y=AAPL.Close)) +
  geom_line(color="blue", linewidth=1.2) +
  labs(title="Apple Stock Closing Price (2024)", x="Date", y="Price (USD)") +
  theme_minimal()
print(p1)
ggsave("output_pics/apple_closing_price.png", p1, width=10, height=6, dpi=300)

# Step 5: Calculate moving averages for Apple
apple$MA20 <- SMA(apple$AAPL.Close, n=20)
apple$MA50 <- SMA(apple$AAPL.Close, n=50)

p2 <- ggplot(apple, aes(x=Date)) +
  geom_line(aes(y=AAPL.Close), color="black") +
  geom_line(aes(y=MA20), color="red") +
  geom_line(aes(y=MA50), color="blue") +
  labs(title="Apple Stock with Moving Averages", x="Date", y="Price (USD)") +
  theme_classic()
print(p2)
ggsave("output_pics/apple_moving_averages.png", p2, width=10, height=6, dpi=300)

# Step 6: Compare Apple, Microsoft, Google (normalized prices)
apple$norm <- apple$AAPL.Close / apple$AAPL.Close[1]
microsoft$norm <- microsoft$MSFT.Close / microsoft$MSFT.Close[1]
google$norm <- google$GOOG.Close / google$GOOG.Close[1]

combined <- data.frame(
  Date = apple$Date,
  Apple = apple$norm,
  Microsoft = microsoft$norm,
  Google = google$norm
)

combined_long <- combined %>%
  tidyr::pivot_longer(cols=c("Apple","Microsoft","Google"), names_to="Company", values_to="NormalizedPrice")

p3 <- ggplot(combined_long, aes(x=Date, y=NormalizedPrice, color=Company)) +
  geom_line(linewidth=1.2) +
  labs(title="Stock Performance Comparison (Normalized)", x="Date", y="Relative Price") +
  theme_light()
print(p3)
ggsave("output_pics/stock_comparison.png", p3, width=10, height=6, dpi=300)

# Step 7: Basic statistics
summary(apple$AAPL.Close)
summary(microsoft$MSFT.Close)
summary(google$GOOG.Close)

# Step 8: Candlestick chart for Apple
png("output_pics/apple_candlestick.png", width=1200, height=600, res=100)
chartSeries(AAPL, theme="white", type="candlesticks", TA="addVo()")
dev.off()
