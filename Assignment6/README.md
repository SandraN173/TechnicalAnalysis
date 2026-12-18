# Assignment 6 – Technical Analysis Using R

Student: Sandra Noureddine

Course: BDA400 – Data Science Tools and Techniques

## Project Overview

This project implements an interactive stock portfolio
dashboard using R Shiny, ggplot2 and Yahoo Finance.

## Features

- Stock selection: AAPL, MSFT and AMZN
- Custom date range filtering
- Daily, weekly and monthly time frames
- Line, candlestick and area charts
- Customizable moving averages and RSI periods
- RSI and MACD visualizations
- Technical indicator on/off controls
- Buy, Sell and Hold trading signals
- Chart annotations and trading signal summary

## Running the Application

1. Download all files from the Assignment6 folder.
2. Open Assignment6.Rproj in RStudio.
3. Install shiny, ggplot2, quantmod and TTR if needed.
4. Open app.R.
5. Click Run App.

An internet connection is required to retrieve
historical stock data from Yahoo Finance.

## Testing Results

| Stock | Time Frame | Chart | Observations | Result |
|---|---|---|---:|---|
| AAPL | Daily | Line | 250 | Passed |
| MSFT | Weekly | Candlestick | 53 | Passed |
| AMZN | Monthly | Area | 12 | Passed |
| AAPL (Oct-Dec) | Daily | Line | 64 | Passed |

The custom indicator functions were reused from
Assignment 5.

The trading signals are for educational purposes.
