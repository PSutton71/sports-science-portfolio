# Travel Readiness Reports for a Women's Soccer Team

## Overview
This project creates individual athlete travel plans and a team report for each stage of a trip to an away game. It reads one Excel workbook of monitoring data. The goal was to give staff and players one clear, printable page for each stage of the trip: what to do each day and how each player is coping. The stages are Prep, One week out, Travel day, Arrival, Game day and Recovery. The plan covers sleep, light timing for jet lag, fluids, heat preparation and training. Each report is a self-contained, one-page HTML file sized for US Letter, with an optional matching PDF, so it can be opened on any device, handed to a player or printed for the team room.

> **Data disclaimer:** All data in this project is completely fake. The player names, numbers, positions, opponents, games and every measurement are made up for demonstration only. The data does not mimic, represent or come from any real team, league, club or athlete. It describes a fictional women's soccer/football team.

## Problem
Away games, especially long trips across several time zones into hot conditions, mix several things that affect performance: jet lag, poor sleep, dehydration, heat strain and travel fatigue. The data needed to manage them was spread across separate sources: sleep diaries, wellness questionnaires, saliva hydration tests, menstrual cycle tracking, GPS heart rate and jump testing. Staff needed one view of who was adapting and who needed attention. Players needed a simple day-by-day plan saying when to sleep, when to get or avoid bright light, how much to drink and why, based on their own data.

## Data
All data is read from one Excel workbook (`soccer_travel_data.xlsx`), with one sheet per source:
- **Games**: game date, opponent, city and country, kickoff time, departure and arrival dates and times, return date, UTC offsets and expected heat (WBGT)
- **Schedule**: daily session plan, session start time and heat-prep notes (afternoon heat sessions, sauna)
- **Demographics**: roster, number, position, body mass, habitual bedtime and wake time, chronotype and contraception type
- **Sleep**: time tried to sleep, final wake time, time to fall asleep and time awake during the night (used to calculate total sleep time)
- **Wellness**: Hooper index items (sleep quality, fatigue, stress, muscle soreness, mood) and a 0-10 jet lag rating
- **Hydration**: MX3 saliva osmolality and morning body mass
- **Menstrual**: cycle or pill day, symptoms and whether symptoms affected training
- **GPS**: average heart rate in the warm-up of each session
- **CMJ**: countermovement jump height (best trial per day)

## Tools
- R
- readxl
- dplyr
- base64enc
- jsonlite
- chromote (optional, for PDFs)
- rstudioapi (optional, to set the working folder)
- Microsoft Edge or Google Chrome (for PDF export)
- HTML, CSS and inline SVG

## Outcome
Created an automated workflow that reads the workbook, joins every source into one row per player per day, lines each day up against the game (-1 = day before), and calculates:
- **Personal baselines**: each player's normal sleep, Hooper score, MX3 hydration, jump height and warm-up heart rate, taken from a window 21 to 10 days before the game, with minimum spreads so normal day-to-day noise isn't flagged
- **Readiness status**: an average z-score across sleep, wellness, hydration and jump, flagged On track, Watch or Check in against each player's own normal. On travel, arrival and game day, almost everyone dips below their home normal, so players are compared with the team's dip instead (Adapting as expected or Slower than team). Severe menstrual symptoms always trigger a medical check-in.
- **Body clock estimate**: for trips of 3 or more time zones, an estimate of how many hours each player's body clock is behind or ahead of local time each day. It uses travel direction, chronotype and any earlier bedtimes before an eastbound flight. From this it builds personal bright-light and sunglasses windows around the estimated core temperature low point.
- **Daily targets**: bed and wake times (including 45-minute earlier shifts before flying east), fluid targets in ml/kg scaled for training, heat prep and hot destinations, pre-training fluids, and electrolyte guidance

A simple console menu lets staff pick a game, a stage, and then one athlete, the team report, or every athlete plus the team report. The HTML template (`travel_report_template.html`) holds all styling: team colors set as CSS variables, a gradient header with an optional team logo, color-coded status bars, tiles and tables. Each athlete report includes a status bar, three main goals, a day-by-day plan with a 24-hour light and sleep strip, two-week trend tiles for sleep, wellness and hydration, plain-language "Why this plan" notes drawn from the player's own data (including cycle phase), and a daily check-off table. The team report includes key numbers for the day, status counts, a named "Needs attention" list with reasons, team trend charts, a team plan for meals, light, training and bedtimes, and a "What on track looks like" checklist with escalation points. Missing data is shown as a dash or a grey "No data" status rather than breaking the report.

## Applied Use
- Hand each player her own one-page plan before each stage of the trip so she knows exactly when to sleep, get light, avoid light and drink.
- Use the status bar and "Needs attention" list to find players who are adapting more slowly than the team, and check in with them before the next session.
- Use the light-timing windows and the estimated "kickoff feels like" time to plan training times, meals and the team's daily schedule at the destination.
- Track heat adaptation in the prep weeks by watching warm-up heart rate fall across the hot afternoon sessions.
- Watch MX3 hydration and cycle-phase notes to target fluid and electrolyte support to the players who need it most.
- Print or export to PDF for team-room boards, travel folders and staff meetings.

![Travel readiness report screenshot1](Image_1.png)
![Travel readiness report screenshot2](Image_2.png)
![Travel readiness report screenshot3](Image_3.png)
![Travel readiness report screenshot4](Image_4.png)
![Travel readiness report screenshot5](Image_5.png)
