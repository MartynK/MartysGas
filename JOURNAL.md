# JOURNAL

## 2026-10-31 CO logger: first model

- Exports committed as received (USB2, USB3, v4, v43, v5, until_2026.07.16.1806). Logging interval 10 s in mid-July, 30 s late July to early August, 60 s from 2026-09-17. Gap 2026-08-05 to 2026-09-17 (battery failure).
- Marton confirmed the two large events as real (2026-09-25 peak 526 ppm, 2026-10-09 peak 884 ppm per-minute max), both with the kitchen hood (páraelszívó) running, so depressurisation spillage of the open-flue heater is the working mechanism. Heater serviced in between with no meaningful corrective step.
- 34 events >= 10 ppm. Rate 2.1 per day in 2026-07/08 against 0.25 per day in 2026-09/10, with July thinned to 60 s instantaneous samples so the drop is not a sampling artefact.
- Worst-case COHb (adult beside the logger throughout, CFK, textbook parameters): 1.9 % at rest and 3.0 % in light activity for 2026-09-25; 3.8 % and 6.2 % for 2026-10-09. Every small event stays under 1 %.
- Decay: half-life about 10 to 11 min in the two incidents (k about 4 per hour, windows open), 2 to 7 min in small events, which is faster than any room air exchange, so the small ones read as a passing plume at the logger rather than a mixed room.
- Baseline outside events: zero at night in July; from about 2026-09-19 a slow 1 to 2 ppm level, flat across hours, lag-60 ACF 0.75, not raised after events, weakly higher on colder nights (r -0.55 with tmin over 37 days). Inside the stated zero offset of this sensor family (±2 ppm on the EL-USB-CO300 datasheet), so the level cannot be read as real CO; the shape can only be told apart from drift with an outdoor reference (Gilice tér station) or a zero check in clean air. Open.


## 2026-12-21 Yearly official reading, and which window the bill uses

- 12122.0 m3 at about 11:10, read by an independent party (yearly reading, éves leolvasás). Whole m3 only; the fraction was not recorded. `inst/extdata/gaz.xlsx` got a sixth column, `Megjegyzes` (free-text remark), filled for this row only. The import and the add-meter script carry it through unchanged (checked: rows 1 to 345 identical, pipeline rerun with the column in place).
- Model printout: year-end balance +14.1 m3 (-17.3 to 45.5), 22 % chance of exceeding, against +20.8 and 11 % the day before. The jump is mostly day alignment: weather ended on 12-20, so the forecast still held the whole of 12-21 while the meter already included its first 11 hours; the day before it erred the other way. Aligned by hand: about +18 and 12 to 14 % now, about +16 and 15 % the day before. Model not changed.
- Established from MVM Next (<https://www.mvmnext.hu/lakossagirezsi/gyakorikerdesek-foldgaz>, <https://www.mvmnext.hu/foldgaz/rogzitettkedvezmeny>): the discount year runs 1 August to 31 July; no reading at the turn, the split uses a dictated or estimated value; the yearly settlement covers the time since the previous one and grants the sum of fixed daily allowances (since 2024-08-01 weighted to winter for gas heating, December 353 MJ a day, July 17); unused allowance does not cross 1 August. So the yearly reading closes the settlement period, not the quota year, and 31 December closes neither.
- Two whole-number readings: 10420 (2025-12-23) to 12122 (2026-12-21) = 1702 m3 in 363 days. Inference: 10420 was last year's official reading (whole number, settlement invoice of 2026-01-17). Nothing in the workbook says so.
- Inference, own arithmetic: allowance for 2025-12-23 to 2026-12-21 is 63,292 MJ, 1719 m3 at the 36.81 MJ/m3 implied by "at least 1729", 1819 m3 at MVM's illustrative 34.8. Since 2026-08-01 about 537 m3 used (meter interpolated at 11585) against 551 allowed at 36.81. The same remaining span last winter, 12-21 to 07-31, took about 1179 m3, so a repeat would end the discount year near 1716 m3.
- Tracking window left as it is (calendar year). **Decided 2026-12-23, his word: the model stays as is**, no move to August to July. For the record, the January 2026 settlement invoice (period, readings, heating value) would settle the inferences.

## 2027-01-01 Year boundary: closing 2026, and two faults in the model

- Reading 12236.813 m3, from a photo Marton sent at 11:40 (the photo carries no timestamp of its own, so the time is when he sent it). At his request a linearly interpolated point was added at local midnight: 12232.122 m3, marked `INTERPOLATED, not read` in `Megjegyzes`. The workbook stores UTC, so it shows as 2026-12-31 23:00.
- 2026 used 1716.3 m3 of 1729, 12.7 left. The opening value, 10515.8 on 2026-01-01, is itself interpolated over a 41-day gap (2025-12-23 to 2026-02-02); split by heat need instead of by days it is 10510.8, which gives 1721.3 used and 7.7 left.
- **iter5 stops on 1 January** ("'from' must be a finite number"): the fitted SD of cumulative heat is 0 on day 1, so z is infinite. iter1 to iter4 ran. It stays broken until a reading is logged on 2 January or later, and the efficiency ratio (this year's gas over this year's heat) means little for the first weeks. `data/decision_snapshot.Rdata` is still that of 2026-12-29. Not fixed.
- **2025 is counted more than once** in `obs_days_complete`: 892 rows for 365 days, so its yearly heat reads 4371 degree days instead of 3047. Already so in the commit of 2026-12-29; it raises the mean and widens the band used by the forecast. Cause not traced, not fixed.
- Stand-in for the 2027 forecast, outside the model (one row per day, 2026 efficiency of 0.513 m3 per degree day, 0.4 m3 a day for hot water, weather of the last ten years): 1713 m3 (95 % range 1487 to 1939), 44 % chance of exceeding 1729.
