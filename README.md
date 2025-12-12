POWER BI
Measure,DAX Formula,Notes
TotalVisitors,Total Visitors = SUM('Tourist Arrivals'[Visitors]),A base measure for subsequent calculations.
OccupancyRate,"Occupancy Rate = DIVIDE(SUM('Hotel occupancy'[Rooms Occupied]), SUM('Hotel occupancy'[Total Rooms Available]), 0)",Ensure your Hotel table has columns for occupied and available rooms.
VisitorsLY,"Visitors LY = CALCULATE([Total Visitors], SAMEPERIODLASTYEAR('Dim_Date'[Date]))",Calculates total visitors from the same period last year.
TouristGrowth,"Tourist Growth % = DIVIDE([Total Visitors] - [Visitors LY], [Visitors LY])",Calculates Year-over-Year growth percentage.
TotalFestivalDays,Total Festival Days = COUNTROWS('Festival events'),"Basic count, or use a filtered count for complex analysis."
FestivalVisitors,"Festival Visitors = CALCULATE([Total Visitors], 'Festival events')",Simple version: assumes the Festival table contains a date range and filters the entire model.
