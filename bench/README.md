# Benchmarks

Three kinds. None is part of the application or of the tests.

## The whole server

```
sbt --client "bench/runMain bench.LoadTest [seconds] [callers] [part of a path] [folder for the answers]"
```

Starts the server with a PostgreSQL in Docker and sends the requests of the application one after the other, each
with a new DPoP proof. Without arguments it takes about a minute and a half: one caller, one second for each
request after a second of warm-up.

The database is the same in every run (`BenchData.scala`): one user with 15,000 transactions, 2,500 trades and
accounts in three currencies, 500 others, 200 assets with ten years of prices, and the exchange rates of the
European Central Bank since 1999.

The client is in the same JVM, and the database does not wait for the disk. So the numbers are for comparing two
versions, not for how many users a server can have. `/me` shows what a request costs without any report.

### Comparing two versions

```
sbt --client "bench/runMain bench.LoadTest 1 1 / /tmp/before"
# change something
sbt --client "bench/runMain bench.LoadTest 1 1 / /tmp/after"
python3 bench/compare.py /tmp/before /tmp/after
```

This also compares the answers, byte for byte. Do both runs on the same day: some reports are about today.

### Where the time goes

```
sbt --client 'set bench / run / javaOptions += "-XX:StartFlightRecording=filename=/tmp/run.jfr,settings=profile"; bench/runMain bench.LoadTest 8 1 performance; session clear'
jfr view hot-methods /tmp/run.jfr
```

## How much one server can do

```
sbt --client 'set bench / run / javaOptions := Seq("-Xmx460m", "-XX:ActiveProcessorCount=2", "--enable-native-access=ALL-UNNAMED"); bench/runMain bench.LimitsTest 5 8 8,32,100,200,300 200 0; session clear'
```

Needs `wrk`. The arguments are the seconds for each line, the sizes of the connection pool, how many requests are sent at once,
`MAX_CONCURRENT_REQUESTS` and `INTROSPECTION_CACHE_SECONDS`. This takes about a minute and a half, 30 seconds of it
for the warm-up: with less, the first lines are much too slow.

- 500 users send the requests of the ordinary pages, mixed. They are signed before, and `wrk` is a program of its own, so the
  sender hardly slows the server down.
- `-Xmx460m` is what Java gets in the Pod. `ActiveProcessorCount` only says how many threads Java starts. It is no limit, so
  `CPUs` can be higher.
- Below each line is why requests were refused. `concurrency` is any of our limits: all requests, those of one user, or
  the heavy ones.
- `CPU ms/ok` also has the work of the authorization server of the tests, which is in the same JVM. The real server needs less.

The results are in the main README, under "How much one server can do".

## Single calculations

```
sbt --client "bench/Jmh/run -f 1 -wi 3 -i 3 -w 1 -r 1 -prof gc"
```

`PortfolioBench` values five years of an account, `StatementBench` reads the files of banks. For a number to rely
on, leave the arguments out: that takes many minutes.

## JSON imports

```
sbt "bench/Jmh/run -f 2 -wi 3 -i 5 -w 1 -r 1 -prof gc JsonImportBench"
```

`JsonImportBench` compares the request decoder with the previous tree-based validation and typed
decoding on the same arrays of 1 and 1,000 closing prices. It checks that the results agree before
timing. Throughput counts complete arrays per second. The benchmark excludes HTTP and PostgreSQL.

### Jsoniter versus ZIO JSON

In a local run on JDK 25.0.5.1 with JMH 1.37 and one benchmark thread, the direct jsoniter
decoder processed about twice as many imports per second as the previous ZIO JSON path.
The comparison includes the change from tree-based validation to direct validation.

| Benchmark | ZIO JSON | Jsoniter | Improvement |
|---|---:|---:|---:|
| Single-row imports/s | 1,230,656 | 2,555,571 | **2.08×** |
| 1,000-row imports/s | 1,567 | 3,042 | **1.94×** |
| Memory allocated per single-row import | 2,048 B | 960 B | **53% less** |
| Memory allocated per 1,000-row import | 1,558 KB | 896 KB | **42% less** |

Each chart uses its own scale. Allocation figures use `gc.alloc.rate.norm` with 1 KB = 1,000 bytes.

```text
Single-row imports per second

ZIO JSON   ████████████              1.23M
Jsoniter   █████████████████████████ 2.56M

1,000-row imports per second

ZIO JSON   █████████████             1,567
Jsoniter   █████████████████████████ 3,042
```

## Attachment staging

```
sbt "bench/Jmh/run -f 1 -wi 3 -i 4 -w 1 -r 1 -prof gc UploadBench"
```

`UploadBench` stages a 1 MiB stream, computes the digest and removes the temporary file on every
iteration of the benchmark method. It uses prebuilt input chunks and excludes the HTTP and S3 calls.
Compare `gc.alloc.rate.norm` (bytes allocated per upload) and average time on the same filesystem.

In a short local run on JDK 25 and ZIO 2.2.0, batching writes in one 64 KiB buffer reduced allocations
across all three input sizes. The timing estimates varied between iterations, especially for small chunks.

| Input chunk | Before (KiB allocated per upload) | Buffered (KiB allocated per upload) |
|---|---:|---:|
| 1 KiB | 3,375 | 996 |
| 8 KiB | 1,351 | 225 |
| 64 KiB | 1,098 | 129 |

## What was found

On an Apple M1, one caller, the middle of all answers:

| Request | Before | After | Memory before | Memory after |
|---|---|---|---|---|
| Performance over 5 years | 538 ms | 206 ms | 890 MB | 356 MB |
| Net worth over 5 years | 221 ms | 72 ms | 287 MB | 70 MB |
| Portfolio history of a year | 217 ms | 56 ms | 297 MB | 84 MB |
| Income over 5 years | 149 ms | 14 ms | 147 MB | 13 MB |
| Budgets | 39 ms | 17 ms | 31 MB | 7 MB |
| Summary of a month | 27 ms | 8 ms | 24 MB | 1 MB |
| Objectives | 29 ms | 6 ms | 23 MB | 0.5 MB |

- Every report read all exchange rates since 1999, and most of the portfolio read all prices of each asset. Now they
  read those of their own days (`FxRateQuery`, `MarketRepository.quotes`).
- Looking up a price or a rate built a new tree each time. `DatedValues` searches in an array.
- What is left of a loan was calculated until its last month, for each date again.
- `amount == 0` on a `BigDecimal` with cents makes Scala throw and catch an exception. Use `amount.signum == 0`.
- The keys of imported transactions were written with `"%02x".format`: 17 ms for 5,000, and 1.4 ms with `HexFormat`.

Later, on another day, old and new measured in turn (old, new, new, old):

| Request | Before | After |
|---|---|---|
| Suggestions for recurring transactions | 84 ms | 38 ms |
| Recording a transaction | 17 ms | 14 ms |

- The suggestions sorted whole transactions by account, kind and title, several times. Now each payee has a number,
  only the needed columns go on, and what can't repeat is left out early. The transaction that is shown is looked up
  at the end: a join to all transactions in the middle made it slower for a user with many subscriptions, and this
  data has none, so check such a user too when that query changes.
- What is left of recording a transaction is mostly `/me` (5 ms) and adding up what the user has stored, which reads
  all of the user's transactions. A remembered total would be faster, but several servers could then pass the limit.

Later again, one second for each request, the old and the new code on the same day. All 26 answers are byte for byte the
same:

| Request | Before | After | Memory before | Memory after |
|---|---|---|---|---|
| Performance over 5 years | 239 ms | 126 ms | 361 MB | 204 MB |
| Net worth over 5 years | 84 ms | 36 ms | 71 MB | 34 MB |
| Trend over 5 years | 64 ms | 46 ms | 28 MB | 17 MB |
| Portfolio history of a year | 58 ms | 41 ms | 85 MB | 52 MB |
| Pivot table of a year | 49 ms | 19 ms | 7 MB | 3 MB |
| Suggestions for transfers | 44 ms | 27 ms | 32 MB | 14 MB |
| Holdings | 27 ms | 19 ms | 23 MB | 15 MB |

- The prices were read for one asset after the other. The prices of a day are next to each other in the table, those of
  an asset are not: 52,040 pages for 40 assets, and 1,607 when all are asked for at once.
- The net worth of 60 month ends read the prices of every day in between. One old transfer of shares made even the
  holdings of today read all prices since then. Now a report reads the prices of the days it asks for (`ValuedDays`).
- Each position was converted on each day by itself, with a rate of 34 digits. Now what is in the same currency is added
  up first. Prices and quantities are multiplied without the zeros at their end, because Java is much faster with a
  number that fits in a `long`.
- A pivot table read the same transactions four times, for the cells and three kinds of totals. The totals are the sums
  of the cells, except with tags, which needs two queries.
- The trend sorted by category, which it doesn't show.
- The search for transfers loaded all transactions whole. Now only the five columns it compares, and the whole ones of
  the pairs that are shown.
- What is left of the trend and of the suggestions for recurring transactions is nearly all in the database.

On January 2, 2027, two seconds for each request, measured in turn (old, new, new, old; the middle of each pair). All
26 answers are byte for byte the same:

| Request | Before | After | Memory before | Memory after |
|---|---|---|---|---|
| Performance over 5 years | 104 ms | 63 ms | 190 MB | 85 MB |
| Net worth over 5 years | 39 ms | 31 ms | 34 MB | 33 MB |
| Portfolio history of a year | 36 ms | 28 ms | 49 MB | 32 MB |
| Income over 5 years | 15 ms | 9 ms | 13 MB | 5 MB |
| Summary of a month | 11 ms | 9 ms | 0.8 MB | 0.8 MB |

- A daily history went through all positions of all accounts on every day. `OpenHoldings` has one running total for each
  asset and changes only those that were traded. The totals are exact: rounding each step to 34 digits means counting
  digits, which took most of the time of the additions.
- Income replayed every trade since the first one. It now reads only the dividends and interest.
- Prices were sorted by day, though the database nearly always answers them in that order. `DatedValues` checks first.
- The database answers most statements in less than a millisecond, but each way to it and back costs about 0.4 ms. What
  doesn't need another answer is now asked for at the same time (exchange rates with prices, the net worth's two
  halves, the summary's sums and counts), and two queries that always go together share a transaction.
- What is left of income and of the summary is mostly what every request costs, about 7 ms for `/me`. That includes
  the work of the client, which runs in the same JVM and signs a proof for each request.

### Price lookup, returns and budget totals

Compared with `bd87b91` on JDK 25. Each number averages two runs per version, with the order
reversed for the second pair. For the baseline report benchmark, the old service called
`Performance.measure` and `Performance.curve` separately. The new report shares their growth index.

```sh
sbt 'bench/Jmh/run -f 1 -wi 3 -i 5 -w 1 -r 1 -prof gc PortfolioBench.(makePriceTable|makeFxTable|performanceReport|valueEveryDayOf5Years)'
```

| Calculation | Before (ms) | After (ms) | Before (MB allocated) | After (MB allocated) |
|---|---:|---:|---:|---:|
| Build price table | 2.793 | 1.640 | 8.76 | 2.62 |
| Build exchange rate table | 0.137 | 0.108 | 0.52 | 0.25 |
| Calculate returns and chart from daily values | 0.730 | 0.635 | 4.90 | 4.42 |
| Value each day over five years | 14.79 | 12.77 | 32.87 | 33.46 |

The JMH fixture has a price every day, so lookup can use the day offset. The HTTP fixture
skips weekends, so lookup still uses binary search. Both avoid intermediate date and value
pairs when loading ordered quotes.

With `bench.LoadTest 2 1 /`, all 26 read responses matched byte for byte in both comparisons.
The table shows the mean of each run's median latency and its allocation per request, including
the client. These short runs with one caller show no consistent improvement in HTTP latency.

| Request | Before (ms) | After (ms) | Before (MB allocated) | After (MB allocated) |
|---|---:|---:|---:|---:|
| Portfolio performance, five years | 60.30 | 61.75 | 88.24 | 80.02 |
| Portfolio history, one year | 26.35 | 25.45 | 32.06 | 30.99 |
| Budget summary, one month | 7.45 | 7.15 | 0.79 | 0.73 |
| Budget trend, five years | 46.05 | 46.60 | 17.26 | 17.31 |
| Budget balances | 11.30 | 11.15 | 0.48 | 0.42 |
| Budget balance history, five years | 15.65 | 16.25 | 4.11 | 3.95 |
