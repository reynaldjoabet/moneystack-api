package moneystack.model.budget

/**
  * Where spending would usually be by today in the current period, as a share of the available
  * amount. The first of these that applies sets it (`source`):
  *   - history: the median share that up to 3 past periods with spending had spent by the same
  *     point (needs 2);
  *   - schedule: the budget's scheduled payments due by today, plus the share of days elapsed of
  *     whatever the scheduled payments leave of the available amount;
  *   - even: the share of days elapsed.
  *
  * @param aheadMinor
  *   how far spending runs ahead of `expectedMinor`
  */
final case class Pace(
    source: String,
    expectedPct: BigDecimal,
    expectedMinor: Long,
    aheadMinor: Long,
    ahead: Boolean
)
