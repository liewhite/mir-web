package mir.tuning

/**
 * 交易所的规矩 exchange.tsv（#1776）：键值表（读法见 KeyValueSchema）。规则代码（mir.rules.ExchangeRules）现查，换表后马上生效：
 * 手续费、挂单时长挂单时记进那一单，只管之后挂的；每人最多几单改小了已挂的不撤。
 */
object ExchangeParams extends KeyValueSchema("exchange.tsv"):
  /** 成交时从卖家所得里扣的手续费（百分数，用户 12-08 定 5） */
  val exchangeFeePct = int("exchangeFeePct", 0, 100)
  /** 挂单多少小时没人买就下架进卖家仓库（用户 12-08 定 48） */
  val exchangeLotHours = int("exchangeLotHours", 1, 24 * 30)
  /** 一个角色同时最多挂几单 */
  val exchangeMaxLots = int("exchangeMaxLots", 1, 200)
  /** 一单的标价范围（金币总价） */
  val exchangeMinPrice = int("exchangeMinPrice", 1, Int.MaxValue)
  val exchangeMaxPrice = int("exchangeMaxPrice", 1, Int.MaxValue)

  ascending(exchangeMinPrice, exchangeMaxPrice)
