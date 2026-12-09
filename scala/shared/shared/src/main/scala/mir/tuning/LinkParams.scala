package mir.tuning

/**
 * 游戏里通往外部页面的链接 links.tsv（#1866）：键值表（读法见 KeyValueSchema）。
 * 页面是 muliao 上的排行榜、数值表，地址是用户在 muliao 界面点「分享」生成的链接（带签名，过期或重新生成后在这里换，换表即生效）。
 * 客户端（mir.client.ui.Board 小地图下面一排键）现查 `Tuning.current(LinkParams)(LinkParams.键)`；写「无」就不显示那个键。
 */
object LinkParams extends KeyValueSchema("links.tsv"):
  /** 不显示那个键时写的词 */
  val Absent = "无"

  /** 排行榜页面（muliao 页面 mir-rank 的分享链接，#1555） */
  val rankPageUrl = optUrl("rankPageUrl", Absent)

  /** 数值表页面（muliao 页面 mir-tables 的分享链接） */
  val tablesPageUrl = optUrl("tablesPageUrl", Absent)
