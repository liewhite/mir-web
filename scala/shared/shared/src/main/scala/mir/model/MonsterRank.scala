package mir.model

/**
 * 怪的档位（数据表没有这个标记，本服按怪名写在数值表 tables/monsters.tsv 的 boss 列）。
 * boss 只管看得到：boss 进视野提示、小地图标记、boss 日志和现状报告、图鉴排前面。
 * 刷新、爆率、走路、诱惑都不按档位换算（各自写在 spawns.tsv、drops.tsv、monsters.tsv 的实际值和「不能诱惑」名单里）。
 * 精英档 12-01 #1536 删了（原 15 种精英改成 boss；其中成群刷的楔蛾、沃玛战将、尸王 12-02 #1548 又拿掉，回到普通）。
 */
enum MonsterRank(val label: String):
  /** 没写进表的怪：照原版 */
  case Common extends MonsterRank("普通")
  case Boss extends MonsterRank("boss")
