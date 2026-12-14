package mir.tuning

/**
 * 仓库分页 storage.tsv（#1961）：键值表（读法见 KeyValueSchema）。规则代码（mir.rules.Shelves）现查，换表后马上生效；
 * 改小了已有的页和名字不动，只是不能再新建、再起长名字。
 */
object StorageParams extends KeyValueSchema("storage.tsv"):
  /** 一个角色的仓库最多几页（连「默认」页） */
  val storageShelvesMax = int("storageShelvesMax", 1, 50)
  /** 自建页的名字最多几个字 */
  val storageShelfNameMax = int("storageShelfNameMax", 1, 20)
