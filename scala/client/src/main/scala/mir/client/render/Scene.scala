package mir.client.render

import mir.client.assets.MapData
import mir.core.*
import mir.protocol.{ActorView, FieldView, GroundView}

/** 画面上的显示开关（只在本机，存 localStorage；界面在 #1156 的设置窗口里改）。 */
final case class ViewOptions(
    showHpBars: Boolean = true,
    showItemNames: Boolean = true,
    showMonsterNames: Boolean = true,
    /** 地上比身上强的装备名字换色（#1200） */
    upgradeHint: Boolean = true,
    soundOn: Boolean = true,
    musicOn: Boolean = false,
    /** 电脑上用原版鼠标操作（#1353，默认开）；关掉用摇杆、攻击键、技能环。触屏设备不看它（见 ControlMode） */
    classicControls: Boolean = true,
    /** 原版鼠标操作下也在右边画 F1–F8 两列看冷却（用户 12-09 #1830：默认开、可关；#1866 起是两列、不能点）；摇杆模式总画技能环，不看它 */
    classicSkillRing: Boolean = true,
    /** 队友位置（#1621，原版没有，默认开）：小地图、大地图画同图的队友，组队窗口旁写每人在哪 */
    showMates: Boolean = true
)

object ViewOptions:
  given zio.json.JsonCodec[ViewOptions] = zio.json.DeriveJsonCodec.gen

/**
 * 这一帧要画的全部东西：由客户端状态拼出（自己已换成本地先走的样子），渲染器只读它。
 * server 是估计的服务器此刻（动作、特效按它算），local 是本地时钟（飘字、气泡、物件动画）。
 */
final case class Scene(
    map: MapData,
    me: ActorId,
    actors: Iterable[ActorView],
    ground: Iterable[GroundView],
    /** 地上持续的法术（火墙、困魔咒） */
    fields: Iterable[FieldView],
    fx: Transients,
    /** 锁定的目标：脚下画红圈 */
    target: Option[ActorId],
    /** 鼠标指着的对象（原版操作 #1353）：关了「怪物显示名字」也显示它的名字 */
    hovered: Option[ActorId],
    /** 自己隐身（画成半透明） */
    meInvisible: Boolean,
    server: Millis,
    local: Double,
    options: ViewOptions,
    /** 地上比自己身上强的装备（名字换提升色，#1200） */
    upgrades: Set[GroundId] = Set.empty,
    /** 头顶名字按行会关系换色的玩家（#1603，见 GameClient.guildTies） */
    ties: Map[ActorId, mir.model.GuildTie] = Map.empty
)
