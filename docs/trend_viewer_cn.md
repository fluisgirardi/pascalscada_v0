# THMITrendViewer 趋势曲线控件说明书（中文）

> **TEST STAGE / 测试阶段（2026-12-01）**
> 本文档描述的趋势曲线控件与运行时组态窗口为实验性快照，仅用于功能测试，
> **请勿用于生产环境**。对应 git 标签：`trendviewer-test-stage`。
> 完整排版版见《PascalSCADA 中文使用手册》第 33 章（PDF，188 页版）。

## 1. 组件概览

| 组件 | 类型 | 作用 |
| --- | --- | --- |
| `THMITagArchive` | 非可视 | 按周期采样 tag 写入 SQLite 归档库，供历史模式按时间段查询 |
| `THMITrendViewer` | 可视 | 内嵌 TAChart 的趋势查看器：曲线集合、在线/历史、组态、保存与导出 |

两个组件在 `pascalscada_hmi` 包，注册在控件面板 PascalSCADA 页。
归档依赖 `sqlite3.dll`，**只需放在你自己程序的 exe 同目录**（运行期由 SQLDB
的 `sqlite3conn` 动态加载）。`pascalscada_hmi.lpk` 不依赖 `sqlite3laz` 包，
因此 Lazarus IDE 本身不需要 `sqlite3.dll`，重装 IDE 也不会因此启动失败。

## 2. 核心机制：集合驱动

每个采集周期把 `(当前时间, 数值)` 追加进该曲线自己的 `TListChartSource`；
X 轴刻度源（`BottomAxis.Marks.Source`）直接绑定到这个集合，**每个时间标签
精确对应一个真实采集点**，不再有"时间窗口 + 刻度数量 + 等距抽点"的参数。

控件自带工具栏，左侧是 **5 个 24×24 纯图标按钮**（无文字，鼠标悬停显示中文提示）：
绿色播放 = 在线实时模式、时钟 = 历史查询模式、齿轮 = 曲线组态、绿色下箭头 = 导出 CSV、
红底白字 PDF = 保存当前曲线为 PDF。配置的保存与重载统一在「组态」窗口里完成
（保存配置 / 另存为… / 加载配置 / 打开…），工具栏不再重复放这两个按钮。
图标由控件在运行时用 Canvas 按 16 基准坐标重绘进 24×24 的 `TImageList`
（放大时重绘而非拉伸位图，线条清晰），
不依赖任何外部图片文件。整条顶栏统一高度 38px，工具栏按钮、标签、日期框、快捷按钮
一律按 `(顶栏高度 - 控件高度) / 2` 定位，**图标与右侧时间框严格垂直居中对齐**。
底部状态栏显示曲线条数、采集周期、刷新周期和 `当前点数/MaxPoints`。

工具栏**同一行右侧平铺历史查询区**：`开始时间` / `结束时间` 是带下拉日历的
日期时间选择器（点右侧箭头选年月日，时间精确到秒，不用手工输入），
外加 `最近5分钟` / `最近1小时` 快捷按钮和 `查询 >>`。不用打开组态窗口即可查询；
日期时间选择器来自 Lazarus 自带的 DateTimeCtrls 包（`pascalscada_hmi.lpk`
已声明依赖），组态窗口里的输入框仍可手填；
组态窗口里的「⑤ 历史查询」是同一功能。设计期可用 `ShowHistoryBar=False`
隐藏这一区（只影响查询控件，工具栏按钮保留），默认 `True`。

## 3. 三个周期（最容易混淆）

| 属性 | 类型 / 默认 | 含义 |
| --- | --- | --- |
| `SampleInterval` | `LongWord` / 1000 | 采集周期，毫秒：每隔这么久读一次 tag 并追加一个点 |
| `TimeRange` | `Integer` / 5000 | **图表刷新周期，毫秒**：每隔这么久重绘一次、更新 X 轴范围并读取集合 |
| `MaxPoints` | `Integer` / 3000 | 每条曲线集合最多保留的点数，超出后从头部丢弃最旧的点（循环覆盖） |

- `TimeRange` 早期版本曾是"显示时间窗口（秒）"，**现已改为刷新周期（毫秒）**。
  例：`SampleInterval=200`、`TimeRange=1000` → 每采 5 个点刷新一次；
  `TimeRange=0` → 每个点都刷新。
- 刷新判断按"采集点数计数"（`Round(TimeRange / SampleInterval)`，小于 1 取 1），
  不比较绝对时刻，避免定时器抖动漏刷造成图表左侧空档。
- X 轴范围取集合实际首尾；裁剪统一在刷新时刻做，保证曲线铺满绘图区。
- 标签文字由 `TimeFormat`（默认 `hh:nn:ss`）生成，相邻重叠标签自动隐藏。

## 4. 曲线属性（THMITrendCurve）

| 属性 | 默认 | 说明 |
| --- | --- | --- |
| `Tag` / `TagName` | 空 | 绑定的 `TPLCNumber` 组件 / 归档标签名 |
| `Caption` | 空 | 图例名称 |
| `Color` | `clBlue` | 曲线颜色 |
| `LineStyle` / `LineWidth` | `psSolid` / 2 | 线型与线宽 |
| `ShowPoints` | `False` | 是否画出数据点标记 |
| `PointStyle` | `psCircle` | 圆点/方块/菱形/三角/十字/斜十字/星形/竖条 |
| `PointSize` | 5 | 点半径，1~50 |
| `PointColor` | `clDefault` | 点颜色；`clDefault` = 跟随曲线色 |
| `UseRightAxis` | `False` | 使用右侧数值轴 |
| `Visible` | `True` | 只控制显示，不影响继续采集 |

### 4.1 Y 轴数值范围（AutoAxis / AxisMin / AxisMax）

Y 轴是控件级属性（对所有曲线生效，左轴与右轴同时应用），可在对象检查器
或运行时「组态」窗口底部设置：

| 属性 | 类型 / 默认 | 说明 |
| --- | --- | --- |
| `AutoAxis` | `Boolean` / `True` | 自动缩放：TAChart 跟随数据的实际最小/最大值 |
| `AxisMin` | `Double` / 0 | 固定模式下的 Y 轴下限 |
| `AxisMax` | `Double` / 100 | 固定模式下的 Y 轴上限 |

- `AutoAxis=True`（默认）时 `AxisMin/AxisMax` 不生效；只有设为 `False`
  才固定范围。数据超出固定范围的部分不会显示。
- **`AxisMax` 必须大于 `AxisMin`**。若两者相等或最大值更小，控件会自动
  退回自适应，不会把 Y 轴锁死在一个无意义的退化范围上。
- 常见问题「Y 轴最大只能到 -1~1」：TAChart 在 `Min = Max` 或所有数据点
  数值完全相同时，会用 `DEFAULT_WIDTH = 2` 把范围兜底展开成 `-1..1`
  （见 `tagraph.pas` 的 `GetFullExtent.SetBounds`）。所以：
  1. 只把 `AutoAxis` 设为 `False` 却不填上下限（旧版本默认 0/0）会触发它；
  2. 即使自动缩放，若采集值一直是同一个常数（例如 demo 里 tag 恒为 0），
     也会出现同样的 ±1 范围。
  解决办法：设一个明确的 `AxisMin/AxisMax`（如 0~100），或让数据有变化。
- 这三项会随「保存配置」写入 INI（`General/AutoAxis`、`AxisMin`、
  `AxisMax`），加载配置与启动时自动恢复。

### 4.2 Y 轴刻度分辨率（AxisStep / AxisDecimals）

控制 Y 轴每格代表的数值与标签显示精度，对所有左/右数值轴同时生效，
同样可在对象检查器、组态窗口和 INI 里设置：

| 属性 | 类型 / 默认 | 说明 |
| --- | --- | --- |
| `AxisStep` | `Double` / 0 | 刻度间隔（每格数值）：如 `10`、`0.5`、`0.1`；`0`=交给 TAChart 自动取整齐步长 |
| `AxisDecimals` | `Integer` / -1 | 刻度标签小数位数：如 `2` → `12.34`；`-1`=自动 |

- `AxisStep=0`（默认）时完全保持 TAChart 原来的自动刻度，与旧版本一致。
- 设 `AxisStep=25` 时，Y 轴刻度按 `0 / 25 / 50 / 75 / 100` 这样固定间隔排列
  （从坐标轴下限附近对齐到步长的整数倍）；范围变化时刻度自动重建。
- `AxisDecimals` 只影响刻度标签文字，不影响采集与归档的数值精度。
- 组态窗口「④ Y 轴数值范围与刻度分辨率」里有「刻度间隔」和「小数位数」
  两个输入框，改动立即生效；随「保存配置」写入 INI 的
  `General/AxisStep`、`General/AxisDecimals`，加载时自动恢复。

## 5. 三种配置方式

### 5.1 设计期零代码（推荐）

`Curves` 已发布到对象检查器：选中控件 → `Curves` 右侧 `...` → 集合编辑器里
添加曲线、设置 `Tag` / `Caption` / `Color` / `ShowPoints` / `PointSize` 等。
配置随窗体保存进 `.lfm`，`FormCreate` 不需要写一行 `AddTag`。

```pascal
object HMITrendViewer1: THMITrendViewer
  TimeRange = 1000
  MaxPoints = 10
  AutoAxis = False
  AxisMin = 0
  AxisMax = 100
  Curves = <
    item
      Tag = PLCTagNumber1
      Caption = '流量'
      ShowPoints = True
      PointSize = 2
    end>
end
```

### 5.2 运行时「组态」窗口

工具栏齿轮图标（组态）打开配置窗口，曲线多时比逐条写代码方便：

- 左栏自动列出窗体上所有 `TPLCNumber`，可 Ctrl/Shift 多选，
  「添加选中 >>」「全部添加 >>」批量建曲线，重复标签自动跳过；
  **点左栏某个变量会联动选中中栏里对应的曲线并刷新右栏属性**，
  尚未添加曲线的变量会在底部提示，不会误选；
- 中栏是已添加曲线列表，可删除 / 清空，点选后右栏显示该曲线属性；
- 右栏：名称、16 色下拉 + **「自定义颜色…」系统颜色对话框（任意颜色）**、
  线型/线宽、显示数据点、点形状/大小、点颜色（自定义或「跟随曲线」）、
  使用右轴、显示该曲线；
- 「把此曲线的样式应用到全部曲线」一次把样式套到所有曲线；
- 窗口底部「④ Y 轴数值范围与刻度分辨率」：「自动缩放 Y 轴」复选框 + 最小值 /
  最大值输入框，以及刻度间隔 / 小数位数，取消自动缩放即固定范围，改动即时生效；
- 底部「保存配置 / 另存为… / 加载配置 / 打开…」操作 INI，改动即时生效。

窗口里新建的曲线默认 `ShowPoints=True`、`PointSize=4`。

### 5.3 代码方式（可选）

`AddTag(标签, 标题)`、`AddTagByName(标签名, 标题)`、`RemoveTag(索引)`、
`RemoveAllTags`、`SetCurveColor`、`SetCurveVisible`，或直接改曲线属性。

## 6. 配置持久化与自动加载

`SaveConfig` / `LoadConfig` 把曲线组合、模式、周期写入 INI，默认
`exe 同名 .trend.ini`，可由 `ConfigFile` 或方法参数指定。

| INI 键 | 说明 |
| --- | --- |
| `General/TimeRangeMs` | 刷新周期（毫秒整数）；旧键 `General/TimeRange` 按秒读入并自动 ×1000 迁移 |
| `General/MaxPoints`、`Mode`、`Count` | 集合上限、模式、曲线条数 |
| `General/AutoAxis`、`AxisMin`、`AxisMax` | Y 轴自动缩放开关与固定范围上下限 |
| `CurveN/*` | 每条曲线的全部样式字段（含 `ShowPoints` / `PointStyle` / `PointSize` / `Visible`） |

- 设计期设 `AutoLoadConfig=True` → 控件在 `Loaded` 时自动 `LoadConfig`，
  配合组态窗口「保存配置」即可**启动时零代码恢复画面**。
  INI 不存在时保留 `.lfm` 里的曲线；INI 存在时覆盖 `.lfm` 集合。
- `LoadConfig` 会按 `TagName` 在窗体上重新找到 `TPLCNumber` 组件并绑定回曲线，
  重载后曲线继续采集。
- `SaveConfig` / `LoadConfig` 由组态窗口底部的「保存配置 / 另存为… / 加载配置 /
  打开…」四个按钮调用（也可在代码里直接调用），是 INI 读写的唯一界面入口；
  工具栏不再放重复的保存 / 重载按钮。
- 保存 / 加载的结果显示在组态窗口底部信息栏；「另存为… / 打开…」还能选任意路径。
- INI 写在受限目录可能不完整，配置窗口会在信息栏提示，可「另存为…」换目录。

## 7. 历史归档与导出

`THMITagArchive` 属性：`DatabasePath`、`Active`、`Enabled`、
`SampleInterval`（毫秒）、`Items`（`Tag` / `TagName` / `Enabled`）、
`RetentionDays`、`MaxRowsPerTag`。
方法：`QueryRaw`、`TagNames`、`DeleteBefore`、`PurgeNow`，
`LastError` / `LastPurgeInfo` 保存数据库错误与上次清理结果。

**归档数据保留与自动清理**

**默认只写不删，数据会一直增长**（实测约 66 字节/行：1 个变量 1 秒 1 点
≈ 5.7 MB/天；10 个变量 ≈ 57 MB/天，一年约 21 GB）。注意趋势控件的
`MaxPoints` 只限制**内存里图表显示**的点数，与归档库无关。

| 属性 | 默认 | 说明 |
| --- | --- | --- |
| `RetentionDays` | `0` | 设为 N 则只保留最近 N 天，自动删掉 `ts < Now - N` 的记录 |
| `MaxRowsPerTag` | `0` | 设为 N 则每个标签只保留最新 N 行，超出部分按时间从旧到新删除 |
| 两者同时设 | — | 先按天数删、再按行数裁；都为 0 时**完全不清理**，保持旧行为 |

自动清理在 `SampleNow` 末尾触发：**首次采样立即执行一次**（把上次运行遗留的
超期数据清掉），之后最短间隔 60 分钟检查一次，常驻运行开销很小。也可随时手动
调用 `PurgeNow` 立即清理；`PurgeNow(True)` 额外执行 SQLite `VACUUM`，把空闲页
真正还给磁盘（不带参数只删数据，文件不缩小，但 SQLite 会复用空闲页，文件
大小会稳定在峰值不再增长）。结果写入 `LastPurgeInfo`，失败原因写入 `LastError`。

> 归档表只有 `tag_samples(tagname, ts, value)` 一张表和 `(tagname, ts)` 索引。
> 清理是 `DELETE` 而不是"覆盖固定行"，但因为 SQLite 复用被删页，设了保留
> 上限后文件不会无限增长。

### 7.1 历史数据的完整操作步骤

1. **设计期放一个 `THMITagArchive`**，在 `Items` 里加入要归档的 tag。
   关键是 `TagName` 必须和趋势曲线 `Curves[i].TagName` **完全一致**（区分大小写不匹配），
   否则数据写进库了但查询不到。
2. 设 `DatabasePath`（不填则默认 exe 同目录 `.archive.db3`）、`SampleInterval`
   （归档采样周期，毫秒），并把 **`Active` 设为 True**（默认 False，不勾就完全不采样）。
   把 `sqlite3.dll` 放到 exe 同目录。
3. 把趋势控件的 **`Archive` 属性指向这个归档组件**；`Curves` 里的 `TagName`
   与归档项一一对应。
4. 运行后归档会持续往 SQLite 写 `(tagname, ts, value)`。直接在**工具栏右侧的历史查询区**
   点「最近5分钟 / 最近1小时」，或用日期时间下拉框选起止时间 → 点「查询 >>」，
   控件自动切到历史模式并读取归档库。组态窗口右下角「⑤ 历史查询」提供同样的操作。
   也可以写代码：`HMITrendViewer1.ZoomTo(StartTime, EndTime);`（会同步工具栏上的查询框）。
5. 点工具栏绿色播放图标（在线）回到实时模式。

> 历史曲线的 X 轴会**自动缩放到实际查到的记录时间段**，不会用整个查询区间，
> 否则查 1 小时却只有十几秒数据时，所有点会挤在中间一个像素上看不见。
> 状态栏显示查询区间、曲线条数与实际数据时间段；查不到记录时会提示检查
> `Active` / `TagName` / 时间范围。数据导出见 7.2 节。

**历史模式下的鼠标交互**（只在历史模式启用，在线采集不受影响）：

| 操作 | 效果 |
| --- | --- |
| 滚轮向上 / 向下 | 以指针所在时刻为中心放大 / 缩小时间轴（每格约 20%） |
| 左键在绘图区拖出选框 | 框选放大到那段时间 |
| 右键拖拽 | 沿时间轴左右平移 |
| 双击绘图区 | 还原到本次查询的完整数据时间段 |

缩放和平移只作用于 X（时间）轴，Y 轴刻度保持不变，状态栏常驻操作提示。
这些操作只改变当前视图，**不会重新查询归档库**；要看别的时间段仍需改起止时间后点
「查询 >>」。重新查询或调用 `ZoomTo` 会自动回到完整数据范围。切回在线模式时，
历史模式留下的缩放会被清掉。

### 7.2 数据导出（ExportCSV）

**导出数据与保存配置互不冲突**：工具栏绿色下箭头 `ExportCSV` 写曲线**数据**
（默认 `程序名.trend.csv`），组态窗口「保存配置」调用 `SaveConfig` 写曲线**配置**
（`程序名.trend.ini`），后缀与内容都不同，不会互相覆盖。工具栏不再单独放保存按钮，
保存 / 另存为 / 加载 / 打开统一在组态窗口完成。

点导出会先弹「另存为」对话框选路径，再把**当前图上显示的数据**写成 CSV：在线模式
是采集集合里的点，历史模式是本次查询填充进曲线集合的记录（`UpdateHistory` 把查询
结果写进曲线集合，所以两种模式读同一份数据，不再依赖归档组件的 `Active` 状态）。

| 列 | 内容 |
| --- | --- |
| `timestamp` | 采样时刻 `yyyy-mm-dd hh:nn:ss.zzz` |
| 每条曲线一列 | 该时刻的数值；该曲线在这一刻没有记录时留空 |

所有曲线的时间点合并成一列（相差 1.5 毫秒内视为同一时刻），曲线标题含逗号或引号
会自动加双引号；数值统一用小数点，避免区域设置把 `12.5` 拆成两列；文件带 UTF-8
BOM，Excel 打开中文标题不乱码。写完后状态栏和结果提示都会显示行数与完整路径；
当前没有数据时只提示、不生成空文件。

代码里带文件名调用可跳过对话框、只更新状态栏，便于批处理：

```pascal
HMITrendViewer1.ExportCSV('D:\data\out.csv');
```

### 7.3 保存当前曲线为 PDF（ExportPDF）

工具栏红底白字 **PDF** 图标 = 把**当前图上显示的画面**存成一页 PDF：坐标轴、刻度、
图例、曲线都在，历史模式缩放 / 平移之后的视图也按当前状态保存。点图标先弹「另存为」
对话框，默认文件名 `程序名.trend.pdf`，写完后状态栏与结果提示显示完整路径。

实现上用 `TChart.SaveToImage` 把图表渲染成位图，再以 zlib（PDF `/FlateDecode`）
无损嵌入单页 PDF，页面按 96dpi 铺满图像，顶部有一行 ASCII 说明（模式、时间、曲线数）。
**不需要任何 PDF 组件包或外部工具**；中文图例、刻度文字直接来自渲染后的位图，因此
不存在 PDF 字体缺字问题，文件通常只有几 KB。

代码里带文件名调用同样跳过对话框、只更新状态栏：

```pascal
HMITrendViewer1.ExportPDF('D:\data\chart.pdf');
```

## 8. 源码位置

| 文件 | 内容 |
| --- | --- |
| `src/hmi/hmitagarchive.pas` | SQLite 建表、周期采样、按时间范围查询 |
| `src/hmi/hmitrendviewer.pas` | 曲线集合、采集/刷新、X 轴绑定、配置与导出 |
| `src/hmi/hmitrendconfigdlg.pas` | 运行时曲线组态窗口 |
| `src/hmi/hmiregister.pas` | 组件注册 |
| `pascalscada_hmi.lpk` | 单元清单与 SQLDBLaz / DateTimeCtrls 依赖（不含 sqlite3laz） |

## 9. 验证情况与已知限制

验证：`pascalscada_hmi` 包增量编译通过、IDE 重建成功；设计期 `.lfm` 集合版工程
在 `FormCreate` 无代码的情况下正确显示图例与曲线；组态窗口实测可批量添加
（重复跳过）、自定义颜色、批量套用样式、保存/加载 INI；连拍运行截图确认
时间标签每秒对应一个采集点，曲线铺满绘图区且无左侧空档。

测试阶段已知限制：

1. 长时间运行 / 多曲线大 `MaxPoints` 未做压力验证；
2. 在线数据来自当前 tag 值，未接真实 PLC 的历史回放需单独用归档库验证；
3. 归档模式依赖 `sqlite3.dll`（仅程序 exe 目录需要，IDE 不需要）；
4. INI 写入受目标目录权限影响。

对应 git 标签 `trendviewer-test-stage`。验证完成前请勿用于生产。
