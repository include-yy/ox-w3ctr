# 路线图（Roadmap）

当前重点是 **0.4 冻结前全库审阅**。Tier 1B 按七轮计划逐节走查源码和对应测试，再集中审阅测试基础设施和跨模块测试，最后做终版回归。

## Tier 1：0.4 稳定化

### 1A：锁定边界与契约

| 参考资料 | 生成与防漂移检查 |
|---|---|
| [选项兼容性对照表](doc/option-compatibility.md) | [gen-option-compatibility.el](tools/doc/gen-option-compatibility.el) |
| [外部依赖清单](doc/external-dependencies.md) | [gen-external-dependencies.el](tools/doc/gen-external-dependencies.el) |
| [INFO 读写契约](doc/info-contract.md) | [gen-info-contract.el](tools/doc/gen-info-contract.el) |

### 1B：跨切面不变量与终版回归

[工具索引](tools/README.md) · [Element Spec](doc/element-spec.org) · [自举检查](tools/doc/check-element-spec.el) · [独立 HTML 结构检查](tools/html/w3ctr-html-check.el) · [检查器测试](tools/html/w3ctr-html-check-tests.el) · [语料库回归指南](.agents/skills/ox-w3ctr-verify/references/harness.md)

[用户文档防漂移检查](tools/doc/check-user-docs.el) · [文档检查器测试](tools/doc/check-user-docs-tests.el) · [OINFO 基准与 MathJax 工具测试](tools/verify/verify-tests.el)

#### 0.4 冻结前全库审阅 `review`

按 [ox-w3ctr.el](ox-w3ctr.el) 的 `;;;` 大章顺序通读，保留现有分类。重点回看 0.3.0 以后的改动，尤其是 `2d6b548..5a693a2` 及后续的选项校验、状态隔离和 HTML 嵌套修复。

每节对照实现、[Element Spec](doc/element-spec.org) 和 [ERT](ox-w3ctr-tests.el)，检查职责划分、依赖方向、命名与调用顺序。遇到重复逻辑或多余封装时，说明简化后能保留哪些契约。发现缺陷先给最小复现和测试，涉及行为取舍的改动单独讨论。

- [x] **1. 文件头、后端注册与 User Configuration Variables**。核对包头、安装说明和 0.4 的 Emacs 版本目标。逐项核对转码器注册顺序、选项入口与默认值，复查文档开关和 Lisp 回调的边界。
- [x] **2. Basic utilities**。复查 OINFO 的写回与清理、属性解析和转义、严格 `NAME` 校验、确定性引用及全局 ID 注册。检查图片判定、属性分配和默认 CSS 缓存。沿 JSON-RPC 调用链检查 helper 的启动、复用、失败和重启。
- [ ] **3. Greater elements**。复查脚注收集与重复引用、列表项和表格的内容结构，以及特殊块注册表、处理函数、属性覆盖和资源注入之间的关系。
- [ ] **4. Lesser elements，TOC requests 至 Paragraph**。检查目录请求、公式编号与引用、服务端方程 ID、目录副本和组装。复查原始 HTML、Lisp 求值和结构化数据的责任边界，以及图片和段落包装。
- [ ] **5. Lesser elements，Fontify token IR 至 Source Block**。复查 Fontify 引擎切换及报告归属。沿代码引用、示例块、源码块和行内源码检查标签剥离、行号续排及自链接。核对 [jstools](jstools/) 与 [样式表](assets/style.css) 的约定。
  - [ ] **CSS 行号槽宽度** `css`。对比 `-n` 和 `+n` 跨越第 99、100 行的示例，检查普通文本和带制表符的代码起始位置。若当前 `min-width: 2.5ch` 造成明显跳动，再比较 `3ch` 的效果，记录是否值得调整。
- [ ] **6. Objects**。复查行内标记的字符串对、纯文本转义、时间戳与时区，以及普通链接、跨文件链接、数学引用和自定义协议的分派与报错。
- [ ] **7. Headline and Section、Template and Inner Template、End-user functions**。从标题层级和目录条目追到整页组装及导出命令，核对脚注节与低级标题的列表开合、导航栏、前后言开关、头部资源和整页与正文导出的差异。
  - [ ] **`;;; Objects` 之后的格式与 docstring** `doc`。按 [elisp-docstring](.agents/skills/elisp-docstring/SKILL.md) 逐节核对上述三章的排版、节头注释、函数签名与说明。回查对应的 `defcustom`，确认默认值、可禁用条件、回调参数、返回值和错误说明与调用点一致。

##### 增量走查与进度

从 `2bc3865` 开始，按源码顺序每次选一个或几个相邻的 `;;;;` 小节，连同对应的单元测试一起看。每次从首个未完成的单元接续，按需展开下表。完成一项就把对应的 ☐ 改为 ☑。

1. **独立审阅**。维护者与 AI 对照同一版本分别记录发现，各自完成后勾选自己的列。双方写完前不交换笔记，也不改动本次审阅的代码。
2. **合并与整改**。逐条核对发现，商定处理方式。需要修改时补充测试、修改实现、验证并提交，在末列记下结论或提交号。无需改动也记明结论。未决问题留在末列，解决后再勾选「整改完成」。
3. **继续或回查**。后续小节沿用已审阅的契约。若契约改变，重新打开受影响的单元，复查调用方及其测试。该轮所有单元和专项任务完成后，勾选上方对应轮次。

<details>
<summary>第 1 轮 · 文件头、后端注册与 User Configuration Variables</summary>

| 审阅单元 | 维护者 | AI | 整改完成 | 结论或提交 |
|---|:---:|:---:|:---:|---|
| 文件头与 Commentary | ☑ | ☑ | ☑ | `837cc9b` 补充 `History`，指向 Git 日志和发布标签。 |
| `Dependencies` | ☑ | ☑ | ☑ | 保留 `xml`，用 `xml-substitute-special` 解码 MathJax 方程 ID 后再查重。 |
| `Fundamental utilities` | ☑ | ☑ | ☑ | `837cc9b` 改写注释，验证 `plist-put` 更新和新增的属性都能从原列表读到。 |
| `Define Back-End` | ☑ | ☑ | ☑ | 转码器顺序和选项契约检查通过。引文及参考文献继续交给 Org 的 `oc` 处理。 |
| User Configuration Variables · `defgroup` | ☑ | ☑ | ☑ | 配置组与文件头说明一致。 |
| `Footnote` | ☑ | ☑ | ☑ | 核对了脚注包装、相邻引用分隔符和脚注节标题。 |
| `Item and Plain Lists` | ☑ | ☑ | ☑ | 复选框的三种选项与实际渲染及安全值检查一致。 |
| `Special Block` | ☑ | ☑ | ☑ | 已补充回调参数说明及 `:self-link` 约定。核对了头部资源回调的调用条件、参数和返回值。 |
| `Lisp Evaluation` | ☑ | ☑ | ☑ | `org-w3ctr-allow-eval` 默认关闭，文档选项不能开启。已核对三种求值入口和三种数据入口。 |
| `LaTeX` | ☑ | ☑ | ☑ | 公式引用的嵌套链接说明已移到实现旁并补例。核对了自定义回调的参数、返回值及裸引用处理。 |
| `Fontify token IR` | ☑ | ☑ | ☑ | 核对了 face 映射、扩展表优先级和按语言选择引擎的配置。 |
| `Fontify stylesheet` | ☑ | ☑ | ☑ | 数字改用松绿，已校验六种背景上的对比度及生成的 CSS。 |
| `Fontify font-lock engine` | ☑ | ☑ | ☑ | 核对了 face 回退、模式钩子和缓冲区复用。 |
| `Fontify Shiki engine` | ☑ | ☑ | ☑ | 核对了请求超时与失败处理。分包可用性已在第 2 轮复核。 |
| `Fontify dispatcher` | ☑ | ☑ | ☑ | Customize 和运行时统一排除布尔值、关键字引擎名。已说明重复引擎和带行号时使用 `client` 的限制。 |
| `Markup texts` | ☑ | ☑ | ☑ | 核对了六种标记的前后缀、字面百分号及省略包装的行为。 |
| `Timestamp` | ☑ | ☑ | ☑ | 核对了显示格式与时区转换，穷举了带符号的四位时区偏移。 |
| `Link and Images` | ☑ | ☑ | ☑ | 图片按 HTTP(S) 路径或本地文件名判断。同步和异步导出统一文件与链接后缀，拒绝覆盖原稿。 |
| `Todo` | ☑ | ☑ | ☑ | 核对了状态、关键词类名前缀及格式化回调。 |
| `Priority` | ☑ | ☑ | ☑ | 确认回调收到的字母优先级为字符码，数字优先级为数值。 |
| `Tags` | ☑ | ☑ | ☑ | 核对了标签原文、类名处理和仅在正文显示标签的行为。 |
| `Headline` | ☑ | ☑ | ☑ | `HTML_CONTAINER` 属性和 `:html-container` 选项共用[容器规则](doc/element-spec.org#el-headline)。排除不能嵌套的 `form`、`header`、`footer`，需要 `summary` 的 `details` 和默认隐藏的 `dialog`。 |
| `<meta>` | ☑ | ☑ | ☑ | 已简化 `viewport`，新旧默认值导出一致。Customize 和导出器共用键名校验，支持元数据列表中的 `nil` 占位项。 |
| `Math` | ☑ | ☑ | ☑ | 已精简 MathJax 默认脚本。验证了数学头部回调的调用条件、参数和返回值。 |
| `<head>` | ☑ | ☑ | ☑ | 样式文件设置失败时保留原值和缓存。两个头部选项支持多行编辑，已说明回调返回 `nil` 的含义。 |
| `Navbar` | ☑ | ☑ | ☑ | 已统一 Lisp 变量和导出参数，核对了文档与子树覆盖、公式引用及空值回退。非法列表报错，禁用导航栏和仅导出正文时跳过准备。 |
| `CC badges` | ☑ | ☑ | ☑ | 验证了 17 个许可设置及徽章开关。已说明徽章回调返回 nil 时保留许可文字并省略图标。 |
| `Pre/Postamble` | ☑ | ☑ | ☑ | 验证了前后言、创建工具和标题开关的组合，关闭标题后仍保留回到顶部的目标。 |
| `Table of Contents` | ☑ | ☑ | ☑ | 自动目录标题与脚注节标题统一按纯文本转义，保留目录条目回调生成的 HTML。 |
| `Template` | ☑ | ☑ | ☑ | 默认 Logo 独立于正文图片开关。已验证可点击图片、缓存隔离及出错后的状态恢复，并说明回调可返回 nil。 |
| `Misc` | ☑ | ☑ | ☑ | 核对了 `org-w3ctr-indent` 的默认值和启用后对最终 HTML 的缩进。 |

</details>

<details>
<summary>第 2 轮 · Basic utilities</summary>

| 审阅单元 | 维护者 | AI | 整改完成 | 结论或提交 |
|---|:---:|:---:|:---:|---|
| `OINFO oclosure` | ☑ | ☑ | ☑ | 已核对编译开关、写回、嵌套导出、清理和统计。按 130 篇文章的实测结果调整缓存名单，新增 6 个高频键，移除 10 个低复用模板键。[INFO 契约 §5](doc/info-contract.md#5-contract-notes-hand-maintained) 已说明过滤器修改选项的时机和图片规则的写回方式。 |
| `String helpers` | ☑ | ☑ | ☑ | 已核对空白处理、匹配数据保护和字符串重复。`org-w3ctr--2str` 转换数字时局部绑定 `float-output-format` 为 nil，已验证编译后的字面量、运行时变量和 HTML 属性值保持相同精度。 |
| `HTML escaping` | ☑ | ☑ | ☑ | 已核对正文和属性的转义范围。用 HTML 和 XML 解析器对 4,694 组输入做往返验证，正文、单双引号属性和已有实体均能还原原文。 |
| `HTML attributes` | ☑ | ☑ | ☑ | 先校验原名再转小写。已核对两种语法的优先级、重复键、省略值和转义。保留 Org 的 `#+attr_html:` 解析行为，在 docstring 和 Element Spec 中用 `xml:lang` 说明含冒号或点号的属性名应使用 `#+attr__:`。 |
| `Files and source positions` | ☑ | ☑ | ☑ | 子树和缩窄导出使用导出缓冲区的绝对行号。文件读取失败时，统一报 `org-w3ctr-error` 并保留文件名和原始错误信息。 |
| `References` | ☑ | ☑ | ☑ | 注册时拒绝重复 ID，最终输出时统一检查片段歧义并清理 OINFO，覆盖整页和仅正文导出。目标名仅在 ID 注册成功后登记，ASCII 判断关闭大小写折叠。显式 ID 与自动 ID 撞名时保留现有注册顺序规则。具名 `#+RESULTS:` 使用独立的生成 ID，默认 MathJax 脚本不再占用 ID。 |
| `Element attributes` | ☑ | ☑ | ☑ | 已核对 13 种元素和场景下的属性输出与前后向链接。显式 ID 覆盖名称，省略 ID 后引用会报错，空的 `#+attr__:` 仍优先于 `#+attr_html:`。 |
| `Image recognition` | ☑ | ☑ | ☑ | 图片规则由 `org-w3ctr-options-filter` [统一校验](doc/design-notes.md#validation-and-user-filters)。正文和 Logo 支持可点击图片展开，文档标题、副标题和默认导航栏保留普通图片与链接描述。自定义协议保留 `figure`。可点击图片沿用导出缓冲区的语法表和链接转换函数，只接受完整解析的链接。 |
| `Image attributes` | ☑ | ☑ | ☑ | 已核对属性分配、顺序、默认值和 `src` 拒绝行为。后端同时生成图片和外层链接时拒绝 `usemap` 或 `controls`，保留自定义协议和 Org 失效链接处理。其他属性约束由作者负责。 |
| `Default CSS export.` | ☑ | ☑ | ☑ | 使用外部 CSS 时先校验绝对路径再查缓存，保留内联样式优先级。已在 `org-w3ctr-style-file` 中说明 `</style>` 的限制和 CSS 字符串转义写法。 |
| `JSON-RPC` | ☑ | ☑ | ☑ | 已验证缺包、关闭和重启。按包检查可用性，在同一存活连接上跨文档复用 Shiki 语言表和 MathJax 加载标记。控制台日志写入 stderr，MathJax 加载失败返回原始错误，后续 RPC 仍可用。关闭前发送 EOF，空闲退出后仍可查看上次连接的日志。 |

</details>

<details>
<summary>第 3 轮 · Greater elements</summary>

| 审阅单元 | 维护者 | AI | 整改完成 | 结论或提交 |
|---|:---:|:---:|:---:|---|
| `Center Block` | ☐ | ☐ | ☐ | |
| `Drawer` | ☐ | ☐ | ☐ | |
| `Dynamic Block` | ☐ | ☐ | ☐ | |
| `Footnote` | ☐ | ☐ | ☐ | |
| `Item` | ☐ | ☐ | ☐ | |
| `Plain List` | ☐ | ☐ | ☐ | |
| `Quote Block` | ☐ | ☐ | ☐ | |
| `Special Block` | ☐ | ☐ | ☐ | |
| `Table` | ☐ | ☐ | ☐ | |

</details>

<details>
<summary>第 4 轮 · Lesser elements · TOC requests 至 Paragraph</summary>

| 审阅单元 | 维护者 | AI | 整改完成 | 结论或提交 |
|---|:---:|:---:|:---:|---|
| `TOC requests` | ☐ | ☐ | ☐ | |
| `LaTeX rendering` | ☐ | ☐ | ☐ | |
| `TOC entry backend` | ☐ | ☐ | ☐ | |
| `TOC assembly` | ☐ | ☐ | ☐ | |
| `Export Block` | ☐ | ☐ | ☐ | |
| `Export Snippet` | ☐ | ☐ | ☐ | |
| `Fixed Width` | ☐ | ☐ | ☐ | |
| `Horizontal Rule` | ☐ | ☐ | ☐ | |
| `Keyword` | ☐ | ☐ | ☐ | |
| `Verse Block` | ☐ | ☐ | ☐ | |
| `LaTeX` | ☐ | ☐ | ☐ | |
| `Paragraph` | ☐ | ☐ | ☐ | |

</details>

<details>
<summary>第 5 轮 · Lesser elements · Fontify token IR 至 Source Block</summary>

| 审阅单元 | 维护者 | AI | 整改完成 | 结论或提交 |
|---|:---:|:---:|:---:|---|
| `Fontify token IR` | ☐ | ☐ | ☐ | |
| `Fontify report` | ☐ | ☐ | ☐ | |
| `Fontify stylesheet` | ☐ | ☐ | ☐ | |
| `Fontify font-lock engine` | ☐ | ☐ | ☐ | |
| `Fontify Shiki engine` | ☐ | ☐ | ☐ | |
| `Fontify dispatcher` | ☐ | ☐ | ☐ | |
| `Code references` | ☐ | ☐ | ☐ | |
| `Example Block` | ☐ | ☐ | ☐ | |
| `Source Block` | ☐ | ☐ | ☐ | |

</details>

<details>
<summary>第 6 轮 · Objects</summary>

| 审阅单元 | 维护者 | AI | 整改完成 | 结论或提交 |
|---|:---:|:---:|:---:|---|
| `Entity` | ☐ | ☐ | ☐ | |
| `Line Break` | ☐ | ☐ | ☐ | |
| `Target` | ☐ | ☐ | ☐ | |
| `Radio Target` | ☐ | ☐ | ☐ | |
| `Statistics Cookie` | ☐ | ☐ | ☐ | |
| `Subscript` | ☐ | ☐ | ☐ | |
| `Superscript` | ☐ | ☐ | ☐ | |
| `Markup texts` | ☐ | ☐ | ☐ | |
| `Plain Text` | ☐ | ☐ | ☐ | |
| `Timestamp` | ☐ | ☐ | ☐ | |
| `Link` | ☐ | ☐ | ☐ | |

</details>

<details>
<summary>第 7 轮 · Headline and Section、Template and Inner Template、End-user functions</summary>

| 审阅单元 | 维护者 | AI | 整改完成 | 结论或提交 |
|---|:---:|:---:|:---:|---|
| `Section` | ☐ | ☐ | ☐ | |
| `Todo` | ☐ | ☐ | ☐ | |
| `Priority` | ☐ | ☐ | ☐ | |
| `Tags` | ☐ | ☐ | ☐ | |
| `Headline` | ☐ | ☐ | ☐ | |
| `<meta> tags export.` | ☐ | ☐ | ☐ | |
| `Math config` | ☐ | ☐ | ☐ | |
| `Rest of <head>` | ☐ | ☐ | ☐ | |
| `Navbar` | ☐ | ☐ | ☐ | |
| `CC license badges` | ☐ | ☐ | ☐ | |
| `Preamble and Postamble` | ☐ | ☐ | ☐ | |
| `TOC entry formatting` | ☐ | ☐ | ☐ | |
| `Template` | ☐ | ☐ | ☐ | |
| `Filter Functions` | ☐ | ☐ | ☐ | |
| `End-user functions`（含文件尾） | ☐ | ☐ | ☐ | |

</details>

#### 测试代码审阅 `review` `test`

保留 [ox-w3ctr-tests.el](ox-w3ctr-tests.el) 单文件及其与源码对应的章节顺序。汇总逐节走查中的测试问题，集中检查共享辅助函数、导出不变量、组合测试和源码结构检查，结合 [elisp-test-quality](.agents/skills/elisp-test-quality/SKILL.md) 的检查结果逐项复核。

- [ ] **用例与覆盖范围**。找出重复用例、契约已变的历史测试和遗漏的边界。合并或删除前，说明原用例防止哪种回归、剩余测试如何覆盖它。
- [ ] **断言与辅助函数**。检查预期值是否照抄实现、断言是否依赖无关的内部细节、辅助函数是否掩盖失败。对可疑用例，在临时副本中引入最小缺陷，确认测试能捕获它。
- [ ] **测试隔离**。打乱执行顺序，排查对全局状态和本机环境的隐式依赖，检查测试结束后是否残留缓冲区、进程或 advice。

#### 终版回归 `test` `html`

- [ ] **运行本地检查**。执行 [静态检查](tools/README.md#static-checks)、源码与编译版 ERT、Element Spec 自举、[工具测试](tools/README.md#tool-tests)，以及 `jstools` 的 `npm test`。记录非预期失败、跳过项和环境警告。
- [ ] **复核真实文稿**。按[语料库回归指南](.agents/skills/ox-w3ctr-verify/references/harness.md) 比较两轮导出的归一化哈希，在原始 HTML 上检查重复 ID、悬空引用和非法嵌套。另跑[同进程蜕变测试](tools/verify/verify-metamorphic.el)，保留原始 ID 逐字节比较。逐项解释差异。
- [ ] **复核浏览器排版**。用含公式引用和方程标签的标题、短标题及图表或代码清单，检查客户端 MathJax 排版后的 DOM。核对目录链接、方程目标和正文跳转，并验证 `ALT_TITLE` 与短 caption 示例。

## Tier 2：文档

独立的用户向文档；无 API 风险。

### 特殊块自定义元素：组件编写手册 `doc` `blocks`

编写针对 Org 始终生成块级 `<p>` light content 的正确组件模式手册：如何为行内组件设置 `:host` 样式并重置 `::slotted(p)`、为块级组件用流式容器包裹 `<slot>`、用 `#+attr_html: :slot NAME` 路由具名插槽，以及如何权衡 `:src` 与 `:script`。说明如何通过 CSS 自定义属性（`--w3c-*`）接入主题，并指出高频复用组件应优先采用 Light DOM + `:css`/`:style`、DSD `:template` 内的 `<link rel="stylesheet">`，或搭配共享 `adoptedStyleSheets` 的 `:src`，以避免每个实例重复输出大段内联 `<style>`。

### 作者侧写作规范与最小模板 `doc`

面向人类作者与 AI 作者的写作速查与最小可用 W3C TR 文档模板：汇总“显式优于隐式”下的常规写法（`CUSTOM_ID`、`#+NAME:`、属性语法、链接与数学公式）、常见 `org-w3ctr-error` 自查指南，以及与 `ox-html` 的刻意差异速查，降低写出合规文档的成本。

可参考 [Djot 语法规范](https://djot.net/) 的元素分类和属性设计，审视 Org 的元素边界与未来的 `inline-special-block` 扩展。

## Tier 3：可选打磨（按需）

低优先级、偏主观或延后的事项——仅在出现真实需求时推进。

### 服务端 MathJax 导出选项 `options` `math`

按需评估是否允许用户自定义服务端 MathJax（`svg-by-mathjax` / `mathml-by-mathjax`）的渲染参数；待 Tier 1、Tier 2 全部完成后再视真实需求决定，不提前引入推测性选项。

决策背景与约束：

- **延后原因**：多数用户直接使用客户端 `mathjax`（已通过 `org-w3ctr-mathjax-config` 与 `org-w3ctr-math-head-function` 拥有完整控制权），而服务端模式的自定义宏（`\newcommand`、`\DeclareMathOperator`）与按需扩展包（`\require{...}`）已由 `#+HTML_LATEX:` 覆盖。
- **禁止透传任意 MathJax 原始配置**：`jstools/lib/math.js` 依赖 `ui/safe`（安全过滤）、`[-] noundefined`（未定义宏直接报错）和局部 `<defs>`（供 `org-w3ctr--hoist-svg-defs` 去重），且 `MathJax.init` 为进程级单例（`loader`、`output.font` 等初始化期选项无法按次导出廉价切换）；任意透传既会破坏上述不变量，也会把公共 API 绑死在 MathJax 4 的内部配置结构上。
- **表现层归 CSS**：边距、对齐、配色、暗色模式、横向滚动等纯样式需求通过 CSS 或 `org-w3ctr-math-head-function` 解决，不做成 RPC 选项。
- **若后续开放的形态**：仅放行少量每文档廉价切换且不破坏不变量的语义白名单（例如方程编号 `tags` / `tagSide`、中英文混排常用的 `mtextInheritFont`、字号对齐用的 `scale`），优先收敛为单个结构化 plist 选项并对未知键或非法值显式报 `org-w3ctr-error`，避免 `:options-alist` 膨胀。

## Tier 4：长期性能与架构

跨模块性能工作、全局清理与长期架构探索。

### 性能优化路线 `perf` `fontify`

按实测 ROI 排序。2026-10 在 57 篇文档语料库上测得的耗时占比（时间而非内存分配）：`find-file` + `org-mode` 初始化 ~78%、`org-export--annotate-info` 关键字/宏预处理 ~10%、解析树构建 ~4%、后端转码遍历 + transcoder + 语法高亮 ~12%（`ox-w3ctr` 目前已快于 `ox-html`）。

1. **导出入口快路径**：原始读取路径（`insert-file-contents` + `buffer-file-name` + `default-directory` + `org-export-as`，跳过 `org-mode`）在 57 篇文档上输出按字节完全一致（`norm`），且快 4.4 倍（9.3s → 2.1s）。可应用到批处理/语料库入口（`yynt` 的 `yynt--do-export` 已采用此法）；单文档收益约 0.1s。
2. **Fontify `font-lock` face-slug 记忆化**：源自 0.2.18 审阅（不紧急）；若后续 profiling 指向 font-lock 引擎，可按次导出缓存 `org-w3ctr--font-lock-face-slug`（state 中已有 `(cache . face-table)` 模式可复用）。
3. **后端微优化**：仅当 profiling 表明瓶颈转移至上述 ~12% 的后端占比时再重新考虑。

### 评估多页发布时的共享 SVG 字形文件 `perf` `math`

针对使用相同 MathJax 字体与配置的典型重公式报告，对比 gzip 压缩后的传输体积。分别测量首次访问与缓存命中后的后续页面（同时计入 HTML 与 SVG）。若节省幅度足以支撑新增发布选项，则保持公式本体与逐行 `align` 锚点内联，并将字形 `<use>` 引用指向同源共享文件 `glyphs.svg`；同时保持自包含单文件 HTML 作为默认行为。

### 自研导出框架：流式渲染器 / Pull Parser `arch`

长期探索：参考 Pull Parser 架构（如 `jotdown` / `pulldown-cmark` 的“轻量预扫描收集定义与 ID 索引 + 拉式事件流 + 脚注/`<defs>` 延迟吐出”模式），用基于部分解析器的流式渲染器替代 `org-export-data` 的自底向上字符串拼接与 `org-element` 完整解析。这意味着放弃 Org 导出契约——filters、`:exported-data` 记忆化、返回字符串的 transcoder、可重入调用点——而理论收益上限受限于上述 ~12% 后端 + ~4% 解析树耗时。

# 待办小项（Tasks）

- [ ] **Org 解析缓冲区残留链接转换函数**。只加载 Org，在两个新建的 Org 缓冲区依次调用 `org-element-parse-secondary-string` 解析 `[[file:a.png]]`。第一个缓冲区用 `setq-local` 将 `org-link-translation-function` 设为给路径追加后缀的函数，第二个使用默认 nil，仍会追加后缀。第 7 轮复查 Logo 和导航栏的跨文档影响，考虑向 Org 上游报告。
- [ ] **Windows 异步导出到缓冲区**。在本机的默认进程编码下，Org 异步子进程传回的中文会乱码，`14f5102` 也能复现。同步导出和异步写文件正常。在专用的 `org-export-async-init-file` 中设置 `(setq coding-system-for-write 'utf-8-unix)` 已验证可用。第 7 轮复查进程通信编码。
