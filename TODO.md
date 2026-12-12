# 路线图（Roadmap）

按面向 0.4 稳定化的紧急程度排序，从冻结前的边界收敛与跨切面验证，依次到文档、可选打磨以及长期架构探索；各条目附带主题标签以便筛选。零散缺陷与局部打磨统一收在文末“待办小项（Tasks）”。

## Tier 1：0.4 稳定化（边界收敛与跨切面验证）

0.4 冻结前的核心工作，分两阶段推进：**当前重点是 1A（锁定边界与契约）**，随后进入 1B（跨切面不变量与终版回归）。

### 1A：锁定边界与契约（当前重点）

#### 选项兼容性对照表与校验边界收敛 `options`

`:options-alist` 的顺序、`:type` 与 `:safe` 谓词已整理完毕并由测试锁定。[选项兼容性对照表](doc/option-compatibility.md)已覆盖两个后端的声明、迁移方式及当前校验行为，附[生成与防漂移检查脚本](doc/gen-option-compatibility.el)。

**首轮七处校验缺口已修复**。三个文档布尔开关在导出开始时检查，两个函数选项、行内标记的包裹字符串对和图片规则在使用时检查。见[校验行为及示例](doc/option-compatibility.md#validation-findings)。

**函数型选项的配置契约已统一**。声明为 `:type 'function` 的选项由 Org 将配置值写入 INFO，在使用时拒绝缺失值或 `nil`。四个可禁用的钩子以及回调返回值的约定保持不变，见[函数选项说明](doc/option-compatibility.md#function-options)。

**默认前言已遵守 `date:` 和 `creator:`**。两个开关分别控制发布日期和创建工具行，详见[前言元数据](doc/option-compatibility.md#preamble-metadata)。

**行内标记已改用字符串对**。`org-w3ctr-text-markup-alist` 与脚注包装器统一使用 `(PREFIX . SUFFIX)`，见[迁移示例](doc/option-compatibility.md#inline-markup)。下一步复核文档选项入口。校验边界如下：

- **由本包校验**（不合法时显式报 `org-w3ctr-error`）：面向文档的输入（`#+KEYWORD:`、`#+OPTIONS:`、`#+ATTR__:`、`#+NAME:`、`CUSTOM_ID` 等）、拼写错误会静默落入错误分支的枚举/范围开关，以及结构化选项（alist、plist、vector、cons 对）。
- **由调用方负责**（不做样板式 `stringp` 检查）：纯 Elisp 布尔开关，以及透传的原始 HTML / 纯字符串选项（如 `org-w3ctr-footnote-separator`、`org-w3ctr-footnote-section-title`、`org-w3ctr-toc-title`、`org-w3ctr-extension`）。

已记入对照表的刻意差异：

- `org-w3ctr-footnote-wrapper` 接受原始 HTML 字符串组成的 `(PREFIX . SUFFIX)` cons 对，而非 `ox-html` 的 `format` 字符串（`org-html-footnote-format`）；`org-w3ctr-footnote-section-title` 是用于 `<section id="references">` 的纯标题字符串，而非 `ox-html` 的 `org-html-footnotes-section` 模板。
- `org-w3ctr--link-path` 刻意省略了 `:html-link-use-abs-url`（以及文件链接上的 `:html-link-home`）。
- 传统 home/up 导航栏输出本包自己的 `<nav id="navbar">` 标记，刻意不用 `ox-html` 的 `<div id="org-div-home-and-up">`。
- `:html-home/up-format` 保留与 `ox-html` 关键字的兼容（`HTML_HOME/UP_FORMAT`、`newline`）；`org-w3ctr-home/up-format` 是裸 `format` 字符串，是改为 `*-function` 的自然候选。
- `org-w3ctr-preamble` 和 `org-w3ctr-postamble` 接受“以导出选项 plist 为参数的函数”或 `nil`。将旧字符串模板迁移为返回目标 HTML 的函数。
- 特殊块（special block）：存在用户属性时，`org-w3ctr--special-block-builtin` 直接替换类型 class，而非像 `ox-html` 那样拼接（`class="user TYPE"`）——刻意设计（显式优于隐式）。
- 示例块与代码块遵循最大灵活性原则：`#+attr__:` / `#+attr_html:` 会替换整个属性列表，因此省略 `example` 也会同时去掉 W3C 外框及其 `"Example N"` 计数器；写 `[example foo]` 可同时保留两者。带标题（caption）的代码块仅在作者未提供属性时自动附带 `class="example"`（该 class 用于定位 self-link 并承载标题框）。

#### `:html-latex-preamble` 命名与客户端 MathJax 复用 `options` `math`

`:html-latex-preamble` 目前仅用于服务端 MathJax 渲染（`svg-by-mathjax` / `mathml-by-mathjax`），且绑定的文档关键字是 `#+LATEX:`（与 `ox-latex` 正文原始指令同名，存在多后端导出冲突风险）。后续一并评估两件事：

- **客户端复用**：考察客户端 MathJax（`mathjax` 模式）是否也应消费这份 preamble（例如在页面中注入或接入 MathJax 配置），使客户端与服务端在自定义宏与 `\require{...}` 上行为一致。
- **关键字命名**：评估是否将 `#+LATEX:` 改为更明确的 `#+HTML_LATEX_PREAMBLE:` 或 `#+LATEX_HEADER:` 等，避免与 `ox-latex` 语义混淆。

#### 依赖分析与内部单向分层 `arch`

**已完成外部依赖清点**。见[外部依赖清单与隔离测试](doc/external-dependencies.md)和[生成及防漂移检查脚本](doc/gen-external-dependencies.el)。隔离测试确认，在未加载 `ox-html` 和 `ox-latex` 时，除显式对照 HTML5 元素表的测试外，其余测试仍可通过。

**已完成小节分层**。保留 `;;;` 大章的 Org 语法分类和转码器顺序，按大章名与 `;;;;` 小节名识别依赖单元。[小节依赖检查](.agents/skills/ox-w3ctr-lint/scripts/section-deps.el)已纳入 lint，检查跨小节的函数和变量引用是否成环。允许大章之间双向引用及小节内递归。

#### 外部函数兼容性审计 `compat`

在依赖/调用图梳理确定外部接口面后，对照声明的版本要求（目前为 `Package-Requires: ((emacs "32.0.50"))`，并评估是否需要回退兼容 Emacs 31 及对应内置 Org），审计 `ox-w3ctr.el` 使用的全部非 `org-w3ctr-*` 函数、宏、变量与 `declare` 形式：

- 标出依赖较新 Emacs 或 Org 版本的符号、参数与 `declare` 属性（决定是保留版本要求、避开它们，还是显式声明 `org` 最低版本）。
- 列出私有的外部符号（如 `org-export--*`、`org-element--*`）与已废弃符号，为未文档化契约（如加载期 `plist-put` 探针）补充文档或防护。
- 核查 `require` 完整性，确保没有任何外部调用依赖偶然的 autoload 或传递性 require。

### 1B：跨切面不变量与终版回归

#### Element Spec 规范化（`doc/element-spec.org`） `spec` `doc` `test`

按 `org-export-define-backend` 的 4 组顺序（greater elements / lesser elements / objects / headline & template）用 Org 编写面向所有 transcoder 的精炼规范文档 `doc/element-spec.org`，并用 `ox-w3ctr` 自身导出作为自举集成测试：

- **只写规范性契约（Normative）**：每个元素采用统一精炼模板（输入与属性、受控选项、输出结构与内容模型、必须报 `org-w3ctr-error` 的错误契约、与 `ox-html` 的刻意差异），不锁死无关实现细节。
- **Spec ↔ Test 闭环**：借填表过程暴露边界模糊点与未覆盖分支，反向驱动下方组合扫描、负面契约与 HTML 嵌套审计补齐测试。
- **外部参照系**：起草规范与作者文档时，可参考 Djot 官方语法规范（https://djot.net/）的清晰分类与正交属性视角，对照审视 Org 元素边界及未来的 `inline-special-block` 扩展点。

#### 方程目标 ID 与全局 ID 注册体系 `review` `math`

服务端 MathJax 生成的方程目标（`mjx-eqn:*`）目前绕过了 `org-w3ctr--register-id`，因此带有 `:CUSTOM_ID: mjx-eqn:foo` 的标题或块会与 `\label{foo}` 静默冲突。需决定生成的数学目标 ID 如何纳入导出级全局唯一 ID 注册表（例如注册非 `index-only` 目标，或保留 `mjx-eqn:` 命名空间）。

#### 嵌套导出场景与副作用梳理 `review`

明确哪些 handler、filter 或其他调用方会在一次导出尚未结束时启动第二次导出。追踪外层导出恢复时可能受影响的各个部分，包括单次导出状态（per-export state）与 OINFO 缓存项。

#### 系统性 HTML 嵌套审计（尤其是目录 TOC） `review` `html`

系统性审计各类导出结构中的非法 HTML 嵌套，重点关注包裹在 `<a>` 或短语内容（phrasing content）内部的上下文，并结合独立 HTML5 解析器检查整页结构不变量（非法嵌套、重复 `id`、悬空站内 `#href` 锚点）：

- **目录与图表/代码列表**：审计从 `org-w3ctr--toc-entry-backend` 可达的全部对象与 transcoder（链接、脚注、target、radio target、定界/裸数学公式中的 MathML `href` 与 SVG `<a>`、原始 HTML/导出片段、行内 Lisp/sexp、行内代码块），检查嵌套交互元素、重复 ID 以及块级元素嵌套在行内元素中的问题。
- **Org 链接描述与短语容器**：审计 `<a>` 内的嵌套交互内容（包括链接描述中的公式引用、可点击图片、链接内脚注），以及 `<p>` / `<span>` / 标题内部的块级 HTML。

#### 文档与代码防漂移检查 `review` `doc`

利用“AI 是维护者”的优势，为关键用户文档与选项对照表补充轻量交叉检查脚本（核对选项名、默认值、`#+KEYWORD:` / `#+OPTIONS:` 清单是否与源码一致），避免代码演进后文档静默过时。

#### 测试体系升级：独立裁判、组合扫描与蜕变测试 `test`

将测试套从单函数回归提升到体系级不变量防护（不依赖实现自身的字符串模板假设）：

- **独立 HTML5 裁判（Oracle）**：在综合用例与语料库导出产物上运行独立 HTML5 解析器（`libxml` / `html5lib`），统一断言 `id` 全局唯一（含 `mjx-eqn:*`）、所有站内 `#href` 锚点可达、以及无非法元素嵌套。
- **蜕变测试（Metamorphic）**：验证同进程连续导出的按字节幂等性（抓全局状态/缓存泄漏）、导出钩子重入时的外层状态隔离，以及等价路径（如 OINFO 开/关、批处理快路径与常规路径）按字节一致。
- **确定性组合扫描与负面契约（Pairwise / 判定表）**：对高交互模块（`headline` × `toc` × `footnote` × `:headline-levels`、`src-block` × `caption` × `line-numbers` × `coderef` × `self-link` × `attr_html`、`link` × `math` × `target`）做紧凑的确定性组合扫描；并锁死负面契约——非法显式输入必须稳定抛出带上下文的 `org-w3ctr-error`，而非底层类型错误或静默降级。

#### 终版全库通读与语料库回归验证 `review`

0.4 发布前的最终全库通读，以代码美感、功能验证与消除冗余抽象为导向：

- 通读 `ox-w3ctr.el` 全文，重点审视 `0.3.0` 之后的新增内容（尤其是 `2d6b548..5a693a2`：确定性引用 ID、全局唯一 HTML ID 强制校验、CSS 行号，以及 `org-w3ctr-special-block-alist`），关注清晰度、边界情况与过度抽象。
- 对真实文稿重新运行语料库回归（`ox-w3ctr-verify`），端到端验证严格 `NAME` 校验、重复 ID 拦截及其他 `0.3.0` 之后的改动是否符合预期。

## Tier 2：文档

独立的用户向文档；无 API 风险。

### 特殊块自定义元素：组件编写手册 `doc` `blocks`

编写针对 Org 始终生成块级 `<p>` light content 的正确组件模式手册：如何为行内组件设置 `:host` 样式并重置 `::slotted(p)`、为块级组件用流式容器包裹 `<slot>`、用 `#+attr_html: :slot NAME` 路由具名插槽，以及如何权衡 `:src` 与 `:script`。说明如何通过 CSS 自定义属性（`--w3c-*`）接入主题，并指出高频复用组件应优先采用 Light DOM + `:css`/`:style`、DSD `:template` 内的 `<link rel="stylesheet">`，或搭配共享 `adoptedStyleSheets` 的 `:src`，以避免每个实例重复输出大段内联 `<style>`。

### 作者侧写作规范与最小模板 `doc`

面向人类作者与 AI 作者的写作速查与最小可用 W3C TR 文档模板：汇总“显式优于隐式”下的常规写法（`CUSTOM_ID`、`#+NAME:`、属性语法、链接与数学公式）、常见 `org-w3ctr-error` 自查指南，以及与 `ox-html` 的刻意差异速查，降低写出合规文档的成本。

## Tier 3：可选打磨（按需）

低优先级、偏主观或延后的事项——仅在出现真实需求时推进。

### Fontify 配色色相区分度 `fontify` `css`

在 `org-w3ctr-fontify-palette` 中，`m`（常量）、`v`（变量）、`o` 与 `n`（数字）目前共用完全相同的蓝色（浅色 `#0550ae` / 深色 `#79c0ff`），而 `s`（字符串）也是蓝色系。这套配色刻意保持克制，且在全部六种代码背景上均满足 WCAG AA 4.5:1 对比度，因此优先级较低；若密集表达式中数字字面量与变量过于难以区分，可将 `n`（或 `s`）微调为仍能通过 `org-w3ctr--fontify-stylesheet-shipped` 检查的独立色相，然后通过 `org-w3ctr-fontify-update-stylesheet` 重新生成样式表。

### 服务端 MathJax 导出选项 `options` `math`

按需评估是否允许用户自定义服务端 MathJax（`svg-by-mathjax` / `mathml-by-mathjax`）的渲染参数；待 Tier 1、Tier 2 全部完成后再视真实需求决定，不提前引入推测性选项。

决策背景与约束：

- **延后原因**：多数用户直接使用客户端 `mathjax`（已通过 `org-w3ctr-mathjax-config` 与 `org-w3ctr-math-head-function` 拥有完整控制权），而服务端模式的自定义宏（`\newcommand`、`\DeclareMathOperator`）与按需扩展包（`\require{...}`）已由 `#+LATEX:` 覆盖。
- **禁止透传任意 MathJax 原始配置**：`jstools/lib/math.js` 依赖 `ui/safe`（安全过滤）、`[-] noundefined`（未定义宏直接报错）和局部 `<defs>`（供 `org-w3ctr--hoist-svg-defs` 去重），且 `MathJax.init` 为进程级单例（`loader`、`output.font` 等初始化期选项无法按次导出廉价切换）；任意透传既会破坏上述不变量，也会把公共 API 绑死在 MathJax 4 的内部配置结构上。
- **表现层归 CSS**：边距、对齐、配色、暗色模式、横向滚动等纯样式需求通过 CSS 或 `org-w3ctr-math-head-function` 解决，不做成 RPC 选项。
- **若后续开放的形态**：仅放行少量每文档廉价切换且不破坏不变量的语义白名单（例如方程编号 `tags` / `tagSide`、中英文混排常用的 `mtextInheritFont`、字号对齐用的 `scale`），优先收敛为单个结构化 plist 选项并对未知键或非法值显式报 `org-w3ctr-error`，避免 `:options-alist` 膨胀。

## Tier 4：长期性能与架构

跨模块性能工作、全局清理与长期架构探索。

### 性能优化路线 `perf` `fontify`

按实测 ROI 排序。2026-10 在 57 篇文档语料库上测得的耗时占比（时间而非内存分配）：`find-file` + `org-mode` 初始化 ~78%、`org-export--annotate-info` 关键字/宏预处理 ~10%、解析树构建 ~4%、后端转码遍历 + transcoder + 语法高亮 ~12%（`ox-w3ctr` 目前已快于 `ox-html`）。

1. **导出入口快路径**：原始读取路径（`insert-file-contents` + `buffer-file-name` + `default-directory` + `org-export-as`，跳过 `org-mode`）在 57 篇文档上输出按字节完全一致（`norm`），且快 4.4 倍（9.3s → 2.1s）。可应用到批处理/语料库入口（`yynt` 的 `yynt--do-export` 已采用此法）；单文档收益约 0.1s。
2. **Fontify `font-lock` face-slug 记忆化**：源自 0.2.18 审阅（不紧急）；若后续 profiling 指向 font-lock 引擎，可按次导出缓存 `org-w3ctr--font-lock-face-slug`（state 中已有 `(cache . shiki-languages)` 模式可复用）。
3. **后端微优化**：仅当 profiling 表明瓶颈转移至上述 ~12% 的后端占比时再重新考虑。

### 评估多页发布时的共享 SVG 字形文件 `perf` `math`

针对使用相同 MathJax 字体与配置的典型重公式报告，对比 gzip 压缩后的传输体积。分别测量首次访问与缓存命中后的后续页面（同时计入 HTML 与 SVG）。若节省幅度足以支撑新增发布选项，则保持公式本体与逐行 `align` 锚点内联，并将字形 `<use>` 引用指向同源共享文件 `glyphs.svg`；同时保持自包含单文件 HTML 作为默认行为。

### 自研导出框架：流式渲染器 / Pull Parser `arch`

长期探索：参考 Pull Parser 架构（如 `jotdown` / `pulldown-cmark` 的“轻量预扫描收集定义与 ID 索引 + 拉式事件流 + 脚注/`<defs>` 延迟吐出”模式），用基于部分解析器的流式渲染器替代 `org-export-data` 的自底向上字符串拼接与 `org-element` 完整解析。这意味着放弃 Org 导出契约——filters、`:exported-data` 记忆化、返回字符串的 transcoder、可重入调用点——而理论收益上限受限于上述 ~12% 后端 + ~4% 解析树耗时。

# 待办小项（Tasks）

- **CSS 行号槽宽度**：若第 99 行与第 100 行之间的宽度跳动显得突兀，可考虑将 CSS 行号槽的 `min-width` 增大到 `3ch`。
- **`jstools` 分包可用性检查**（`js`）：`org-w3ctr--jstools-available-p` 目前在共享 helper 进程已启动后会直接返回 `t`，跳过 `node_modules/<package>` 存在性检查；若缺少 `shiki` 而 MathJax 已先拉起 helper，则 `org-w3ctr--shiki-available-p` 会误报可用直至首次 RPC 才失败。需决定是始终校验 `node_modules/<package>`，还是向 helper 查询已安装能力。
- **低级标题邻接脚注节时的列表开合**（`html`）：`org-w3ctr--build-low-level-headline` 使用 `org-export-first-sibling-p` / `org-export-last-sibling-p` 判断 `<ol>`/`<ul>` 开合；当开启 `:html-honor-ox-headline-levels` 且 `:headline-levels` 为 `0` 时，若同级存在 `:footnote-section-p` 标题（被跳过），邻接低级标题仍将其视为可见兄弟，导致列表少开或未闭合。
- **`;;; Objects` 之后代码的格式与 docstring 复查**（`doc`）：0.4 冻结前集中过一遍 `;;; Headline and Section`、`;;; Template and Inner Template`、`;;; End-user functions` 的排版格式、节头注释以及各函数/选项的 docstring 规范度（对照 `elisp-docstring` 要求）。
