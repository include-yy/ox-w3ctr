# 路线图（Roadmap）

当前重点是 **Tier 1B 的同进程蜕变测试**。先验证 A → B → A，再做组合扫描、用户文档防漂移检查和 0.4 终版回归。零散问题见文末的待办小项。

## Tier 1：0.4 稳定化

### 1A：锁定边界与契约

| 参考资料 | 生成与防漂移检查 |
|---|---|
| [选项兼容性对照表](doc/option-compatibility.md) | [gen-option-compatibility.el](doc/gen-option-compatibility.el) |
| [外部依赖清单](doc/external-dependencies.md) | [gen-external-dependencies.el](doc/gen-external-dependencies.el) |
| [INFO 读写契约](doc/info-contract.md) | [gen-info-contract.el](doc/gen-info-contract.el) |

### 1B：跨切面不变量与终版回归

[Element Spec](doc/element-spec.org) · [自举检查](doc/check-element-spec.el) · [独立 HTML 结构检查](doc/w3ctr-html-check.el) · [检查器测试](doc/w3ctr-html-check-tests.el) · [语料库回归指南](.agents/skills/ox-w3ctr-verify/references/harness.md)

#### 1. 同进程蜕变测试 `test`

将嵌套导出审计中可重复的场景纳入 [ERT](ox-w3ctr-tests.el)。固定输入和导出环境，关闭导出时间戳，直接比较两次 A 的输出字节。保留原始 ID 和链接，避免归一化掩盖状态泄漏。

- 先测 **A → A**，再测 **A → B → A**。让 B 使用不同的时区、高亮引擎和数学宏，同时复用 A 的标题 ID、代码引用和方程标签。
- 覆盖 **B 正常结束和中途报错** 两种情况。再从 A 的过滤器或格式化函数启动 B，捕获预期错误后继续 A。对照没有嵌套的基线，检查外层 INFO、引用注册表和 OINFO 写回值。
- **交替导出整页和正文**，分别与整页和 `body-only` 基线比较。另选等价输入，对比常规导出与批处理快路径。改动 OINFO 时再比较缓存开启与关闭的构建。

#### 2. 确定性组合扫描与错误契约 `test` `html`

用小规模穷举或成对组合覆盖以下交互。成功用例交给独立 HTML 检查器并断言关键输出。对后端负责拒绝的非法输入，断言 `org-w3ctr-error`、出错值和可取得的源行号。

| 组合 | 重点核对 |
|---|---|
| 标题 × 目录 × 脚注 × `:headline-levels` | 列表开合、可见标题与目录目标、脚注引用 |
| 源码块 × caption × 行号 × coderef × self-link × `ATTR__` / `ATTR_HTML` | ID 的生成与抑制、引用落点、行号和自链接 |
| 链接 × 数学公式 × target | 嵌套交互元素、方程 ID 唯一性、片段引用可达性 |

#### 3. 用户文档与代码防漂移检查 `review` `doc`

复用 1A 的选项清单，核对 [README](README.md)、[高亮指南](doc/fontify.org)、[Lisp 导出指南](doc/lisp-export.org) 和 Element Spec 中提到的选项名、默认值、`#+KEYWORD:` 与 `#+OPTIONS:`。用故意改错的示例确认检查能发现差异。

#### 4. 发布前通读与语料库回归 `review`

- 通读 `ox-w3ctr.el`，重点复查 0.3.0 以来的确定性引用、严格 `NAME` 校验、全局 ID 注册、CSS 行号和特殊块注册表（`2d6b548..5a693a2`），以及后续的选项校验和 HTML 嵌套边界。检查边界条件与冗余抽象。
- 处理本地语料中的**已知嵌套错误**。2022-10-19 的《在 emacs 里写 JS —— 对 JS 的简单介绍》第 35 行用 `@@html:` 插入 `<div>`，导出后嵌在 `<p>` 内。临时副本改用 `#+HTML:` 已通过单篇检查。原稿尚待处理，整库检查仍会返回非零退出码。
- 按回归指南重跑源码和编译版 ERT、Element Spec 自举、检查器测试与真实文稿导出。核对两轮归一化哈希，并在原始 HTML 上检查重复 ID、悬空引用和非法嵌套。客户端 MathJax 排版后的 DOM 需另行验证。

## Tier 2：文档

独立的用户向文档；无 API 风险。

### 特殊块自定义元素：组件编写手册 `doc` `blocks`

编写针对 Org 始终生成块级 `<p>` light content 的正确组件模式手册：如何为行内组件设置 `:host` 样式并重置 `::slotted(p)`、为块级组件用流式容器包裹 `<slot>`、用 `#+attr_html: :slot NAME` 路由具名插槽，以及如何权衡 `:src` 与 `:script`。说明如何通过 CSS 自定义属性（`--w3c-*`）接入主题，并指出高频复用组件应优先采用 Light DOM + `:css`/`:style`、DSD `:template` 内的 `<link rel="stylesheet">`，或搭配共享 `adoptedStyleSheets` 的 `:src`，以避免每个实例重复输出大段内联 `<style>`。

### 作者侧写作规范与最小模板 `doc`

面向人类作者与 AI 作者的写作速查与最小可用 W3C TR 文档模板：汇总“显式优于隐式”下的常规写法（`CUSTOM_ID`、`#+NAME:`、属性语法、链接与数学公式）、常见 `org-w3ctr-error` 自查指南，以及与 `ox-html` 的刻意差异速查，降低写出合规文档的成本。

可参考 [Djot 语法规范](https://djot.net/) 的元素分类和属性设计，审视 Org 的元素边界与未来的 `inline-special-block` 扩展。

## Tier 3：可选打磨（按需）

低优先级、偏主观或延后的事项——仅在出现真实需求时推进。

### Fontify 配色色相区分度 `fontify` `css`

在 `org-w3ctr-fontify-palette` 中，`m`（常量）、`v`（变量）、`o` 与 `n`（数字）目前共用完全相同的蓝色（浅色 `#0550ae` / 深色 `#79c0ff`），而 `s`（字符串）也是蓝色系。这套配色刻意保持克制，且在全部六种代码背景上均满足 WCAG AA 4.5:1 对比度，因此优先级较低；若密集表达式中数字字面量与变量过于难以区分，可将 `n`（或 `s`）微调为仍能通过 `org-w3ctr--fontify-stylesheet-shipped` 检查的独立色相，然后通过 `org-w3ctr-fontify-update-stylesheet` 重新生成样式表。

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
2. **Fontify `font-lock` face-slug 记忆化**：源自 0.2.18 审阅（不紧急）；若后续 profiling 指向 font-lock 引擎，可按次导出缓存 `org-w3ctr--font-lock-face-slug`（state 中已有 `(cache . shiki-languages)` 模式可复用）。
3. **后端微优化**：仅当 profiling 表明瓶颈转移至上述 ~12% 的后端占比时再重新考虑。

### 评估多页发布时的共享 SVG 字形文件 `perf` `math`

针对使用相同 MathJax 字体与配置的典型重公式报告，对比 gzip 压缩后的传输体积。分别测量首次访问与缓存命中后的后续页面（同时计入 HTML 与 SVG）。若节省幅度足以支撑新增发布选项，则保持公式本体与逐行 `align` 锚点内联，并将字形 `<use>` 引用指向同源共享文件 `glyphs.svg`；同时保持自包含单文件 HTML 作为默认行为。

### 自研导出框架：流式渲染器 / Pull Parser `arch`

长期探索：参考 Pull Parser 架构（如 `jotdown` / `pulldown-cmark` 的“轻量预扫描收集定义与 ID 索引 + 拉式事件流 + 脚注/`<defs>` 延迟吐出”模式），用基于部分解析器的流式渲染器替代 `org-export-data` 的自底向上字符串拼接与 `org-element` 完整解析。这意味着放弃 Org 导出契约——filters、`:exported-data` 记忆化、返回字符串的 transcoder、可重入调用点——而理论收益上限受限于上述 ~12% 后端 + ~4% 解析树耗时。

# 待办小项（Tasks）

- **CSS 行号槽宽度**：若第 99 行与第 100 行之间的宽度跳动显得突兀，可考虑将 CSS 行号槽的 `min-width` 增大到 `3ch`。
- **`jstools` 分包可用性检查**（`js`）：`org-w3ctr--jstools-available-p` 目前在共享 helper 进程已启动后会直接返回 `t`，跳过 `node_modules/<package>` 存在性检查；若缺少 `shiki` 而 MathJax 已先拉起 helper，则 `org-w3ctr--shiki-available-p` 会误报可用直至首次 RPC 才失败。需决定是始终校验 `node_modules/<package>`，还是向 helper 查询已安装能力。
- **`;;; Objects` 之后代码的格式与 docstring 复查**（`doc`）：0.4 冻结前集中过一遍 `;;; Headline and Section`、`;;; Template and Inner Template`、`;;; End-user functions` 的排版格式、节头注释以及各函数/选项的 docstring 规范度（对照 `elisp-docstring` 要求）。
