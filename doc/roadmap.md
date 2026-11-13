# Roadmap: 重构与开发规划

Last Updated: 2026-11-05

适用范围: `src/` 新架构。根目录旧链路在 Phase 0 中删除。

结论标注: **已验证** = 本机实测 / **推断** = 有间接证据 / **未知**。

## 0. 当前状态（2026-11-05 实测）

| 项目 | 数值 | 来源 |
|---|---|---|
| `src/` 非测试代码 | 84 个 .rkt，16 805 行 | `wc -l` |
| `src/` 测试代码 | 14 个 `*-test.rkt` + 1 个集成脚本，5 637 行 | `wc -l` |
| 测试基线 | 260 个 test，0 失败（需 cutie-ftree 临时 link） | 已验证 |
| 根目录旧链路 | 9 674 行 .rkt + runtime.c/cc，require 24 个不存在的 `compiler/*.rkt` | 已验证，无法加载 |
| 环境 | Racket v9.3.13 [cs]（homebrew `racket@9`），定制版，内置 pvector/graph/intbits/intmap/omap/compare | 已验证 |
| 分支 | `trunk` == `origin/trunk` == `pri-github/trunk`；`trunk-java` 落后 4 个 commit | 已验证 |

阻塞项：`cutie-ftree` 在本机不是 collection，`src/` 全部测试 require 失败。用户决定：不再依赖 cutie-ftree，改用标准库。

## Phase 0: 去 cutie-ftree 依赖 + 清理旧链路（预计 0.5 天）

目标：`raco test src test` 在干净机器上零配置通过。

### 0.1 标识符缺口（已验证，脚本统计）

`src/` 从 cutie-ftree 使用 52 个导出标识符 + ordered-map 族：

| 族 | 标准库 | 缺口 |
|---|---|---|
| pvector（26 个，含 `pvector` 构造/match、`in-pvector`、`for/pvector`） | `racket/pvector` | 0 |
| graph（14 个，含 `graph` 匹配、`vertex-id-*`） | `racket/graph` | 0，API 同名同签名 |
| comparator（`integer-compare`/`symbol-compare`/`string-compare`） | `racket/compare` | 0，返回 `'<`/`'=`/`'>` 协议一致 |
| bitset（12 个） | `racket/intbits` | 12 个全部需改名；表示法相同（非负整数位图，empty = 0） |
| ordered-map（约 700 处调用，17 个 API） | 无通用等价物（`racket/omap` 的 `define-omap` 是按比较器单态化的宏） | 需要 shim |

### 0.2 任务

1. 新建 `src/kernel/data/bitset.rkt`：12 个别名。
   `bitset-empty`=`intbits-empty`、`bitset-add`→`intbits-set`、`bitset-remove`→`intbits-clear`、`bitset-union`→`intbits-union`、`bitset-subtract`→`intbits-subtract`、`bitset-member?`→`intbits-ref`、`bitset-count`→`intbits-count`、`bitset-equal?`→`=`、`bitset?`→`exact-nonnegative-integer?`、`bitset-empty?`→`intbits-empty?`、`in-bitset`→`in-intbits`、`(bitset …)`→`intbits`。
2. ordered-map 不保留。按键类型替换（164 处 `ordered-map-empty`，已验证分布）：
   - driver 层泛型节点（27 处 `node-compare`）→ 删除比较器参数，内部 visited/index 用 `equal?` 不可变 hash；返回的有序集合（支配树子节点、支配边界、循环 exits）一律按 `nodes` 输入顺序给出 pvector，不依赖 hash 迭代序。
   - symbol / string 键（info 字典、label 表，26 处）→ 不可变 `hash`。
   - 裸整数键（aarch64 内存、block-data、SCC 邻接）→ `racket/intmap`。
   - typed-id 键（BlockId/VarId/NodeId/WireId/InputId/OutputId，约 440 处调用）→ `src/kernel/data/idmap.rkt`：表示就是 `intmap[id-int -> (cons typed-id value)]`，键取 id 的整数载荷（一次 `unsafe-struct-ref`，无比较器闭包），迭代按 id 升序并返回 typed id，`write`/`read` 往返成立（IR 的 `Region`/`Cfg` 内嵌这些表，必须可序列化）。`#f` 作为键排在所有 id 之前（method-end try 窗口用）。
   - `ordered-map-delete` 2 值返回 → `idmap-remove`/`intmap-remove`/`hash-remove` 1 值，4 处改写。
   - 迁移脚手架 `src/kernel/data/ordered-map.rkt`（闭包版 WBT + `gen:dict`）只用于分步迁移期间保持测试绿，迁移完成即删除。
3. `src/kernel/data/data.rkt`：把 `(require cutie-ftree/cutie-ftree)` 换成 `racket/pvector racket/graph racket/compare` + 上面两个 shim，`provide` 列表显式枚举。删除 `kernel/ir/cfg/types.rkt:192-196` 的本地 `integer-compare`，去掉 17 处 `(except-in … integer-compare)`。
4. 批量替换 20 个文件里的 `cutie-ftree/<x>` require（清单：`grep -rl cutie-ftree src test`）。aarch64 子树 9 个文件直接 require 了 cutie-ftree，统一改为 require `kernel/data/data.rkt`。
5. 删除 `vendor/`、`.gitmodules`。
6. 删除根目录旧链路：`compiler.rkt`、`run-tests.rkt`、`run-test-2.rkt`、`utilities.rkt`、`interp*.rkt`、`type-check-*.rkt`、`casts.rkt`、`heap.rkt`、`graph.rkt`、`graph-printing.rkt`、`multigraph.rkt`、`priority_queue.rkt`、`runtime-config.rkt`、`runtime.{c,cc,h,o}`、`Makefile`、`SUBMISSIONS.md`、`tests/`、`src/ui/box.png`。保留 `LICENSE`、`.commit`。已验证 `src/` 无任何 require 指向这些文件。
7. 新 `Makefile`：`test` 目标 = `raco test src test`；`test/integration/aarch64/basic.rkt` 改成 `module+ test`（当前顶层 check 失败时退出码仍为 0）。
8. 文档：readme / doc/*.md 删除 cutie-ftree 故障说明；`doc/architecture.md`、`doc/testing.md`、`doc/troubleshooting.md` 末尾的绝对路径链接指向旧盘 `M03/D28`，改为相对路径。

`racket/graph` 的 `vertex-id` 不是 prefab（`write` 为 `#(struct:vertex-id 0)`，`graph` 结构 `read` 不回来，已验证），与决策 1 冲突，因此 Phase 0 内一并处理：kernel `BlockId` 改为 `(struct BlockId (id) #:prefab)`；`Cfg` 删除 `graph` 字段（kernel 侧从未读取）、新增 `block-cnt` 计数字段；后继一律由 terminator 推导（`cfg-make-successors`），新增 `cfg-block-count`/`cfg-edge-count`/`cfg-fresh-block-id`。`racket/graph` 只保留给 aarch64 的 `AsmCfg`（它真的读图的边），其 prefab 化放到 Phase 2.4。

验收：`make test` 全绿，260 个 test 数字不变；`grep -r cutie-ftree src test` 为空；`grep -r ordered-map src test` 为空。

### 0.3 进度（2026-11-05）

| 步骤 | 状态 |
|---|---|
| cutie-ftree require 全部替换为标准库；bitset → intbits 改名；`data.rkt` 重写；去掉 17 处 `except-in integer-compare` | 完成，2880 项测试通过（原 260 + 脚手架对拍 2620） |
| driver 层 5 个文件重写为 hash/intmap，`node-compare` 参数删除，调用方同步 | 完成，全绿 |
| 死模块删除：`driver/dataflow/framework.rkt`、`driver/worklist/`、`component/cfg/analysis/{liveness,ssa}.rkt`、`component/cfg/transform/`、`component/rvsdg/utils/graph-ops.rkt`，umbrella 同步 | 完成 |
| symbol/string 键 → hash；aarch64 整数键 → intmap | 完成，全绿 |
| prefab `BlockId`、`Cfg` 去 graph、typed-id 键 → idmap（`src/` 与 `test/` 中 ordered-map 调用归零） | 完成，全绿 |
| 删除脚手架 `ordered-map.rkt`、删除根目录旧链路（43 个 .rkt + tests/ + runtime.*）、删除 `vendor/` 与 `.gitmodules`、新 Makefile + `scripts/run-tests.sh`、readme/doc 更新 | 完成；终测 `make test` 274 项通过 |

顺带修正的行为差异（原代码的隐性缺陷，转换时自然消失）：`component/aarch64/analysis/liveness.rkt` 的 `block-predecessors` 原来返回 `ordered-map-query` 的 `(key . value)` 对而不是前驱 pvector；regalloc 用 `vid-val` 查 `LivenessResult-block-info` 依赖比较器把 int 与 vertex-id 视为同键。两者现在都按 BlockId 直接查。

## Phase 1: 修复已证实的缺陷（预计 1 天）

全部来自审计的动态验证，现有测试覆盖不到这些路径。

| # | 位置 | 缺陷 | 修法 |
|---|---|---|---|
| 1 | `driver/loop/analysis.rkt:222-228, 273-279` | `for/fold` 返回 2 值赋给单个 `define`，`build-loop-forest`/`get-innermost-loop` 一调用就 arity 错误 | 接两个值；补嵌套循环测试 |
| 2 | `component/cfg/analysis/loops.rkt:72, 79-80` | 对 pvector 用 `null?`/`length` | 改 `pvector-empty?`/`pvector-length`；空分支返回类型与主路径一致 |
| 3 | `driver/dominance/dominator.rkt:56,113` 要求 RPO，但 `component/cfg/analysis/dominance.rkt:52` 与 `ssa-construct.rkt:160-168` 传的是 vertex-id 分配序 | 已验证构造 CFG（0→2, 2→1\|3, 1→3）上 idom(3) 算成 0，正确为 2 | **已修（2026-11-06）**：旧 driver 删除，统一用 `driver/dominance/dom.rkt`（自己按后继序 DFS 求 RPO；CHK idom；支配树 DFS 区间，`dom-dominates?` O(1)；Cooper 支配边界；`dom-fix` 局部重算）。随机 CFG 上与集合定义逐项比对（`dom-test.rkt`）；Java ssa/rvsdg/pipeline 输出不变 |
| 4 | `driver/dominance/dominator.rkt:126` | `cfg-compute-post-idom` exit 为 #f 时返回 void | 显式报错或返回空映射 |
| 5 | `component/common/analysis-framework.rkt:131-134` | 缓存命中后结果被丢弃，每次重算 | 返回 `cached` |
| 6 | `driver/dataflow/liveness.rkt:176-200` | Step 5 的 SCC 结果从未被读取，且遍历方向与 `scc.rkt:85` 声明的逆拓扑序相反 | 删除 Step 5，或修正方向后接入并加测试 |
| 7 | `driver/dataflow/liveness.rkt:343` + `driver/graph/scc.rkt:143` | `ordered-map-delete*` 定义两次 | 移入 `kernel/data/ordered-map.rkt` |

## Phase 2: 死代码删除 + 分层收口（预计 1 天）

### 2.1 删除（0 个使用方，已验证反向依赖图）

- `component/cfg/analysis/liveness.rkt`（独立重写，非 driver 绑定）
- `component/cfg/analysis/ssa.rkt`（382 行，连 `analysis.rkt` 都未汇总）
- `component/cfg/transform/traversal.rkt`（8 个转发包装）
- `component/rvsdg/utils/graph-ops.rkt`、`component/rvsdg/analysis/analysis.rkt`、`component/rvsdg/transform/transform.rkt`（后两者是空 `(provide)` + TODO）
- `driver/dataflow/framework.rkt`、`driver/worklist/worklist.rkt`（API 无外部调用点）
- `pipeline/common/id-generator.rkt`（无使用方；各模块各自计数）
- 8 处未使用的 require（`dominator.rkt:14`、`loop/analysis.rkt:14`、`cfg/analysis/dominance.rkt:12,16`、`loops.rkt:12,16`、`cfg/analysis/liveness.rkt:15`、`ssa-construct.rkt:48`）

薄转发模块（12-14 行，共 12 个）保留与否按 2.3 决定，不单独处理。

### 2.2 pvector 辅助函数归位到 `kernel/data/data.rkt`

`jvm-to-cfg.rkt:330 pvector-take`（标准库已有，删）、`ssa-construct.rkt:203 pvector-member?`、`:289 pvector-take-left`、`:154 pvector-extend-unique`、`graph-test.rkt:64 pvector-index-of`（data.rkt 已有，删）、`parser.rkt:451-460` 遮蔽 racket/list 的 `last`/`drop-right`/`take`（删）。ordered-map 当集合用的辅助函数（`dominator.rkt:37-47`、`loop/analysis.rkt:40-45`）合并为一份。

### 2.3 分层规则补全（改 `doc/architecture.md`）

- 明确 component 内部子层：`component/{cfg,rvsdg,common}` 是 IR 组件，`component/{java,aarch64,lvar,x86var}` 是语言/目标组件，后者可以依赖前者，前者之间不互相依赖。当前 `cfg-to-rvsdg.rkt:165-167`、`normalize-try-exits.rkt:55` 的依赖即属此类，补规则后合法。
- 汇总入口 `kernel.rkt`/`component.rkt`/`driver.rkt`/`pipeline.rkt` 与注释不一致（`kernel/ir/ir.rkt` 只导出 common+cfg，`component.rkt` 缺 java/aarch64，`pipeline.rkt` 缺 aarch64-asm）：要么补齐并加一个"全部入口可加载"的 smoke test，要么删除汇总入口。推荐补齐 + smoke test。
- `pipeline/java/ir/types.rkt` 纯转发 `kernel/ir/jvm/types.rkt`，删除。

### 2.4 prefab 同名冲突（已验证运行时同型）

- `component/aarch64/ir/cfg.rkt:96-108` 的 `Term:*` 与 `kernel/ir/cfg/types.rkt:143-164` 同名：`Term:jump` 同字段数 → 同一类型；`Term:ret` 字段数不同 → 谓词互不认。
- `kernel/ir/ast/types.rkt:82 (Var id)` 与 `kernel/ir/x86/x86var.rkt:29 (Var name)` 是同一类型。
- `Imm`：`aarch64/ir/types.rkt:223` 与 `kernel/ir/x86/types.rkt:52`。

方案：aarch64 IR 数据定义（`ir/types.rkt`、`ir/cfg.rkt` 的 struct 部分、`ir/config.rkt`）迁入 `kernel/ir/aarch64/`，并给每套 IR 的 struct 加前缀（`Asm:Term:ret` 或改用非 prefab + 显式 `#:transparent`）。改前先决定 prefab 是否必要（序列化需求：**未知**，需确认）。

## Phase 3: 结构重构（预计 2-3 天）

### 3.1 拆分 `cfg-to-rvsdg.rkt`（2 757 行，64 个顶层定义）

障碍：`translate-segment`（358-551）与 gamma/theta/kappa 互递归，Racket 模块不能循环 require。

步骤：
1. 新建 `cfg-to-rvsdg/ctx.rkt`：`Theta-Ctx`、`Kappa-Group`、5 个 parameter（`current-arm-scope/shared-set/theta-ctxs/kappa-groups/exn-out`）、再加一个 `current-translate-segment` parameter 作为回调注入点。
2. 按行段拆：`gamma.rkt`（645-1341）、`theta.rkt`（1682-2080）、`kappa.rkt`（2081-2738）、`insn.rkt`（555-635）、`arm-utils.rkt`（1342-1681）、主文件只留入口 + `translate-segment` + sink 安装。
3. 同时合并 4 份前向可达计算（`arm-reach-set` 767、`arm-blocks-set` 1451、`theta-body-blocks` 1486、`kappa-forward-reach` 2412）为一个参数化函数。
4. 测试文件 `cfg-to-rvsdg-test.rkt`（2 023 行）按同样边界拆。
5. 过时注释修正：`cfg-to-rvsdg.rkt:193-195`（Kappa 已接入）、`java/pipeline.rkt:81-84`（try/catch 已支持）、`pipeline/pipeline.rkt:13,32`（java 不是 stub）。

验收：拆分前后 pipeline-test 对 `ClassTransform.dat` 的输出逐方法 `equal?`。

进度（2026-11-06）：步骤 3 已做——`structurize/reach.rkt` 的 `forward-reach`（`#:stop?` `#:leaf?` `#:switch?` `#:strict?`）替代 4 份遍历，4 个旧名保留为包装；步骤 5 已做（三处注释）；步骤 4（拆 2 023 行测试文件）放弃：按构造拆测试没有收益，golden 已覆盖回归。步骤 1–2 已做——`src/component/rvsdg/structurize/{ctx,reach,regions,insn,sinks,gamma,theta,kappa}.rkt`，主文件 459 行只剩入口与 `translate-segment`，递归经 `ctx.rkt` 的 `current-translate-segment` 注入；golden 逐方法相同。步骤 3（合并 4 份前向可达）、4（拆测试）、5（注释）待做。步骤 0 已做——算法整体移到 `src/component/rvsdg/structurize.rkt`，CFG 访问全部改走 `src/component/rvsdg/port.rkt`（决策 13 的端口模式），Java 侧 `component/java/transform/cfg-to-rvsdg.rkt` 只剩适配；验收基线固化为 `test/integration/java-rvsdg-golden.rktd`（5 个方法的 RVSDG datum），`src/pipeline/java/golden-test.rkt` 逐方法比对。步骤 1–5 待做。

**结构化器的已知缺口（2026-11-06，由 C 夹具暴露，`component/gimple/rvsdg-test.rkt` 以预期错误钉住）**：
- 短路梯形：`if (a > 0 && b < 10) … else if (a == 0 || !p) …`（calls.c `use`）——else 目标同时从 then 臂内部可达，`pick-phi-source` 在汇合块找不到来自该臂的 φ 来源。
- 循环体内 `break`（struct.c `sum`）——循环有两个出口在循环后汇合，`translate-segment` 报 unresolved phi。
javac 对同类源码生成相同形状，只是现有 Java 夹具没覆盖。根治方向是 Bahmann/Reissmann 的分支重构 + 循环重构（引入谓词变量把任意可归约 CFG 变成严格嵌套的 Gamma/Theta），而不是继续给 `translate-segment` 加特判；建议作为 Phase 3 的独立子项。

### 3.2 `jvm-to-cfg.rkt`（717 行）

`translate-insn`（369-564，29 分支 match）改为 opcode → handler 的分派表；按描述符解析（48-85）/栈模型（315-338）/指令（364-621）/terminator（622-717）拆 4 个文件。

### 3.3 pass 抽象二选一

现状：`pass.rkt` 只有 x86 pipeline 部分使用，`run-pass` 忽略 `requires`/`invalidates`；java 和 aarch64-asm 直接函数组合。
- 选项 A（**已决定**）：保留 `pass.rkt`，`run-pass` 校验 `requires`，java pipeline 的 4 步与 aarch64-asm 的 3 步接入；x86 的两条重复 pass 列表（111-131）用 `pipeline-append`。
- 选项 B：删除 `pass.rkt`，三条 pipeline 统一为显式函数组合。

### 3.4 分析注册表

`component/common/analysis-framework.rkt` 的全局可变注册表靠模块加载副作用注册（`ssa-construct.rkt:48` 就是为此 require 的）。Phase 1 修缓存后，评估是否保留；若保留，改为显式注册函数而非加载副作用。

## Phase 4: AArch64 子树修复（预计 1 天，#2-#5 挂起）

全部为已验证缺陷，当前 `test/integration/aarch64/basic.rkt` 不经过 parser/regalloc，发现不了。**决策：`emit.rkt` 直出汇编模式挂起，后端未来接入 rktasm，#2-#5 不修。**

| # | 位置 | 缺陷 |
|---|---|---|
| 1 | `frontend/parser.rkt:483-484` | `find-or-create-block-id` 返回 `Label:named` 而非 vertex-id，`cfg-add-block` 过滤掉非 vertex-id 后继 → 解析出的多块函数 0 条边，跨块 liveness/regalloc 不可靠 |
| 2 | `backend/emit.rkt:287-293` vs `319-324` | 块标签用 `AsmBlock-label`（`done:`），跳转目标输出 `.L<vertex-id>`（`b .L1`），对不上 |
| 3 | `backend/emit.rkt:82-89` | `emit-operand` 缺 `Reg:v/b/h/s/d/q/ffr` 分支，实测输出 `fmov #s(Reg:d 0), …` |
| 4 | `backend/emit.rkt:267` | `AsmInsn` 无分支，`ptrue` 等 SVE 指令输出为 `// unknown:` 注释；`analysis/liveness.rkt:80,140` 同样缺 `AsmInsn` def/use |
| 5 | `backend/emit.rkt:295-296, 352, 260, 348/358` | `Term:switch` 未实现；按 vertex-id 顺序输出块不看 entry；`whilelt` 宽度写死 `.s`；`.type/.size` 是 ELF 伪指令，darwin 上能否汇编 **未验证** |
| 6 | `frontend/parser.rkt:463-480` | `bl` 被判为 terminator 但 `parse-terminator` 无 `bl` 分支；476-478 的 `else-target` 固定 #f |
| 7 | `backend/regalloc.rkt:292, 347` | 整体 liveness 算后未用（实际用 310-312 的分类三份）；347 注释说转换 vreg-id 但无代码 |
| 8 | `analysis/liveness.rkt:147-154` | 用 `struct->vector` 反射访问 `regalloc.rkt:93-97` 的 `VRegIndex`，原因是循环依赖 | 把 `VRegIndex` 移到 `ir/` |
| 9 | `interp/base.rkt:466-468` | 未处理指令静默返回 void | 改为报错 |
| 10 | `pipeline/aarch64-asm/aarch64-asm.rkt:286-288` | 需 spill 时直接报错，无溢出代码生成 | 后续开发项 |

验收：新增 `test/integration/aarch64/multi-block-test.rkt`，走 parser → regalloc，断言解析出的多块函数边数正确、跨块活跃性正确；不检查汇编文本。

## Phase 5: 开发路线（Phase 0-2 完成后启动）

按 `pipeline/java/pipeline.rkt:147-176` 的 `supported` 列表与 `cfg-to-rvsdg.rkt` 的报错点：

1. **Java 链路未支持形态**（有明确报错点，可逐项变成测试）
   - ≥3 条 back-edge 的循环（`cfg-to-rvsdg.rkt:136-138, 2000-2003`）
   - 空 arm（1437）、body pre-dispatch 块含 phi（1713）、Theta header 非 `Term:cond` 结尾（1892）
   - switch arm 索引分派（99, 1004 推迟到后续 pass）
   - 未支持 opcode（`jvm-to-cfg.rkt:31`）：对 `ClassTransform.dat` 跑一遍统计 `'error` 方法数和报错分布，按频次排序
2. **RVSDG 之后**：`component/rvsdg/{analysis,transform}` 目前为空。候选：死节点消除、Gamma/Theta 不变量外提、RVSDG → CFG 回写（为 AArch64 后端打通 Java → AArch64）。
3. **x86 链路**：整条链（lvar 5 + x86var 7 + pipeline）0 个测试，仅能经孤儿入口到达。先补 `pipeline/x86/pipeline-test.rkt`（已验证 `compile-program` 能对小程序输出汇编），再决定保留或删除。
4. **AArch64 后端**：spill 代码生成（Phase 4 #10）、`Term:switch`、SVE 宽度参数化。
5. **工程**：CI（`doc/testing.md` 第 7 节的三组并行作业）；`frontend/java/java-tools/build.rkt:19-20` 声明下载 asm 9.7 而仓库放的是 9.9，统一。

## Phase 6: gccast 前端（GCC GENERIC → 现有框架）

### 6.1 插件（独立目录 `gccast-plugin/`，GPLv3，不在 `src/` 内）

**已验证（2026-11-05）**：最小插件（30 行 C++，`PLUGIN_PRE_GENERICIZE`）在 macOS 上用 Homebrew gcc-15 15.2.0 与 gcc@12 12.5.0 各自构建后都能 `-fplugin` 加载，C 函数触发回调，`DECL_SAVED_TREE` 为 `bind_expr`。构建需加 `-I/opt/homebrew/include`（gmp/mpfr/mpc 头）与 `-Wl,-undefined,dynamic_lookup`。15 构建的插件装进 12 被 `plugin_default_version_check` 拒绝：每个 GCC 版本一个产物。

**决策 11：插件源码由 Racket 生成器按 GCC 版本生成。** 版本漂移的事实依据（gcc-12 → gcc-15，已用脚本比对）：
- `tree.def` + `c-common.def` + `cp-tree.def`：342 → 350 个 tree code，删 10、增 18；
- 6 个 C 前端语句的操作数个数变了：`FOR_STMT` 5→8、`WHILE_STMT` 2→5、`SWITCH_STMT` 4→5、`DO_STMT` 2→3、`BREAK_STMT`/`CONTINUE_STMT` 0→1。
手写一份 C++ 想同时兼容只能堆 `#if GCCPLUGIN_VERSION`；生成器直接读目标 GCC 自带的 `.def`/`.h`，一次生成插件 C++ 表与 Racket 侧解码表，两端同步。

生成器输入（都在 `$(gcc -print-file-name=plugin)/include`）：
- `DEFTREECODE (CODE, "name", tcc_class, nargs)`：code 表、类别、操作数个数；
- `#define FOO_BAR(NODE) TREE_OPERAND (FOO_CHECK (NODE), n)` 形式的访问宏（`tree.h`、`c-family/c-common.h`、`cp/cp-tree.h`）：操作数位置 → 语义名，供 Racket 侧按名访问；
- `plugin-version.h`：basever，用于产物目录名与 Racket 侧 `.dat` 头部版本号。

生成物：
- `gccast-plugin/build/<basever>/tree-codes.inc`：C++ `switch`/表；
- `src/frontend/gccast/tables/<basever>.rktd`：Racket 侧 code → (class nargs (operand-names…))；
- 手写部分只用跨版本稳定的 API（`TREE_CODE`、`TREE_OPERAND`、`TREE_TYPE`、`DECL_NAME`、`DECL_UID`、`TYPE_UID`、`wi::to_wide`、`expand_location`）；需要分版本的 API 差异放在生成器的 shim 表里，不散落在 C++ 源码中。

目录：
```
gccast-plugin/
  LICENSE            GPLv3
  gen/               Racket 生成器（treedef.rkt 解析 .def/.h；emit.rkt 产出 .inc/.rktd；main.rkt CLI）
  src/gccast.cc      手写：plugin_init、回调、序列化 walker、节点表
  build.rkt          对列表中的每个 GCC：生成 → 用该版本 g++ 编译 → 冒烟加载
  tests/*.c|*.cc     夹具源码；生成的 .dat 提交到 test/integration/gccast/
```

序列化格式（Racket `read` 直读的 prefab s-expression，每个翻译单元一个文件）：
- `#s(TU gcc-version file nodes roots)`，`nodes` 为向量，下标即 `TreeId`；
- `#s(Node code type loc fields)`：`code` 为 tree code 符号；`type` 为 `#s(TreeId n)` 或 #f；`loc` 为 `(file line col)`；`fields` 按类别固定布局，操作数一律 `#s(TreeId n)`；
- 树是 DAG（类型、声明共享），节点表 + 引用保证共享与环（`TREE_TYPE` 回指）都能表示；
- 常量：`INTEGER_CST` 精确整数、`REAL_CST` 十六进制串、`STRING_CST` 字节串；
- 未覆盖的 code 输出 `#s(Node UNKNOWN-<code> …)`，不中断。
- 首批覆盖的 tree code 见下。

- 回调：`PLUGIN_PRE_GENERICIZE`（逐函数，C 与 C++ 前端都触发），`PLUGIN_FINISH_TYPE`/`PLUGIN_FINISH_DECL`（全局声明与类型），`PLUGIN_FINISH_UNIT`（写文件）。必须导出 `int plugin_is_GPL_compatible;`。
- 首批覆盖的 tree code：声明类（FUNCTION/VAR/PARM/FIELD/TYPE/LABEL/RESULT/CONST_DECL）、类型类（INTEGER/REAL/POINTER/ARRAY/RECORD/UNION/ENUMERAL/FUNCTION/VOID/BOOLEAN_TYPE）、语句类（BIND_EXPR、STATEMENT_LIST、DECL_EXPR、COND_EXPR、SWITCH_EXPR、CASE_LABEL_EXPR、LABEL_EXPR、GOTO_EXPR、RETURN_EXPR、LOOP_EXPR、EXIT_EXPR、FOR/WHILE/DO/BREAK/CONTINUE/SWITCH_STMT 等 C 前端语句）、表达式类（MODIFY_EXPR、CALL_EXPR、全部算术/比较/逻辑、CONVERT/NOP_EXPR、ADDR_EXPR、INDIRECT_REF/MEM_REF、COMPONENT_REF、ARRAY_REF、COMPOUND_EXPR、TRUTH_*、TARGET_EXPR、CONSTRUCTOR）。`tcc_exceptional` 的 13 个基础 code（IDENTIFIER_NODE、TREE_LIST、TREE_VEC、BLOCK、CONSTRUCTOR、STATEMENT_LIST、SSA_NAME 等）手写。
- 测试：`gccast-plugin/tests/*.c` + 生成脚本；生成的 `.dat` 提交到 `test/integration/gccast/`，Racket 侧测试不依赖本机 gcc。

### 6.2 Racket 侧（遵守分层）

| 层 | 模块 | 内容 |
|---|---|---|
| kernel | `kernel/ir/gccast/types.rkt` | `TU`/`Node`/`TreeId` prefab；tree code 符号表；访问器 |
| frontend | `frontend/gccast/reader.rkt` | `file->value` → `TU`；校验节点表引用闭合 |
| component | `component/gccast/transform/lower-control.rkt` | GENERIC 结构化控制流 → kernel `Cfg`（`CfgBlock`/`VfInsn`/`Term:*`）；每个 `VAR_DECL`/`PARM_DECL` 分配 `VarId`，类型表写入 `Cfg-info`（决策 9） |
| component | `component/gccast/transform/lower-expr.rkt` | 表达式树 → `VfInsn` 序列（op 命名空间 `'(gccast . MODIFY_EXPR)` 形式，与 JVM op 隔离） |
| component | 复用 `ssa-construct`（推断可复用：异常表为空时其闭包退化为普通闭包；需确认它不硬依赖 `'java/block-order`，若依赖则把泛型部分移到 `component/cfg/analysis/`） | |
| component | 复用 `cfg-to-rvsdg` | 要求：op 透传；`Term:*` 形态在已支持列表内 |
| pipeline | `pipeline/gccast/pipeline.rkt` | 走 `pass.rkt`：`read → lower-control → ssa → memory-state → cfg->rvsdg`，`run-pass` 校验 `requires` |

### 6.3 GENERIC → GIMPLE：对齐 GCC trunk 的降级模块（决策 12）

目标：读入的 PRE_GENERICIZE GENERIC 先按 GCC 自己的算法降到 GIMPLE，再进现有的 `Cfg → SSA → RVSDG`。算法参照 `/Users/cutiedeng/Y2026/M10/D28/gcc.git`（trunk 17.0.0，`352a0b5fc55`）；对齐基准是本机 gcc-15 对同一源码的 `-fdump-tree-{original,gimple,lower,cfg}`（`build.rkt` 已随夹具一起生成到 `test/integration/gccast/<name>.<ver>.{original,gimple,lower,cfg}`）。trunk 与 15.2 在 C 子集上的差异逐条记录。

GCC 侧四段链路及对应的 Racket 模块（放 `src/component/gccast/`）：

| GCC | 参照文件 | Racket 模块 | 基准 dump |
|---|---|---|---|
| `c_genericize`：FOR/WHILE/DO/SWITCH/BREAK/CONTINUE_STMT → LOOP/COND/GOTO/LABEL/SWITCH_EXPR | `c-family/c-gimplify.cc`（`genericize_c_loop` 等，1064 行） | `transform/genericize.rkt` | `.original` |
| `gimplify_function_tree`：GENERIC → 高层 GIMPLE（`gbind`/`gcond`/`gassign` 三地址/`gcall`/`gswitch`/`greturn`） | `gimplify.cc` 非 OMP 部分（约 1 万行；核心 `gimplify_expr`、`gimplify_modify_expr(_rhs)`、`gimplify_cond_expr`、`shortcut_cond_expr`、`gimplify_compound_lval`、`gimplify_self_mod_expr`、`gimplify_call_expr`、`gimplify_bind_expr`、`gimplify_return_expr`、`gimplify_switch_expr`、`gimplify_loop_expr`、`internal_get_tmp_var`）+ `gimple-expr.cc` 谓词（`is_gimple_val/reg/lvalue/...`、`useless_type_conversion_p`） | `generic/tree.rkt`（可变 GENERIC 树 + GCC 宏同名访问器）、`transform/gimplify.rkt` | `.gimple` |
| `lower_function_body`：拍平 `gbind`、合并 return | `gimple-low.cc` | `transform/gimple-low.rkt` | `.lower` |
| `build_gimple_cfg`：按 label/goto/cond/switch/return 切块建边 | `tree-cfg.cc` | `transform/gimple-to-cfg.rkt`（产出 kernel `Cfg`） | `.cfg` |

实现约定：
- 对齐测试：我方 `gimple-print.rkt` 按 `gimple-pretty-print.cc` 的文本格式输出，与基准 dump 做规范化 diff（`D.NNNN`、`_N`、`name.K_N` 按首次出现顺序重编号；GCC 的 `tmp_var_id_num` 是翻译单元全局计数，SSA 版本号每函数从 1 起）。
- 已确认的 -O0 行为（从 15.2 dump 读出，与 trunk 源码一致）：`gimplify_body` 以 `into_ssa=true` 进入，`internal_get_tmp_var` 对寄存器类型直接造 SSA 名（`_1`），有名字的来源得 `n.0_16`；`create_tmp_var` 造的 `D.NNNN`（`iftmp`、`retval`、`return_temp`）在 bind 头部声明；`maybe_fold_stmt` 在 -O0 也运行，至少 `get_symbol_constant_value` 可见（`static const double half` 被替换为 `5.0e-1`）；`i < 10` 已由前端折叠为 `i <= 9`，`?:` 已折叠为 `MAX_EXPR`，这些发生在插件取树之前。
- 暂不实现：OpenMP/OpenACC、EH（`TRY_*`、`CLEANUP_POINT_EXPR` 只透传）、VLA（`gimplify_type_sizes`/`WITH_SIZE_EXPR`）、`asm`、`va_arg`、`TARGET_EXPR`、`gimplify_init_constructor` 的完整形态（首批只做标量初始化）、`fold_stmt` 的 match.pd 规则（只做常量折叠与只读符号替换，其余按基准 diff 逐条补）。
- 目标相关量：`aggregate_value_p`（结构体是否经内存返回）按 AArch64 AAPCS64 近似为"聚合且大于 16 字节"，以参数形式暴露。
- 许可：这些模块是 GCC（GPLv3）算法的逐函数改写，属派生作品；放在 `src/component/gccast/` 并在文件头标注来源与 GPLv3，仓库其余部分维持 MIT。是否接受这一许可混合由用户决定。

里程碑 3 改为：`basic.c`、`struct.c`、`calls.c` 三个夹具的 `.gimple` 规范化 diff 为空（12.5.0 与 15.2.0 两套基准）；随后 `.lower`、`.cfg`；最后接 `ssa-construct`/`cfg-to-rvsdg`。

### 6.4 新增共用工作：内存状态线程化

GIMPLE 侧完成（2026-11-06）：内存状态就是 GCC 的虚拟操作数 `.MEM`，作为泛型 SSA 端口的最后一个变量（`component/gimple/ssa.rkt`）：读内存（内存引用、非寄存器对象、每条 `return`、pure 调用）的语句有 VUSE，写内存（内存 lhs、非 const/pure 调用、clobber）的语句有 VDEF（同时 VUSE 旧状态）；名字存在语句 flags 的 `'vuse`/`'vdef`，分配顺序为 uses、VDEF、实定义，与 GCC 的版本号一致。对齐基准 `-fdump-tree-ssa-vops`（`.ssavops` 夹具）：`# .MEM_N = VDEF <.MEM_M>`、`# VUSE <.MEM_M>`、`.MEM` 的 PHI 在三个 C 夹具 × gcc 12/15 上逐行相同（`ssa-test.rkt` 12 项）。RVSDG 适配器（`component/gimple/rvsdg.rkt`）把 VUSE 作 load/store/call 的最后一个输入、VDEF 作额外输出、`return` 带上最终状态、`.MEM_N(D)` 作参数——状态边由此自然进入 Lambda/Gamma/Theta。-O0 只有一条 `.MEM` 链，没有别名分区，比 GCC -O1+ 保守。

Java 侧待做：`jvm-to-cfg` 的 GETFIELD/PUTFIELD/INVOKE* 以同样方式接入（Java 端口的 `variables` 多一个状态变量）。原设想的独立 pass `component/cfg/transform/thread-memory-state.rkt` 不再需要。

### 6.5 里程碑

| # | 内容 | 状态（2026-11-05） |
|---|---|---|
| 1 | 空插件在 macOS gcc-15 上加载（验证 `-fplugin` 可用） | 完成：gcc-15 15.2.0 与 gcc@12 12.5.0 都能加载；`PRE_GENERICIZE` 对 C/C++ 函数触发 |
| 2 | `.dat` 能被 `reader.rkt` 读成 `TU`，节点表引用闭合 | 完成：`gccast-plugin/` 骨架 + `src/kernel/ir/gccast/types.rkt` + `src/frontend/gccast/reader.rkt`；夹具 `test/integration/gccast/{basic.c,struct.c,method.cc}.{12.5.0,15.2.0}.dat`；`reader-test.rkt` 10 项（含按访问宏名取 `FOR_COND`/`FOR_BODY`，12 与 15 操作数个数不同但同一测试通过） |
| 3a | GENERIC → GIMPLE 与 GCC 对齐（6.3） | 完成（2026-11-05）：`src/component/gccast/{generic/tree.rkt, generic/import.rkt, generic/gimple.rkt, transform/genericize.rkt, transform/gimplify.rkt, transform/gimple-print.rkt}`；`gimplify-test.rkt` 对 basic.c / calls.c / struct.c / locals.c × gcc 12.5.0 / 15.2.0 的 `.gimple` 规范化 diff 为空（8 项） |
| 3b-1 | `gimple-low.rkt`（pass_lower_cf）：拍平 bind、按 retval 合并 return（-O0 下带位置的 return label 置为非 artificial）、删不可达 return、补尾部 `return;`、透传 `gtry` | 完成（2026-11-06）：`lower-test.rkt` 对 4 夹具 × 2 版本的 `.lower` 规范化 diff 为空（8 项） |
| 3b-2 | `gimple-to-cfg.rkt`：make_blocks/cleanup_dead_labels×2/group_case_labels/make_edges/assign_discriminators，再复现 -O0 的 `cleanup_tree_cfg`（常量条件折叠、不可达块、forwarder、合并、2 标签 switch → cond）对齐 `.cfg` | 完成（2026-11-06）：`cfg-test.rkt` 对 basic.c / calls.c / struct.c × 2 版本的 `.cfg` 规范化 diff 为空（6 项，含 `;; N succs` 边序与 `Removing`/`Merging` 消息）；locals.c 需先有 pass_lower_eh；规格见 `doc/gimple-lower-cfg-spec.md` |
| 3c | （已被决策 13 取代）不再转 kernel `Cfg`；改为持久化 GIMPLE 表示 + 泛化 SSA / cfg-to-rvsdg，阶段 S1–S6 见 `doc/gimple-functional-ir.md` 第 7 节 | S1–S5 完成（2026-11-06）：`src/kernel/ir/gimple/` + `src/component/gimple/`，`.gimple`/`.lower`/`.cfg`/`.ssa` 对齐 8/8/6/6；泛型 SSA 在 `driver/ssa/construct.rkt`，Java 与 GIMPLE 各一个端口；S6（cfg-to-rvsdg 泛化）待做 |
| 4 | 指针、结构体、数组、调用 + 内存状态边 | 待做 |

实现备注（3a，gimplify 对齐过程中确认的 GCC 行为）：
- 基准 dump 里 `_1`、`n.0_16` 这类名字说明 `gimplify_body` 以 `into_ssa=true` 运行：寄存器类型的形式临时量直接是 SSA 名，有名来源时标识符为 `create_tmp_var_name(name)`（`tmp_var_id_num` 翻译单元全局）；`create_tmp_var` 产生的 `D.NNNN` 只有 `iftmp`/`retval`/return_temp。
- `maybe_fold_stmt` 在 -O0 生效且可见：可交换运算与条件按 `tree_swap_operands_p` 规范化操作数顺序（`acc + _19`，常量靠右、SSA 名靠右、decl 靠右）；只读静态变量的常量初值被代入（`half.2_22 = 5.0e-1`）。
- -O0 的标签劫持规则依赖源码位置：`if (c) break;` 因 COND_EXPR 与 BREAK 生成的 GOTO 位置不同而不劫持，生成 `<L1>: goto <break>; <L2>:`；循环出口 `COND_EXPR` 的两个 GOTO 没有位置，所以劫持。genericize 必须像 `build1_loc` 一样给 break/continue 的 GOTO 带位置。
- CLOBBER 清理已实现（`locals.c` 夹具：数组、结构体、取址标量、嵌套作用域；gcc 12 打印 `CLOBBER(eol)`，14+ 打印 `CLOBBER(eos)`）。未覆盖：`gimplify_init_constructor` 完整形态（聚合初始化器在 -O0 会走静态常量 `a = *.LC0` 路径）、builtin 折叠、VLA、EH。
- 插件产物固定命名 `gccast.so`（macOS 也是）：GCC 以去掉 `.so` 后的文件名作为插件名解析 `-fplugin-arg-<name>-*`，`.dylib` 会匹配不上。
- 不输出 decl 的 `TREE_CHAIN`：命名空间级声明的 chain 是全部兄弟声明（含 builtin），`method.cc` 曾因此膨胀到 16 022 节点；改为只在拥有链的构造上物化列表（`BIND_EXPR` 的 `vars`、`TYPE_FIELDS`、`DECL_ARGUMENTS`、`BLOCK` 的 `vars`）后为 87 节点。
- 每个函数独立节点表：`PRE_GENERICIZE` 回调内同步序列化，指针→下标映射只在该函数内有效，避免 GC 复用地址造成跨函数别名；跨函数的类型/声明同一性靠 `DECL_UID`/`TYPE_UID` 恢复。
- 常量：`INTEGER_CST` 能放进 host word 时直接十进制，否则 `#s(Wide precision limbs)`（`wide_int` 的 `get_len`/`elt` 在 12 与 15 都稳定）；`REAL_CST` 用 `real_to_hexadecimal`；`STRING_CST` 字节串含结尾 NUL。
- `PLUGIN_FINISH_DECL`/`PLUGIN_FINISH_TYPE`（全局声明与类型）尚未接入；函数可达的类型/声明已随函数序列化。

实现备注（3b，lower/cfg 对齐过程中确认的 GCC 行为）：
- 位置模型：GIMPLE 语句的 location 是 (spot, BLOCK, discriminator) 三元组（`gloc`），`#f` 为 UNKNOWN。lower 的 `set_block` 让无 spot 的语句（label、人工 goto）得到"只有 BLOCK"的非零位置；`assign_discriminators`（trunk 版，385d9937f0e）给这种位置分配非零 discriminator 时 `location_with_discriminator` 返回 UNKNOWN。cleanup 的 -O0 判据（forwarder 的前驱边/label 位置检查、`gimple_can_merge_blocks_p` 的 goto_locus 检查）比较的都是整个三元组。
- gimplify 的位置来源：`input_location` 在每次 `gimplify_expr` 进入时取 `EXPR_LOCATION`、退出时恢复；语句级 `annotate_all_with_location_after` 只给没有位置、未标 do-not-emit 且不是 label 的语句赋值；cond/label/case/switch/assign/call 另有显式 `gimple_set_location`；`gimplify_cond_expr` 的 `label_cont` goto 标 do-not-emit；循环与 break/continue 的人工 label 带循环起始位置；return label 带 `function_end_locus`。
- -O0 下几乎所有 goto 边都带 goto_locus，因此 forwarder 极少被删、块极少合并：只含 `goto <bb N>;` 的空块（struct.c 的 bb4）与只含 `<Ln>:` 的块都保留。`;; N succs { … }` 的顺序由 succ 向量"创建时 push、删除时 unordered_remove（末尾填洞）"决定，测试把这些行保留下来比对。
- 按 trunk 实现、与 gcc-15 不同的点（三个夹具未触发差异）：`assign_discriminators` 重写（GCC16）、forwarder 判定新增"单前驱且前驱单后继则留给合并"（40c037adb36）、`group_case_labels` 撤销对 `__builtin_unreachable` 目标的删除（f108e23d2bf）。
- 未移植：abnormal/EH 边、computed goto、setjmp、`convert_single_case_switch` 的区间分支（`generate_range_test`）、`gimple_simplify` 的非常量折叠、循环树输出（`;; N loops found` 等行测试中忽略）。

## Phase 7: GIMPLE 层对齐 GCC -O1 优化 pass（决策 14，2026-11-06 起）

目标：把 GCC 的 -O1 tree 优化 pass 按 dump 顺序逐个移植到 `src/component/gimple/opt/`，每个 pass 以 `-O1 -fdump-tree-all` 的对应 dump 为基准逐函数对齐。方法论延续 6.3：基准由 `gccast-plugin/build.rkt` 生成（`<name>.<ver>.O1.<pass>`，另有 `-O1` 下的插件输出 `<name>.<ver>.O1.dat`，因为 C 前端在优化时折叠得不同：短路 `&&`/`||` 变 `TRUTH_AND/OR_EXPR`，const 静态变量读被初值替换）。

### 7.0 -O1 输入对齐（完成，2026-11-06）

`GS-optimize` 字段 + GCC 自己按 `optimize` 分叉的 6 处：`lookup_tmp_var` 复用形式临时量、`gimplify_cond_expr` 的 goto 劫持不查位置、lower 不把 return label 置为非 artificial、cleanup_tree_cfg 的 forwarder/merge 不查 goto_locus、`remove_unused_locals`（pass_build_ssa 的 TODO，只在优化时删未引用局部变量）。`o1-test.rkt`：3 夹具 × 2 版本的 `-O1` gimple/lower/cfg/ssa 逐函数对齐 24/24（函数按名比对：-O1 下 dump 的函数顺序是调用图序）。未做：`execute_update_addresses_taken`（现有夹具无取址局部变量）、`pass_fixup_cfg`（在现有夹具上无效果）。

### 7.1 pass 序列（gcc-15 -O1 实测 dump 顺序，全部对象）

early（`pass_build_ssa_passes` → `pass_all_early_optimizations`）：ccp1 → forwprop1 → ethread → esra → ealias → phiprop1 → fre1 → mergephi1 → dse1 → cddce1 → phiopt1 → iftoswitch → sccopy1 → profile_estimate → local-pure-const1 → modref1 → release_ssa；之后 IPA，再 `all_optimizations`：ccp2 … optimized。

逐 pass 移植顺序 = dump 顺序。已知的结构性障碍：forwprop/fre/ccp 的语句折叠依赖 `match.pd` 生成的 `gimple-match.cc`（十万行量级），无法逐条移植；策略是按夹具实际触发的模式增量实现折叠规则，并把 dump 不一致的地方逐条记录为"缺失规则"而不是绕过。

| pass | 状态 |
|---|---|
| ccp1 | 完成（2026-11-06）：`opt/propagate.rkt`（ssa_propagation_engine）、`opt/ccp.rkt`（bit-level 格、evaluate_stmt、substitute_and_fold、simple_dce_from_worklist、TODO_cleanup_cfg）、`opt/fold.rkt`（常量折叠子集）、`opt/ssa-ops.rkt`；4 夹具 × 2 版本逐函数对齐 |
| forwprop1 | 完成（2026-11-06）：`opt/mfn.rkt`（函数的可变工作副本：语句单元链、SSA def/立即使用表）、`opt/simplify.rkt`（fold_stmt_1 + match.pd 子集）、`opt/forwprop.rkt`；4 夹具 × 2 版本逐函数对齐 |
| ethread | 未移植，夹具无触发（恒等 stage，dump 须与前一 pass 相同，测试检查）。需要 backward threader + path ranger + threadupdate |
| esra | 未移植，夹具无触发（恒等 stage）。需要寄存器化聚合的夹具 |
| ealias | 未移植 points-to 分析；gcc ≥ 13 的 dump 只有求解器进度行（`opt/passes.rkt` 原样输出）；gcc-12 还 dump 约束与 points-to 集，测试排除 ealias@12.5.0 |
| phiprop1 | 未移植，夹具无触发（恒等 stage；gcc-12 此处无该 pass） |
| fre1 | 完成（2026-11-06）：`opt/vn.rkt`（RPO VN 非迭代驱动 + 内联消除）、`opt/alias.rkt`（别名预言机子集：get_ref_base_and_extent、refs_may_alias_p、stmt_may_clobber_ref_p、walk_non_aliased_vuses）；4 夹具 × 2 版本逐函数对齐 |
| mergephi1 | 未移植，夹具无触发（恒等 stage） |
| dse1 | 完成（2026-11-06）：`opt/dse.rkt`（逆 RPO、`dse_classify_store` 的 vdef 使用链游走、死 SSA 定义/死 PHI 删除）；alias.rkt 补 `stmt_kills_ref_p`、`ref_may_alias_global_p`、`walk_aliased_vdefs`。未做字节级部分死存储裁剪、memset/memcpy builtin、冗余零存储 |
| cddce1 | 完成（2026-11-06）：`opt/dce.rkt`。-O1 下 `pass_cd_dce` 的 aggressive = `optimize >= 2` 为假，即普通 DCE（条件/switch 恒必要，无控制依赖）；gcc ≥ 15 才带 `TODO_remove_unused_locals`（pass 表第三列，测试据此重算局部变量表）。未做 aggressive 模式、malloc/free 配对、atomics |
| phiopt1 / iftoswitch / sccopy1 | 未移植，夹具无触发（恒等 stage；sccopy 自 gcc-14 起存在） |
| profile_estimate | 完成（2026-11-06）：`opt/profile.rkt`（tree_estimate_probability：GIMPLE_PREDICT / noreturn / 递归调用的后支配路径预测、返回值 PHI 预测、循环预测（迭代次数闭式与 loop_niter_by_eval 暴力求值、loop exit、iv 比较、loop guard、extra exit）、call 与 opcode 启发式、combine_predictions_for_bb 的去重 / first match / DS theory、estimate_bb_frequencies 的 sreal 马尔可夫传播与计数缩放）、`opt/sreal.rkt`（GCC sreal 与 profile_probability 逐位复刻）、`opt/loops.rkt`（flow_loops_find、LOOPS_NORMAL 的 preheader / 单后继 latch 规范化）、`opt/niter.rkt`（affine simple_iv、闭式迭代次数、finite_loop_p 子集）；GCfg 增加 `profile` 字段（GProf：块计数 + 边概率），cfg.rkt 维护概率随边变动，print.rkt 输出 `[local count: N]` / `[P%]`；4 夹具 × 2 版本逐函数对齐。版本分叉：gcc ≤ 13 计数 `to_int(x + 1/2)`，≥ 14 `to_nearest_int`；DS theory 组合 gcc ≤ 14 double，≥ 15 int64。未做：伪出口边、hot/cold 属性、`__builtin_expect`、不可约循环、IPA 计数 |
| local-pure-const1 | 完成（2026-11-06）：`opt/pure-const.rkt`（analyze_function 的逐语句扫描 dump、check_decl / check_op / check_call、finite_function_p、声明更新）。被调函数的 const/pure/looping/noreturn 作为 GS 声明覆盖位保存，`gimplify-call-expr` 合入 call 的 ECF 位（函数按 GCC 的 callee-first 顺序逐个走完整 pass 序列，所以后处理的调用者能看到）；dump 名 `name/N` 的 N 由 gccast 插件在 IPA 开始时记录（gcc ≥ 15 为 cgraph uid，之前为 symbol order）。未做：异常 / nothrow、malloc 发现、builtin 表、points-to（指针只在源自局部变量地址时视为局部） |
| modref1 | 完成（2026-11-06）：`opt/modref.rkt`（analyze_parms 的 EAF 标志 DFS / 数据流及其逐步 dump、modref 树（base/ref/access，`modref_access_node` 的包含 / 合并 / 强制合并 / kill 合并）、loads / stores / kills 记录、调用按 callee 摘要 / ECF 位 / 无 fnspec 的 unknown 或 global 访问处理、finite_function_p、useful_p / finalize / dump；摘要存为 callee 的 `'modref` 声明标志）。dump 中 "Analyzing stmt" 的顺序是 GCC immediate-use 链表的顺序（最近一次 update_stmt / add_phi_arg 的使用在前），为此全链路引入 use-list 时间戳：语句 `'stamp`、PHI 每参数 `'arg-stamps`（gimple.rkt `restamp`），into-SSA 按支配树重写顺序打戳，mfn-replace! / 插入、ccp 的 substitute_and_fold、cfg.rkt 的 replace_uses_by / remove_edge / 前趋重定向按 GCC 的 relink 规则更新（split_edge 不动 PHI 参数），`mfn-imm-uses` 按戳降序。版本分叉：≥ 13 `find_always_executed_bbs`（dump "Always executed bbbs"），≤ 12 只有入口后继；≥ 15 `useful_p` 与 `ignore_nondeterminism_p` 的新形式。未做：fnspec / builtin、static chain / retslot、异常、IPA 模式、points-to |
| fixup_cfg2 / einline | 完成（2026-11-08）：`opt/fixup-cfg.rkt`（execute_fixup_cfg：已知 const/pure 的调用重建虚拟操作数、释放 VDEF、relink，TODO_cleanup_cfg）；einline 不内联，只输出 "Iterations: 0"。测试驱动改为 GCC 的阶段顺序：先对全部函数做 gimplify→SSA（`pass_build_ssa_passes`），再逐函数跑 early 序列，调用的 ECF 位改为按被调声明动态查询（`call-ecf`），与 GCC `gimple_call_flags` 一致 |
| strip_predict_hints / release_ssa | 完成（2026-11-08）：`opt/release-ssa.rkt`（早期只删 PRED_TREE_EARLY_RETURN 的 predict 语句 + cleanup；SSA 版本按相对顺序压缩，"Released N names, P%, removed H holes"，默认定义占位不释放；TODO_remove_unused_locals）。GCC 复用已释放的版本号（free list），移植未复用——夹具上 N/H 一致，因为版本号差异只在被释放的名字之间 |
| IPA 阶段 | 完成子集（2026-11-08）：`opt/ipa.rkt`（ipa-fnsummary 的 size 模型：estimate_num_insns + eliminated_by_inlining_prob + uninlined 开销，无谓词；inline into all callers 的决策 growth_positive_p / check_callers / can_remove_node_now_p；被完全内联的 static 函数移出单元；ipa_discover_variable_flags 的 readonly 发现）、`opt/inline.rkt`（expand_call_inline：split_block、按序复制块与边、SSA 名重映射、参数替换、返回变量 `D.N` 与 `lhs = retvar`、callee 局部变量复制、cleanup + update_ssa（`ssa.rkt update-ssa-vars`：只重命名新变量，不匿名化））。未做：inline 声明函数的小函数路径、IPA pure-const / modref 传播、profile 传播、cdtor / ICF / devirt / IPA-CP / SRA |
| fixup_cfg3 … dce2 | 完成（2026-11-08）：fixup_cfg3、adjust_alignment（恒等）、ccp2（ccp 的 nonzero_p：≥15 输出 "Global Exported: … [irange] …" 的位掩码范围；readonly static 的初始值折叠与 `*&"str"` 字节折叠）、objsz1（恒等）、waccess2（不比较：pointer_query 计数器）、rebuild_frequencies1（≥14，"Profile is consistent"）、backprop、phiprop2 / phiprop（恒等）、forwprop2、alias（≥13 求解器行；12 排除）、retslot、fre3、mergephi2、dse2、dce2（remove_unused_locals 仅 ≥15）。修复：merge_blocks / compact_blocks 未改写 PHI 参数的前趋编号 |
| stdarg … sra | 完成（2026-11-08）：stdarg（恒等；gcc 12 的 TODO_remove_unused_locals 在 pass 开始处）、cdce（恒等）、cselim（只做 loop_optimizer_init (LOOPS_NORMAL) 的 latch 重建，struct.c 的 bb 10；条件存储消除未移植）、copyprop1 / ifcombine / mergephi3 / phiopt2（恒等）、ch2（`opt/ch.rkt`：should_duplicate_loop_header_p 的 15 版（不变量 / 静态分类、ch_win / ch_possible_zero_cost、"复制以得到 do-while"）与 12 版（指令上限、IV 分类）、do_while_loop_p、SEME 区域复制（split_edge_bb_loc 定位、PHI 复制为新名字、入口边重定向与 flush_pending_stmts、add_phi_args_after_copy）、≥15 的 update_profile_after_ch（静态出口：复制的条件折叠为常量、update_bb_profile_for_threading 重算原头块边概率）、≤14 同时拆 preheader 与 latch 边、按名字表的增量 update_ssa（def/use 站点、IDF 的支配裁剪与 prune_unused_phi_nodes、支配树重写，dump "SSA replacement table … Number of blocks to update"）、复制区域的 VN 子集（单参数 PHI 的拷贝传播、条件折叠与操作数规范化）、TODO_cleanup_cfg）、cplxlower1 / bitintlower1（≥14）/ sra（恒等）。修复：merge_blocks 丢失被合并块后继边的概率；replace_uses_by 现在做 fold_stmt 的操作数顺序规范化；forwarder 的"单前驱单后继留给合并"只属 GCC 16（40c037adb36），12/15 不适用；split_edge 的新块计数取边计数 |
| dom2 | 完成（2026-11-08）：`opt/irange.rkt`（GCC 15 irange：子区间 + 显式位掩码，union / intersect / invert / set_range_from_bitmask / update_bitmask 及其 changed 语义，按 GCC 格式打印；ccp2 的 Global Exported 改用它）、`opt/range-info.rkt`（SSA_NAME_RANGE_INFO：set_range_info 的交集与"变了才打印"，duplicate_ssa_name 复制，gimple_range_global）、`opt/bit-value.rkt`（从 ccp.rkt 抽出的 bit_value_unop / binop）、`opt/range-op.rkt`（加减乘、取负、取反、类型转换、六种比较、按位与或异或、min/max 的 fold_range / op1_range / op2_range，wi_fold_in_parts、value_range_with_overflow、update_known_bitmask）、`opt/ranger.rkt`（gimple_ranger + ranger_cache + GORI：range_of_expr / on_entry / on_exit / on_edge / range_of_stmt、prefill_stmt_dependencies、全局表与 temporal 过期判定、range_from_dom / resolve_dom / propagate_cache、exports / def chain / may_recompute_p、条件与 switch 出边范围、compute_operand_range 与逻辑 && / \|\| 组合、export_global_ranges）、`opt/dom.rkt`（pass_dominator：record_edge_info 的条件等价与 derive_equivalences、const_and_copies 与可用表达式表的作用域栈、cprop_into_stmt（SSA_NAME_VALUE 或 ranger 单值，BIV 不传播）、record_equivalences_from_phis、冗余计算 / 冗余存储、fold_cond、前向线程化 thread_across_edge / thread_through_normal_block / thread_around_empty_blocks 的语句计数（struct.c 的 "threading bb 5 kills 2 stmts / up to 17 stmts"）与 cancel_invalid_paths（basic.c 的 latch 线程被取消；4 夹具上无线程留存，已确认）、loop_optimizer_init 的 "Created preheader block"）。gcc-12 的 DOM 用 EVRP 而非 ranger、不输出范围；移植两版共用 ranger，只在 ≥15 打印。未做：关系 oracle、推断范围 oracle（解引用后非空）、path ranger、线程化的 CFG 更新（遇到留存的线程直接报错）、test_for_singularity、可用表达式的别名遍历、frange / prange |
| copyprop2 … fix_loops | 完成（2026-11-08）：`opt/copyprop.rkt`（pass_copy_prop：stmt_may_generate_copy、copy-of 格的 visit_assignment（≥13 gimple_fold_stmt_to_constant_1，12 只看 rhs1）/ visit_phi / 条件，substitute_and_fold 的 PHI 与拷贝删除、use 替换、后继 PHI 常量；copyprop1 也改用它）、`opt/reassoc.rkt`（init_reassoc 的 rank（默认定义 3、4…，块 ++rank<<16，PHI 的循环偏置只在 reassoc2）、break_up_subtract 的语句编号、后支配树逆序遍历、linearize_expr_tree / linearize_expr、sort_by_operand_rank、常量合并与 eliminate_using_constants、swap_ops_for_binary_stmt、串行 rewrite_expr_tree（改变的内层语句取新 SSA 名，find_insert_point 定位）、无用已访问语句的删除与释放）、SSA 名空闲表（`state.rkt`：make_ssa_name 先取最近释放的版本，pass 结束 flush，release_ssa 清空；`passes.rkt run-pass` 把未登记的释放按降序入队——struct.c 的 reassoc1 因此得到 `_10`）、sink1（loop_optimizer_init + `cfg.rkt split-edges-for-insertion`：关键边与控制语句出边，switch 源边在新块建 case 标号 `<L9>`）、lim2（只有 LOOPS_NORMAL 规范化，ccp.c 的 "Created preheader block"）、dce3 / forwprop3 / ccp3 / dse3 / dce4（复用）、phiopt3 / pow（gcc-12 为 sincos）/ laddress / walloca2 / fix_loops（恒等）。未做：reassoc 的 range test、undistribute、加法转乘法、并行重写、减法拆分；sink 的语句下沉；lim 的不变量外提 |
| loop … copyprop3 | 完成（2026-11-08）：pass 级 gate（`passes.rkt` 的 pass 条目带 gate；gate 为假的函数不运行、不出 dump）；`opt/loop-pipeline.rkt`（gate_loop 记录 loop-pipeline 标志，子 pass 与 no_loop 按它分流；loopinit = LOOPS_NORMAL + rewrite_into_loop_closed_ssa：find_uses_to_rename、按定义循环排序、compute_live_loop_exits、add_exit_phi，多出口时 TODO_update_ssa 插 PHI；loops-state 置 preheaders / simple-latches / lcssa / scev）；`opt/update-ssa.rkt`（从 ch.rkt 抽出的增量 update_ssa，替换表按版本序输出，支持 TODO_update_ssa_no_phi）；`cfg.rkt` 的自然循环发现（从 loops.rkt 移入）与 tree_forwarder_block_p 的 current_loops 部分（保护循环头、按 loops-state 保护 simple latch / preheader），SCEV 活动时 cleanup 不压缩块号；`opt/generic-fold.rkt`（fold_convert、const_binop、操作数规范顺序、两次转换、(A±C1)±C2、A-C→A+-C、fold_plusminus_mult_expr、(A*C1)*C2）；`opt/scev.rkt`（chrec 代数含 12/15 分叉、scev_dfs、interpret_rhs_expr、instantiate_scev / resolve_mixers、compute_overall_effect_of_inner_loop、chrec_apply（≥13 的 {a,+,a}(x-1)→a*x 与无符号增量）、chrec_evaluate 二项式、number_of_iterations_exit / cond / lt / le（单位步长）、bound_difference 与入口条件细化、expand_simple_operations、expression_expensive_p、find_loop_niter / loop_niter_by_eval）；`opt/sccp.rkt`（final_value_replacement_loop、force_gimple_operand、≥13 常量直接 replace_uses_by）；cddce2（复用 dce；释放顺序改为 GCC 的支配树 BFS 逆序 + 块内逆序 + PHI，ivcanon 的 ivtmp 版本因此对齐）；`opt/ivcanon.rkt`（create_canonical_iv / create_iv）；copyprop3（LCSSA 下不跨出口边传播）。harness 的规范化不再把替换表说明行里的 `O_1` 当 SSA 名。未做：peeled chrec、内层循环 PHI、number_of_iterations_ne / 非单位步长、scev_probably_wraps_p 的迭代上界推理、estimate_numbers_of_iterations |
| cunroll | 完成（2026-11-08）：`opt/cunroll.rkt`（tree_unroll_loops_completely 的 UL_NO_GROWTH 路径：迭代次数（新增 number_of_iterations_ne）、出口界的 max_loop_iterations、tree_estimate_loop_size（constant_after_peeling）与 estimated_unrolled_size 的 12 / 15 两种公式、≥13 的 scale_loop_profile、duplicate_loop_body_to_header_edge（get_loop_body_in_dom_order、copy_bbs、特殊边重定向的 12 / 15 顺序、copy_phi_node_args 与 flush_pending_stmts、DLTHE_FLAG_UPDATE_FREQ | COMPLETTE_PEEL 的 scale_act / scale_main）、force_edge_cold、最后一次迭代的条件折叠、remove_exits_and_undefined_stmts 的出口界、unloop 的 __builtin_unreachable 块、remove_path（拆边后删除新块）、update_ssa、cleanup）。随之修正：GCfg 新增 last-bb（last_basic_block 在 compact 前不回退）；gimple_merge_blocks 的同循环取较大计数；cleanup_control_expr_graph 把被删边的概率加到保留边；GCC 12 ch 的 gimple_duplicate_sese_region 计数缩放；replace_uses_by 之后的 fold_stmt（不跟随 SSA 边：常量折叠、A - CST → A + -CST）；SSA 空闲表登记 pass 内新建又删除的名字与 cleanup 的释放（merge 的 PHI、删块），ch2 的 VN 按 to_remove 逆序释放 |
| ivopts / lim4 / loopdone / no_loop | 完成（2026-11-08）：`opt/ivopts.rkt`（tree_ssa_iv_optimize_loop 全流程：find_bivs / find_givs / mark_bivs、alloc_iv 的 12（只规范化地址）/ 15（经无符号类型的仿射组合）两版、interesting uses 与 split_address_groups、strip_offset（12）/ split_constant_offset（15）、候选生成与 important 集、force_expr_to_var_cost、get_computation_aff_1、get_address_cost、determine_group_iv_cost_cond 的 may_eliminate_iv / cand_value_at / iv_elimination_compare_lt、寄存器压力、iv_ca 的 extend / narrow / prune / replace 搜索、create_iv（基值 force_gimple_operand 命名）、create_mem_ref 子集、adjust_iv_update_pos、rewrite_use_compare、release_defs_bitset 的释放序）、`opt/tree-affine.rkt`（tree-affine.cc）、`opt/target-costs.rkt`（aarch64 apple-m1 代价：expmed 代价表与 mult_by_coeff_cost 按源码移植（`opt/expmed.rkt`、`opt/aarch64-rtx-costs.rkt`，2026-11-08），其余为 --param avg-loop-niter=1 实测，未测的代价报错）；loopdone 的 clean_up_loop_closed_phi 与 cleanup；no_loop 的 gate。随之修正：unsigned_type_for / signed_type_for 返回无名整型（打印 unsigned long / signed int）；TARGET_MEM_REF 与指针常量（-12B）的打印；pass 新建的局部变量（gimple_add_tmp_var）；FRE 与 ch2 区域 VN 的 vn_top 临时名占用编号（ivtmp.N 对齐） |
| veclower21 … optimized | 完成（2026-11-08）：全部阶段对齐（o1-test 1104/1104，6 夹具；第 5 个夹具 `thread.c`：thr 让 dom2 经同一块做 3 条线程，覆盖模板块复制；thr_join 做经 joiner 块的线程，并触发 sink1 的语句下沉）。o1-test 自 2026-11-08 起按原样比较 SSA 版本号（只重排 D.N）；为此修正了 into-SSA 的使用顺序：VUSE 先于实际操作数（finalize_ssa_uses 把 VUSE 放在使用链表首位，.MEM 的默认定义先编号）。`opt/switchlower.rkt`（pass_lower_switch）、crited1、waccess3、optimized（含 cleanup_dead_labels）、modref2 的 Past summary、ccp 的 gimple_simplify 折叠、strlen1 的 loop_optimizer_init；forwprop4：match.pd 连续转换合并与 (A±C1)±C2 穿过 nop_convert，genmatch 物化中间结果；sink2：sink_code_in_bb 的死语句删除；dom3：hybrid_jt_simplifier 的 path range query（`ranger.rkt` rg-path-range-of-cond）、PROP_loop_opts_done 下的 cancel_invalid_paths、`opt/threadupdate.rkt`（fwd_jt_path_registry::update_cfg：mark_threaded_blocks、thread_block_1、块复制、compute_path_counts / update_profile、边重定向），cleanup_tree_cfg 在 cleanup_control_flow_pre 之后运行 update_ssa。`thread.c`：模板块复制（GCC hash_table 槽序决定哪条路径的副本是模板）、update_ssa 的替换集合与待释放名（release_ssa_name_after_update_ssa，按版本号释放）；`opt/sreal.rkt` 的 to_nearest_int 舍入位修正（原先从不进位，GCC ≥14 的计数缩放受影响）。sink：`opt/sink.rkt` 移植 statement_sink_location / select_best_block（12、15 两版）与 sink_common_stores_to_bb（第 6 个夹具 `sink.c`；它也是第一个落空返回的 void 函数，import 把 end-locus 保留为位置而非引用列表）；modref2：早期摘要无用时按 IPA 分析（跳过调用）判断 Past summary 是否存在。thread.c 的 thr_loop：thread_through_loop_header 的判定与失败取消（dom2 / dom3 的 may_peel_loop_headers 参数），ivopts 中保留的 biv 对应的 PHI 用途不重写；版本差异：loop-closed SSA 在 ≥13 才包含虚拟操作数，≥13 的 DCE 在 loop-closed SSA 下保留退化虚拟 PHI。循环迭代上界（2026-11-08）：`opt/loop-bounds.rkt`（nb_iterations_upper_bound / likely / estimate，跨 pass 保存、只降不升）与 `opt/niter-bounds.rkt`（estimate_numbers_of_iterations：出口记录、未定义行为推断（数组下标、有符号 IV、指针算术）、body walk、最后一次迭代降一），在 profile_estimate、ch2（≥14，含复制后的 Peeled all / likely exits 调整）、ivcanon、cunroll 计算；scev 的 simple_iv 与 ivopts 的 alloc_iv 用 iv_can_overflow_p；ivopts 的 avg_loop_niter 用估计值。核对：6 夹具 × 2 版本的 TDF_DETAILS 估计轨迹逐行一致（`opt/generic-fold.rkt` 补了 fold_binary 的 extract_muldiv（(x + C1) * C2 分配律等，带 GCC 的递归深度 3）与 gcc ≥15 的 match.pd 规则 (A * B) + (-C) -> (B - C/A) * A：gcc 12 得 x * 12 + -12，gcc 15 折回 (x + -1) * 12），gcc 15 每个 pass 开头 dump 的 `;; upper_bound / likely_upper_bound / estimate` 50 处一致，ivopts 的 Overflowness 与 GCC 一致。未移植：循环头剥离变换 |

profile_estimate 移植记录：

- 预测的记录顺序决定 dump 顺序与去重结果（`prune_predictions_for_bb` 按出现顺序找 single edge / edge pair duplicate），所以 `tree_bb_level_predictions` → `predict_loops`（内层先）→ 逐块 `tree_estimate_probability_bb` 的顺序与 GCC 一致，PHI 级别的 `expr_expected_value` 只做常量 PHI 子集。
- 频率传播用 `opt/sreal.rkt` 逐位复刻 GCC sreal（31 位有效数、归一化舍入、`shift_right` 舍入），计数才能逐个相等：如 bb 频率 1/(1−0.9091) 的 11.0011005… 与 `freq_max = 2^30 / max` 后的 97603128 / 976138696。
- `split-edge` 建 preheader / latch 块时新边概率恒为 always，块放置遵循 `split_edge_bb_loc`（struct.c 的 latch 块 bb 10 排在 bb 3 之后）。
- 夹具 `calls.c` 的 `use` 函数：bb 5 的 `twice` 调用不触发 call 启发式，因为 `twice` 在之前已被 local-pure-const1 判定为 const（函数按 callee-first 顺序完整跑完 early 序列）；这是把 local-pure-const1 一并移植的原因。

fre1 移植记录：

- -O1 下 `pass_fre` 不迭代（`iterate_p = may_iterate && optimize > 1`），因此是 `do_rpo_vn_1 (iterate=false, eliminate=true)`：`rev_post_order_and_mark_dfs_back_seme` 的 SCC 连续 RPO（含顶层 SCC 区间 → `max_rpo`）、RPO 序工作表、`process_bb` 内联 `eliminate_stmt`、`rpo_elim` 的可用性链表（值 → (块 . leader)）与 `dominated_by_p_w_unex` 的 exec-idom 链。
- -O1 没有 `-fstrict-aliasing`：所有 alias set 为 0，预言机的 TBAA 分支不走；没有 points-to（ealias 未移植）时指针解引用对取址变量保守地 may-alias，与 GCC 无 PTR_INFO 时一致。夹具中 `_11 = *p_18(D)` 的 store→load 转发靠同基址 `p_18` 的偏移区间判别（`MEM[p + 4]` 与 `*p` 不重叠），不需要 PTA。
- 引用键 = `copy_reference_ops_from_ref` 的操作数记录列表（SSA 操作数取值、地址经 `p = &x` / `p = q p+ C` 定义前推、`&a.b` 折叠），相等按 `vn_reference_eq (lexical=false)` 的偏移合并比较；表按 vuse 版本分桶线性比较。
- 未移植：迭代驱动与回退、表达式插入（needs_insertion）、`visit_nary_op` 的转换/截断/BIT_AND 载入/BIT_FIELD_REF/取反/移位特例、`lookup_3` 的部分定义与常量内存折叠、modref 摘要、跨块 PHI 等价（带控制条件的 `vn_phi_eq`）、value id。gcc-12 差异（`update_exec_idom`、PHI 前驱重排 `seen_nonconstant`）未分叉，夹具未触发。

forwprop1 移植记录：

- pass 内部用 `mfn`（gcfg→mfn→gcfg）：GCC 的 gsi 游标 + immediate-use 风格算法直接移植；GCfg 仍是 pass 之间的格式，CFG 结构（块/边）不经 mfn 改动。
- 版本分叉：gcc ≥ 13 才有 EDGE_EXECUTABLE 可达性跳块与 `find_taken_edge` 标边；gcc ≥ 14 才有 `simple_dce_from_worklist` 与 `to_remove_defs`（之前只删排队语句）。
- 夹具触发的效果：拷贝格传播（`n.0_16 = n_24` 等）、`fold_stmt` 的交换律操作数规范化（`r_13 + _7` → `_7 + r_13`，依 `tree_swap_operands_p` 的 SSA 版本号）、`p+ 4` 传入解引用（`*_9` → `MEM[(int *)p_18(D) + 4B]`，`forward_propagate_addr_expr`）、match.pd 两条规则串联 `-(A + 1)` → `-1 - A` → `~A`。
- match.pd 只移植了 simplify.rkt 头部列出的规则；结果的内层运算只在 forwprop 中物化为新语句（其余调用方要求化为值）。`combine_cond_expr_cond` 只覆盖常量、比较结果与 0/1 的比较、布尔转换与常量的比较。未移植：复数/向量/CONSTRUCTOR 改写、聚合拷贝/清零传播与 DSE、builtin 调用简化、rotate/ctz/长乘法识别、`__builtin_unreachable`、`get_addr_base_and_unit_offset` 的 valueize 变体。

ccp1 移植记录：

- 引擎按 trunk 实现，三处按 GCC 版本分叉：gcc ≤ 12 用双工作表（`cfg_blocks_back`/`ssa_edge_worklist_back`，r13-5077 去掉）；gcc ≥ 13 的 `set_lattice_value` 对"常量 → 拷贝"不做 meet（r13-3875 "Restore CCP copy propagation"，这决定 `_5 = s_1; return _5;` 是否被折成 `return s_1;`）；gcc ≥ 14 的 finalize 用 `simple_dce_from_worklist`（r14-402），之前只删排队的语句。
- 拷贝传播来源：VARYING 的 SSA 操作数以"值 = 该 SSA 名、mask = -1 的 CONSTANT"进入格（`get_value_for_expr`、`evaluate_stmt` 末尾），finalize 时 `get_constant_value` 把它当作可替换值。
- cfg.rkt 为 SSA 之后的 cleanup 补了两处：`remove_edge` 同步删 PHI 实参（与 preds 一样 unordered_remove），`merge_blocks` 把 B 的单实参 PHI 用 `replace_uses_by` 传播掉。forwarder 删除在 dest 有 PHI 时的实参复制仍未做。
- 未移植：`evaluate_stmt` 的 builtin 分支（malloc/alloca/assume_aligned/bswap）、nonzero-bits/range info、ipa-cp 参数位、`&DECL` 以外的指针对齐（且 dump 无 DECL_ALIGN，用对象 TYPE_ALIGN 代替，与 GCC 的局部变量对齐提升有差）、`fold_stmt` 的 `follow_single_use_edges` 与 match.pd 恒等式、`fold_const_aggregate_ref`。插件未导出 `DECL_BUILT_IN_CLASS`，builtin 判定按 `__builtin_` 前缀。

源码级逻辑对齐审计（2026-11-08）：

- 范围：sink、update_ssa / LCSSA / DCE / CFG cleanup、jump threading（threadedge / threadupdate / dom）、循环迭代界（niter / scev / ivcanon / cunroll / profile 触发点）、GENERIC 折叠（fold-const / match.pd）。逐函数对照 GCC 12.5 / 13.3 / 14.2 / 15.2 源码；版本门限按源码定位到具体主版本。
- 修正与文档化的条目见 beta 上 2026-11-08 的 FIX 提交；未移植项记在各模块头部 "Not ported"。
- 新夹具 `audit.c`（兄弟循环、noreturn/cold 出口、结构尾数组、循环内自递归、未用调用结果）只比较 ivopts 之前的阶段（`o1-test.rkt` 的 `fixture-stop`，ivopts 以恒等运行）。夹具暴露的未移植处：
  1. （已做，2026-11-08）ivopts 的自增地址候选：aarch64.h 把 `USE_{LOAD,STORE}_{PRE,POST}_{INCREMENT,DECREMENT}` 定义为 0（12.5 与 15.2），`add_autoinc_candidates` 不产生候选；目标代价：expmed.cc 的 `init_expmed` 代价表、`synth_mult` / `choose_mult_variant` / `mult_by_coeff_cost` 按源码移植，`alg_hash` 作为显式状态（GS-globals `'alg-hash`）传递，aarch64_rtx_costs 的标量整数子集与 apple-m1 的 tuning（12.5：darwin 补丁的 cortexa73_tunings / cortexa57_extra_costs；15.2：generic_armv8_a_tunings / cortexa76_extra_costs + CHEAP_SHIFT_EXTEND）。对照 `gccast-plugin/oracle/expmed.sh`（GCC 插件直接调用 `mult_by_coeff_cost` 等）逐项一致（每版 39446 项，含 4000 次共享 alg_hash 的调用序列与其终态）。未建模：先编译函数的 RTL 展开对 `alg_hash` 的写入。`rewrite_use_nonlinear_expr` 的重算分支、`create_mem_ref` 的 `addr_to_parts`（move_pointer_to_base / most_expensive_mult_to_index / add_to_parts）与无效地址的逐步简化、`release_defs_bitset` 的逐轮降序删除（含 PHI）均已按源码移植（2026-11-10）；随之修正：force_gimple_operand 每层先剥 useless 类型转换、新赋值经 maybe_fold_stmt（操作数规范序）；`force_expr_to_var_cost` 首次调用的 "test_var" 占一个临时名编号；ch2 区域 VN 的 `eliminate_avail` 在 GCC ≥ 14 才回退到区域外定义的值（12.5 / 13 保留该单参数 PHI，由 CFG cleanup 合并时释放）。audit.c 现比较到 slsr 之前（ivopts、lim4、loopdone … reassoc2 两版对齐）；其后未移植：slsr（gimple-ssa-strength-reduction.cc）；
  1b. （已做，2026-11-10）slsr：`opt/slsr.rkt` 按源码移植 gimple-ssa-strength-reduction.cc（12.5 / 15.2）：支配树顺序（子节点按 RPO）的候选发现与选基，REF 链 / 已知步长 / SSA 名步长三类替换（增量统计、lowest_cost_path / total_savings、初始化语句插入、replace_one_candidate），PHI 隐藏基址的补偿代码（create_phi_basis、边上插入、gsi_commit_edge_inserts 的 gimple_find_edge_insert_loc），GCC 15 的 simple_dce_from_worklist；下标运算 GCC ≤ 13 为 widest_int、≥ 14 为 offset_int；代价经 target-costs.rkt（expmed）；optimize_bb_for_speed_p 按 maybe_hot_bb_p（块计数、函数频率）。随之：MEM_REF / TARGET_MEM_REF 打印按 dump_mem_ref（括号内为偏移量的指针类型，大小不同时加 `<type>`）；get_ref_base_and_extent 的 COMPONENT_REF 在变下标数组之后按"是否最后一个字段"调整 maxsize（字段按 uid 比较）。新夹具 `slsr.c`（8 函数）两版全阶段对齐，GCC 的 slsr 改写其中 6 个；slsr 换成恒等时这 6 个在两版均失败。audit.c 的截断点曾移到 ccp4：CCP 未读取 DOM 导出的值域信息，死复制 `_28 = _42` 被当作复制值删除。
  1c. （已做，2026-11-11）CCP 读取值域信息：get_default_value（参数默认定义）与 evaluate_stmt 末尾按 get_nonzero_bits（值域 bitmask 的 value | mask；12.5 与 15.2 同码）把结果收紧为 CONSTANT {0, extend_mask}，有值域的名字不再走"复制值"分支。audit.c 两版全流水线对齐（15.2.0 99 阶段、12.5.0 91 阶段），fixture-stop 清空。
  1d. （已做，2026-11-11）VN 的类型相容：vn_nary_op_eq / vn_phi_eq 用 types_compatible_p 比较类型，哈希只含操作码与操作数（12.5 与 15.2 同码）；本端的键改为类型相容类（tree.rkt type-compat-class：整数按 mode / 精度 / 符号 / bool 性，浮点按 mode，指针按 mode 与是否函数指针，复数递归，聚合按 TYPE_CANONICAL，其余按 main variant），INTEGER_CST 操作数按值（tree_int_cst_equal）。`(sizetype) i` 与 `(long unsigned int) i` 由此在 fre1 合并。slsr.c 增加 t7（指针下标，GCC 的 slsr 也改写它）；键恢复为 main variant 时两版 t7 在 fre1 失败。未移植（报错）：需要拆边的边上插入、build_aligned_type、SSA_NAME_PTR_INFO 的指针对齐；
  1e. （已做，2026-11-11）match.pd 的 fold_plusminus_mult 组（12.5 与 15.2 同码）：`(A * C) +- (B * C) -> (A +- B) * C`（两个 mult 带 `:cs`：二者都单用时内层运算可建新语句，只有一个单用时内层须化为值，都不单用时按 `mult!` 要求整体化为值）、`A +- A * C -> A * (1 +- C)`、`A * C +- A -> A * (C +- 1)`，以及 GCC ≥ 15.1 的 `(A * B) + (-C) -> (B - C/A) * A`（12.5、13.x、14.x 的 match.pd 无此条）。`:c` 变体按 genmatch 的笛卡尔积顺序尝试，条件或内层构建失败落到下一变体；tree_expr_nonzero_p / expr_not_equal_to 读全局值域（gimple_range_global 与 nonzero bits）。genmatch 的内层结果在 forwprop（有状态盒）中物化为插在原语句之前的新语句（gimple_build + maybe_push_res_to_seq，物化钩子扩到二元运算）；其余调用方（CCP、VN、copyprop）只接受值结果。随之修正：GCC 12 的 ccp_finalize 只经 set_nonzero_bits 记录 mask | value，值域保持 [TYPE_MIN, TYPE_MAX]（原先按 GCC 13 起的 mask/value 位掩码收紧了上下界，f11 在 12.5 的 forwprop2 提前因式分解）；sink 的 `first_dom_son (CDI_DOMINATORS, bb) == NULL` 不计 EXIT（calculate_dominance_info 用 FOR_EACH_BB_FN 连父节点），单块函数直接 earlyout、不删死语句。新夹具 `factor.c`（16 函数）两版全阶段对齐（12.5.0 81 阶段、15.2.0 89 阶段）；分别撤掉四处改动时：规则 → 两版 forwprop1 11 个函数失败（另有 ccp1 的 f10，经 gimple_fold_stmt_to_constant 的值路径）；GCC 15 规则 → 15.2 forwprop1 的 f8 / f12 / f15 失败；CCP 导出 → 12.5 forwprop2 的 f11；sink → 12.5 sink1 的 f11。探针暴露、未移植：VN visit_nary_op 的 `([-]a) * ([-])b` 与 `v = a * b` 匹配为 `-v`（12.5 / 15.2 都有）；reassoc 的减法拆分与 repropagate_negates（无符号 `(y - z) * x` 在 reassoc1 留下死的 `-z`）；
  1zb. （已做，2026-11-13）LIM fill_always_executed_in 的版本门控、create_preheader 的块位置、SCEV 的迭代次数递归，新夹具 `aexec.c`（2 函数）两版全阶段对齐（12.5.0 91 阶段、15.2.0 99 阶段）。(1) `lim.rkt` 原对 GCC ≥ 15 采用 PR tree-optimization/123061 的内层先遍历（只在块属于本循环或立即嵌套且已总执行的循环时更新）；该修复 2026-01-07 才进入 14.4.0 / 15.3.0 / 16.1.0，15.2.0 的 fill_always_executed_in_1 与 12.5.0 源码相同（外层先，头块已设的循环跳过）。改为所有版本外层先，头注释注明 PR123061 未模型化。其余 LIM 门控按 tag 源码核对一致：returns_twice ≥ 13（12.5 无 ECF_RETURNS_TWICE），移位 / 比较 / COND_EXPR 代价 ≥ 14，`bool != 0` 复用 ≥ 15。ae1：内层循环的 else 块（含 `t = a / d` 与 break）支配外层 latch 而不支配内层 latch；外层先时该块记为总在 loop 1 中执行，可能陷入的除法移出两层循环（GCC 12.5 / 15.2 的 lim2-details 都是 "Moving statement ... (cost 20) out of loop 1"），内层先时该块无记录、除法不动。(2) create_preheader（cfgloopmanip.cc，12.5 与 15.2 同码）：latch 边为 EDGE_FALLTHRU 时，新前置块 move_block_after 到入口边的源块之后（one_succ_pred 或前置块唯一前驱的源）。`loops.rkt` normalize-loops 原只做 split_edge（split_edge_bb_loc 在 dest 的前一块不连到 dest 时放在其后）；ae1 的 profile_estimate 中 9→3 的前置块 GCC 在 bb 9 之后，本端原在 bb 2 之后。(3) `scev.rkt` number-of-latch-executions：scev-probably-wraps? 用迭代次数近似 loop_exits_before_overflow（niter-bounds.rkt 头注释已列），分析出口 IV 时 chrec_convert → convert_affine_scev → scev-probably-wraps? 会再次请求同一循环的次数，原实现无限递归（ae2 的 ivopts 处理 loop 1 时，两版都挂起）；GCC 中该环由 estimate_numbers_of_iterations 的 estimate_state 截断（已在估计的循环直接返回）。改为计算前先记 chrec_dont_know，嵌套请求得到 dont_know（视为可能回绕）。ae2 来自 PR123061 的测试 ssa-lim-26.c 去掉 `__restrict`（有 restrict 时 GCC 用内存引用分析把 `*a`、`p[i]` 移出循环，本端未移植该分析，lim2 起不对齐）。变异：恢复内层先 → ae1 lim2 两版失败；前置块不移动 → ae1 profile_estimate 两版失败；去掉递归截断 → ae2 两版挂起（o1-test 表现为不结束，不是失败）。另记（未修）：带 `__restrict` 的 ae2 在 lim2 不对齐（LIM 内存引用分析未移植）；`s += q[j] + a / b` 形状的双层循环在 15.2 dom2 少一行 "Global Exported: _7 = [irange] int [-2147483647, +INF]"（未查）。
  1za. （已做，2026-11-13）domord2.c（d4）lim2 与 forwprop4 的差异，两项都已修，fixture-stop 取消，d4 两版全阶段对齐（12.5.0 91 阶段、15.2.0 99 阶段）。(1) forwprop4（两版）：GCC 把 `k_10 = k_24 + 1; j_11 = j_23 + 1; if (k_10 != j_11)` 改写为 `if (j_23 != k_24)`，来自 match.pd 的 "X op Z cmp Y op Z" 一组（12.5:1999-2066 / 15.2:2725-2800）。`simplify.rkt` 新增 common-operand-rules，按文件顺序：(lt le ge gt) 两边都是 `plus:c` 且有公共操作数 → 比较另两个操作数（整型、溢出未定义）；(eq ne minus) 同形（整型，溢出未定义或回绕）；GCC 15 的 (eq ne) `A p+ B` 与 `A p+ C` → B 与 C；`minus` 公共减数 → (op X Y)，公共被减数 → (op Y X)（同样的溢出条件）；pointer_diff 公共减数 / 被减数，比较时不限溢出，`minus` 时在差的类型溢出未定义时成为 pointer_diff。可交换变体按 genmatch：左操作数的两种顺序在外层，原顺序在前；公共操作数按 operand_equal_p 比较。在 simplify-step 中位于 `x - x` / `x & x` 之后、comparison-rules 之前。未移植：GCC 15 无符号且常量为符号位时的 `X + C < Y + C`、pointer_diff (A p+ B, A p+ C)、其后的 `X + Y < Y` / `X - Y < X`。(2) lim2（15.2）：GCC 打印 "Assume loop 2 / 3 / 2 to be finite"，本端少第一行。原因是 fill_always_executed_in_1 的工作表按 first_dom_son 顺序压栈：插件（PLUGIN_PASS_EXECUTION，打印每个 pass 入口的 dom_info_available_p 与各块的 first_dom_son / next_dom_son）实测 12.5 与 15.2 在 lim2 入口 CDI_DOMINATORS 可用（d4 中由 pow pass 新算，laddress 不改 CFG），loop_optimizer_init 的 split_edge（前置块 9 / 10 / 11、latch 块 12 / 13 / 14）就地更新支配树：新块成为 src 的最新子节点；dest 的直接支配者原为 src，且 dest 支配其余前驱时，改为新块。块 3 的子节点 GCC 为 [14 4]；本端在规范化之后重新计算支配树，得到 [4 14]，先弹出 14（仍在 loop 2 内），之后只离开 loop 2 与 loop 3 各一次（2 行）；GCC 先弹出 4（离开 loop 2），loop 3 走完后才弹出 latch 块 14（离开 loop 3，当前内层循环回到 loop 2），再弹出 6（再次离开 loop 2），共 3 行。`cfg.rkt` 新增 domtrack-split-edge，`loops.rkt` 新增 normalize-loops/dom（以入口处新算的支配树为起点）；`lim.rkt` 的 lim2 用它给出的子节点顺序（lim4 不变）。GCC 12 的 finite_loop_p 不打印该行，故 12.5 不可观测。变异：关闭 common-operand-rules → d4 forwprop4 两版失败（12.5 13 阶段、15.2 14 阶段）；lim2 用新算的支配树 / split_edge 不更新 dest 的直接支配者 / 新块作为最旧子节点 → 15.2 lim2 失败。不可观测：可交换变体只取原顺序（d4 的公共操作数在两边都是第二个操作数）、minus 与 pointer_diff 各形式。待查：`lim.rkt` 对 GCC ≥ 15 采用 "内层循环先、只在立即嵌套循环中更新"，这是 PR tree-optimization/123061 的修复（2026-01-07，进入 14.4.0 / 15.3.0 / 16.1.0，15.2.0 不含；15.2.0 源码的 fill_always_executed_in_1 与 12.5.0 完全相同）。gcc-15（Homebrew 15.2.0_1）对其测试用例 ssa-lim-26.c 的 lim2-details 输出与 gcc-12 相同（"BB 5 / 4 / 3 is always executed in loop 1"，无 loop 2 的行），即 15.2 为外层先；本端的版本门控与参考版本不符，见 1zb。
  1z. （已做，2026-11-13）CFG 清理后的支配树子节点顺序（12.5 与 15.2 同码；只影响 GCC ≥ 13 的 update_ssa 遍历——GCC 12 的 dom_walker 按 RPO 排序子节点）：GCC 的支配树是 et-forest 节点，et_set_father 把节点挂为父节点的最新子节点，first_dom_son / next_dom_son 从最新的开始；无 RPO 的 dom_walker 按此顺序压栈、后进先出，故按挂接顺序（最早的先）访问。cleanup_tree_cfg_noloop 在 cleanup_control_flow_pre 之后计算支配树（该阶段一有改动就释放支配信息；CCP 等在清理前已释放），然后 cleanup_tree_cfg_bb 中 remove_forwarder_block（目标块 set_immediate_dominator 到 bbdom / 最近公共支配者，再删去转发块）与 merge_blocks（redirect_immediate_dominators：B 的子节点依次成为 A 的最新子节点，再删 B）就地更新。cfg.rkt 的 cleanup-tree-cfg 按此维护子节点顺序（domtrack；改动的块循环中 cleanup_control_flow_bb 改了边——GCC 的 remove_edge_and_dominated_blocks / iterate_fix_dominators——时放弃），经 compact_blocks 重编号后记入函数的 'dom-sons；每个 pass 开始时清空。地址 TODO 的 update_ssa 遍历按它访问（ssa.rkt update-ssa-vars #:dom-sons；记录与实际支配树不一致时按新算的支配树；construct.rkt 的 child-order 可为过程）。新夹具 `domord.c`（3 函数）两版全阶段对齐（12.5.0 91 阶段、15.2.0 99 阶段）：d1 双层循环、内层初值为常量，ccp1 删去转发块 bb 3，内层循环头成为外层循环头的最新子节点，遍历先访问出口块（clobber 的默认定义先编号）；d2 清理中合并块 2 与 6；d3 两个相继的循环。`domord2.c`（d4：外层循环内两个内层循环，ccp1 删去两个转发块）原 fixture-stop 于 lim2，见 1za。变异（15.2 ccp1）：忽略记录 → d1；按最新的先访问 → d4；转发块不更新支配树 → d1（记录与支配树不一致，退回新算的顺序）。不可观测：merge_blocks 的更新（d2 中被合并块的子节点退回新算顺序时次序相同）、每个 pass 开始时清空。未模型化：更早 pass 留下的支配信息（如 sra / loopinit 起始处的 TODO 时）、同一 pass 内第二次清理沿用第一次的支配树、改动块循环中的边删除。
  1y. （已做，2026-11-13）pass_sccopy（gimple-ssa-sccopy.cc，GCC ≥ 14；15.2 的 sccopy1 / sccopy2，12.5 无此 pass）：新模块 `opt/sccopy.rkt`：候选按块序、每块先语句后 PHI（stmt_may_generate_copy：至多一个不同非 SSA 实参的 PHI，含虚拟 PHI；`_2 = _1` / `_2 = 不变量`，名对名的复制要求两者的 SSA_NAME_RANGE_INFO / SSA_NAME_PTR_INFO 相同）；scc_discovery::compute_sccs 的迭代 Tarjan（工作表 + 栈，按 SSA 版本编号顶点），SCC 按拓扑序处理；SCC 外来值恰一个 → 各名 replace_uses_by（含折叠）并打印 "Replacing SCC of size N"，多于一个 → 对只引用 SCC 内部的语句再求 SCC；最后 simple_dce_from_worklist，TODO_cleanup_cfg。近似：外来值按值比较（GCC 按树指针：INTEGER_CST 共享，两次构造的 ADDR_EXPR / REAL_CST 不共享）；指针名一律视为有 points-to 信息（ealias / alias 都在两次 sccopy 之前），名对名的指针复制不传播。连带：forwprop.rkt 的 simple-dce!（现由两处共用）对虚拟 PHI 不把实参加入工作表（FOR_EACH_PHI_OR_STMT_USE 取 SSA_OP_USE）。新夹具 `sccopy.c`（3 函数）两版全阶段对齐（12.5.0 91 阶段、15.2.0 99 阶段）：s1 取地址变量在单层循环中累加，变量成为寄存器后循环头的虚拟 PHI 退化，"Replacing SCC of size 1"；s4 双层循环，两个虚拟 PHI 互相引用，"SCC of size 2"；s6 循环中有调用，无 SCC。变异（15.2 sccopy1，除注明者）：sccopy1 不做 → s1 s4；PHI 不作候选 → s1 s4；每个顶点自成 SCC → s4；报告大小恒为 1 → s4；不做最后的 DCE → release_ssa s1 s4。不可观测（夹具到不了）：复制赋值作候选（各夹具在 sccopy 时都没有残留的复制语句）、外来值多于一个时的递归、simple-dce! 的虚拟 PHI 规则。夹具设计中避开的另外两个缺口：(1) 增量更新后的支配树子节点顺序——CFG 清理删除前置转发块时 remove_forwarder_block 把目标块挂为新支配者的最新子节点，update_ssa 的遍历因此后访问它（原 s4 的内层初值为常量时 ccp1 删去 bb 3，GCC 先遍历出口块，clobber 的默认定义取 s_22、循环体的定义取 s_23；本端用新算的支配树，顺序相反）；(2) lim 的存储移动（循环中条件写全局变量，GCC 的 lim2 生成 gv_lsm）。另：内层初值为 i * 2 时 GCC 15 的 dom2 / dom3 导出带位掩码的乘法值域，本端值域不同（未查）。
  1x. （已做，2026-11-13）execute_update_addresses_taken（tree-ssa.cc，TODO_update_address_taken；12.5 与 15.2 同码，除 non_rewritable_mem_ref_base：GCC 12 先 strip_invariant_refs，GCC 15 只看顶层 REALPART / IMAGPART / BIT_FIELD_REF / VIEW_CONVERT_EXPR）：新模块 `opt/addresses-taken.rkt`：取地址变量的扫描（walk_stmt_load_store_addr_ops 的 visit_addr：单赋值右侧的 ADDR_EXPR / CONSTRUCTOR 元素、非单赋值与条件的操作数、调用参数、return、PHI 参数）与需留在内存的变量（不可重写的左值、非 decl 的调用左值、non_rewritable_mem_ref_base 的单赋值右侧 / 调用参数）；maybe_optimize_var 依次处理 DECL_ARGUMENTS 与局部声明（"No longer having address taken" / "Has partial defs" / "Now a gimple register"）；改写：MEM[&sym, 0] 左值 → sym，maybe_rewrite_mem_ref_base（sym、VIEW_CONVERT_EXPR、REALPART / IMAGPART_EXPR、BIT_FIELD_REF），类型不符的改写左值用 VIEW_CONVERT_EXPR（clobber 换新类型的 clobber）；有虚拟操作数的语句 update_stmt（不再需要的 VDEF 解链并释放入空闲队列，VUSE 去掉）；然后 update_ssa (TODO_update_ssa) 只重命名这些符号，打印 dump_update_ssa 的各行（"Symbols to be put in SSA form { D.uid }"、起始块 0、块数——prepare_block_for_update 标记从 ENTRY 起支配树的全部块，EXIT 不在其中）。挂接（execute_function_todo 中位于 CFG 清理之后）：ccp1–ccp4 的 todo_flags_finish；sra 与 loopinit 的 todo_flags_start（其转储行在 pass 自己的行之前）；dce7（15）/ cddce3（12）的 update_address_taken_p。连带修正：(1) ssa.rkt：被重命名变量的 clobber 删去、其默认定义成为当前定义（maybe_register_def / rewrite_stmt；construct.rkt 的 def 增加可选的 default? 参数，Java 构造不受影响）；update 模式的支配树遍历子节点顺序按版本（GCC 12 为 RPO，GCC ≥ 13 为挂接顺序，同 update-ssa.rkt 的模型取块链顺序）；update 模式新建的默认定义记入函数的 ssa_default_def 表（用到与否）；remove_unused_locals 释放被删局部变量的默认定义（新函数 remove-unused-locals/release，排在 pass 的释放之后进入空闲表），release_ssa 与 stdarg 的 TODO_remove_unused_locals 在 todo_flags_start 中，改为 pass 前执行。(2) CCP：格值比较用 operand_equal_p（原为结构 equal?，不同语句的两个 &a 位置不同而不等，PHI <&a, &a> 降为对齐格）；代入后的折叠先做 fold_stmt_1 第一步（simplify.rkt 抽出 canonicalize-stmt-refs：单赋值左右与调用参数 / 左值的 maybe_canonicalize_mem_ref_addr、&MEM[ssa, C] → ssa p+ C），嵌套的 MEM[&MEM[&arr + 4]] 由此规范化。(3) match.pd 的 BIT_FIELD_REF 规范化（simplify-bit-field-ref：BIT_FIELD_REF 套 BIT_FIELD_REF 合并位置、去 VIEW_CONVERT_EXPR（GCC 15 有条件）、整宽取 0 位 → VIEW_CONVERT_EXPR、整型寄存器整精度取 0 位或向量降级后（PROP_gimple_lvec，由 veclower21 设置）的字节整数低位 → 转换），fold_stmt 对单操作数 BIT_FIELD_REF 走该函数；打印 BIT_FIELD_REF <x, size, pos>。新夹具 `addrtk.c`（9 函数）两版全阶段对齐（12.5.0 92 阶段、15.2.0 100 阶段）：u1 原例（PHI <&a, &a> 传播、`*p = 5` → `a_13 = 5`、clobber 删去）、u2 单次 &a、u3 取地址的参数（默认定义 x_7(D)）、u4 循环中累加（循环头插 PHI，s_14 先于 s_15 / s_16 命名；循环内留一个调用以免 GCC 15 的 sccopy1 消去虚拟 PHI）、u5 数组以变量下标读（只去掉取地址，不成寄存器；同时测 CCP 的嵌套 MEM 规范化）、u6 经 char * 的部分写（Has partial defs）、u7 地址存入全局 / u8 地址传给调用（保持取地址）、u9 经 char * 的部分读（BIT_FIELD_REF <a_8, 8, 0>，forwprop4 变为 (char) f_3(D)）。变异（未注明者两版）：ccp1 不挂 TODO → ccp1 u1–u6 u9；单赋值不扫 ADDR_EXPR → ccp1 u7；调用参数不扫 → ccp1 u8；不记部分定义 → ccp1 u6；不改写右侧基址 → ccp1 u9；不做 BIT_FIELD_REF 改写 → ccp1 u9；不解链 VDEF → release_ssa u1–u4 u9；clobber 不换默认定义 → ccp1 u1 u2 u4 u9；update 遍历恒用 RPO → 15.2 ccp1 u4；格值结构比较 → ccp1 u1；CCP 不做第一步规范化 → ccp1 u5；update 模式默认定义不入表 → modref1 u3；被删局部的默认定义不释放 → release_ssa u1 u2 u9；release_ssa 删局部改在 pass 后 → 12.5 release_ssa u1 u2 u9；BIT_FIELD_REF 低位规则去掉 → forwprop4 u9；该规则不等向量降级 → forwprop1 u9；更新块数不计 ENTRY → ccp1 u1–u4 u9；dce7 不挂 TODO → 15.2 dce7 u6。未验证：sra / loopinit 起始处的 TODO 与 12.5 cddce3 的 TODO（夹具中地址都在 ccp1 处消失；12.5 的 cddce3 未单独变异）。未移植：向量 / 复数左值的改写（BIT_INSERT_EXPR、COMPLEX_EXPR，遇到报错）、__atomic_compare_exchange、rewrite_into_loop_closed_ssa（LCSSA 下的更新）、GCC 15 的 _BitInt 情形、BIT_FIELD_REF 的复数情形；GCC 14+ 的 pass_sccopy（u4 若循环内无内存操作，虚拟 PHI 退化，GCC 15 的 sccopy1 消去它）；SRA（esra 把不再取地址的小结构体标量化，原 u5 为结构体时 esra 起不对齐）；导入器不支持 GENERIC 中共享的表达式（`*p += 1` 的 INDIRECT_REF 被读写两处引用）。
  1w. （已做，2026-11-13）pass_lower_eh（tree-eh.cc，C 子集，12.5 与 15.2 同码）：新模块 `src/component/gimple/lower-eh.rkt`，在 lower 与 cfg 之间运行（o1-test、-O0 的 cfg-test / ssa-test），`eh` 阶段加入比较（build.rkt 增加 -fdump-tree-eh 与 O1 的 eh 转储；全部夹具重新生成，新增 120 个 eh 文件，原有文件不变）。C 无 -fexceptions 时没有可抛出语句、不建 EH 区域，pass 归结为 GIMPLE_TRY_FINALLY（gimplify_bind_expr 为取地址局部变量生成的 clobber 清理）的降级：collect_finally_tree / outside_finally_tree；lower_eh_constructs_2 把离开最内层 try-finally 的 GIMPLE_COND / GOTO / RETURN 记入 goto 队列（按语句身份，目的标签按首次出现编号）；lower_try_finally 的无目的（丢弃清理）、清理不落空（nofallthru）、单目的（onedest）、多目的（decide_copy_try_finally → lower_try_finally_copy）四种情形，do_goto_redirection / do_return_redirection、replace_goto_queue（含条件的两个标签）、lower_try_finally_fallthru_label、lower_try_finally_dup_block（copy_gimple_seq_and_replace_locals：副本中定义的标签换新 uid）。原 -O0 测试排除的 `locals.c`（含 GIMPLE_TRY）现纳入 cfg-test / ssa-test 并对齐。新夹具 `ehlower.c`（7 函数）两版全阶段对齐（12.5.0 92 阶段、15.2.0 100 阶段）：e1 单目的（返回标签），e2 只落空，e3 两个 return 合用一个返回标签，e4 / e7 循环内作用域的 break / continue / 落空（copy），e5 嵌套作用域，e6 内层作用域以 noreturn 调用结束（无目的，丢弃 clobber）。由此暴露并修正的既有缺口：(1) SSA 起的转储中有 volatile 操作数的赋值打印 `={v}`（dump_gimple_assign 的 gimple_has_volatile_ops，clobber 的 CONSTRUCTOR 即是），pass 消息（stmt->string）同；(2) all_optimizations 开头的晚期 pass_strip_predict_hints（early_p = false，无转储，ccp2 之前）：删除全部 GIMPLE_PREDICT，__builtin_expect / __builtin_expect_with_probability 变为第一参数的复制；(3) pure-const 的 previously known 状态用 cgraph_node::cannot_return_p（声明的 ECF_NORETURN），原来误用「CFG 无到 EXIT 的边」；(4) cfun->after_inlining 时 pure-const 的 check_stmt 与 modref 的 analyze_stmt 不把 clobber 当副作用（modref 只在必经时记 kill；逃逸分析中 clobber 不算 direct store），local-pure-const2 / modref2 传入该标志；(5) profile_estimate 的后支配树按 add_noreturn_fake_exit_edges 给无后继块加到 EXIT 的假边；(6) 前端 PREDICT_EXPR：操作数 0 即 br_predictor（12.5 与 15.2 的 predict.def 顺序不同，按版本取表），outcome 为 TREE_ADDRESSABLE（插件不转储表达式的该位，取 NOT_TAKEN）；打印用 predict.def 的全部名字。新夹具 `noret.c`（整个函数以 noreturn 调用结束），fixture-stop 于 modref1，只比较之前的阶段。变异（未注明者两版）：outside_finally_tree 恒真 → eh e3 e4 e5；无目的时保留清理 → eh e6；copy 先放 return 副本 → eh e4；onedest 不放原 goto → eh e1 e3 e5；忽略条件分句的替换 → eh e4；onedest 忽略落空 → 崩溃（空 goto 队列）；不放落空标签 → 崩溃（cfg 找不到标签）；不打印 `{v}` → ssa e1–e5；去掉晚期 strip → ccp2 e4；pure-const 晚期不跳过 clobber → local-pure-const2 e1–e5；modref 晚期不跳过 clobber → modref2 e4；去掉假出口边 → profile_estimate e6；cannot_return_p 回到 CFG 判据 → noret.c local-pure-const1。不可观测：copy 中同一目的取哪个 goto 作代表（只影响位置，转储不含位置）；modref 逃逸分析的 clobber 分支（需经 SSA 指针的 clobber，C 局部变量的 clobber 按名字）。未验证：PREDICT_EXPR 解码（前端预测来自用户标签的 goto / 冷热标签，用户标签的打印另有缺口：GCC 印 `out` 与 `void out = <<< error >>>;`，本端印 `<out>` / `void out;`）。未移植：lower_try_finally_switch（清理大时才用，遇到报错）、GIMPLE_TRY_CATCH；__attribute__((cleanup)) 的 gimplify（本端不生成 try-finally）；IPA pure-const 传播；execute_update_addresses_taken（TODO_update_address_taken：地址被 CCP 传播掉的局部变量变回 SSA 寄存器，ccp1 起不对齐，夹具中让地址逃逸到调用以避开）。
  1v. （已做，2026-11-12）常量初始化器的读取（gimple-fold.cc / varpool.cc / fold-const.cc，12.5 与 15.2 同码；GCC 15 的 RAW_DATA_CST 只出现于大的字符数组初始化器）：新模块 `src/component/gimple/gimple-fold.rkt`（只依赖 state / tree / gimple，供 gimplifier 与优化 pass 共用），移入 is_gimple_min_invariant 一组谓词（原 gimplify.rkt）、get_ref_base_and_extent（原 alias.rkt）、get_addr_base_and_unit_offset（原 simplify.rkt），原模块再导出；移植 ctor_for_folding（静态或外部、只读、非 volatile；无初始化器且非外部 → 零）、get_symbol_constant_value（含无初始化器的零值）、canonicalize_constructor_val、get_base_constructor、fold_ctor_reference / fold_array_ctor_reference / fold_nonarray_ctor_reference、get_array_ctor_element_at_index、native_encode / native_interpret（整型与指针、字节数组 STRING_CST）、fold_read_from_constant_string、fold_const_aggregate_ref_1（变量下标的 ARRAY_REF 特例、按 get_ref_base_and_extent 的一般情形）、gimple_fold_stmt_to_constant_1 的 tcc_reference 情形（MEM[ssa] 的值为不变地址时按 fold_build2 (MEM_REF) 重建）与 `&x + CST → &MEM[&x, CST]`、maybe_fold_reference、fold_gimple_assign 的单操作数情形；gimplifier 的 maybe_fold_stmt 由只折叠 DECL 改为走 fold_gimple_assign 的单操作数情形（结果按左值类型 fold_convert）。原 fold.rkt 的 fold-const-aggregate-ref 只处理字符串常量的单字节读取。新夹具 `constagg.c`（13 函数）两版全阶段对齐（12.5.0 81 阶段、15.2.0 89 阶段）：gimple 阶段 b1 `tab[2] + ss[1].c` → 7、6，b2 无初始化器的 `static const` / `const` → 0，b3 / b4 无初始化器数组（含变量下标）→ 0；ccp1 格值：a1 `tab[c]` → 7，a2 隐式零元素 → 0，a4 `str[c]` → 111，a5 公有 const 数组 → 12，a7 越界 `tab[5]` → 0，a8 `p[c]`（p = tab）→ 5；ccp1 代入后 fold_gimple_assign：a3 `ss[c].b` → `_1 = 5`、a9 `m2[c][1]` → `_6 = 4`（嵌套的变量下标格值算不出）；a6 非只读数组只代入下标。变异（两版）：无初始化器不取零（get_base_constructor）→ gimple b3 b4；get_symbol_constant_value 不取零 → gimple b2；去掉只读检查 → ccp1 a6；去掉变量下标特例 → ccp1 a1 a2 a4 a5 a7；数组缺失元素不取零 → ccp1 a2 a7；去掉非数组构造器 → gimple b1；去掉字符串编码 → ccp1 a4；gimplifier 只折叠 DECL → gimple b1 b3 b4；去掉 `&x + CST` 转换 → ccp1 a8；去掉 MEM[ssa] 重建 → ccp1 a8；去掉 maybe_fold_reference → gimple b1 b3 b4、ccp1 a3 a9（同时为 1u 未验证的引用分支补上覆盖）。不可观测：fold_build2 (MEM_REF) 的 `MEM[&MEM[p, C1], C2]` 合并——去掉后 get_base_constructor 的 MEM_REF 情形得同一常量（GCC 中也走同一路径），等价变异。未移植：native_encode_initializer（跨多个元素或类型不匹配的读取）、浮点 / 复数 / 向量常量的编码与解释、位域代表字段的读取、BIT_FIELD_REF / REALPART / IMAGPART 的折叠、canonicalize_constructor_val 的指针情形、weak 声明。
  1u. （已做，2026-11-12）第 4 步：CCP 代入后 fold_stmt_1 的主计算（GIMPLE_ASSIGN；12.5 与 15.2 同码，GCC 15 另有聚合拷贝的 optimize_memcpy_to_memset，未移植）：ccp.rkt 的 fold-stmt-generic 原为互斥分支，gimple_simplify 生效后不再做后续折叠；改为按 fold_stmt_1 顺序，在常量折叠 / gimple_simplify / 操作数交换之后再对赋值调用 `simplify.rkt` 的 fold-assign-main（由 fold-stmt* 第 4 步抽出，两处共用）：与左值同类型的 X 的 `X == 0` / `X != 1` → `~X`（精度 1）或 `X ^ 1`，`X == 1` / `X != 0` → X；否则 fold_gimple_assign（引用经 maybe_fold_reference、`&MEM[p + 0]` → p、寄存器类型的 DECL 经 get_symbol_constant_value、COND_EXPR 经 fold_ternary），结果类型与左值不同则 fold_convert。新夹具 `ccpfga.c`（3 函数）两版全阶段对齐（12.5.0 81 阶段、15.2.0 89 阶段）：h1 `b == c`（c 为 0）→ `t_6 = ~b_5(D)`；h2 `b != c`（c 为 1）→ `~b_5(D)`；h3 `b == c`（c 为 1）→ match.pd 的 `bool == 1` 规则得 b（对照）。变异（两版 ccp1）：CCP 不调用主计算 → h1、h2；精度 1 不用 BIT_NOT → h1、h2；同类型检查恒假 → h1、h2。未验证：fold_gimple_assign 的单操作数分支（引用、ADDR_EXPR、DECL）——整套 o1-test 在去掉这些分支后仍 4760/4760 通过，现有夹具都到不了；推断原因：这些情形下 CCP 格值已是常量，语句在代入前被删除。X ^ 1 分支 C 源码构造不出（比较结果在 C 中总经 int 转换）。另见（未做）：CCP 求值不折叠常量数组的读取（`static const int tab[] = {...}; tab[c]`，c 为 CCP 常量；GCC ccp1 得常量）——fold.rkt 的 fold-const-aggregate-ref 只移植了字符串常量的单字节读取；CCP 代入后的 gimple_fold_call 未移植。
  1t. （已做，2026-11-12）第 3 步：CCP 代入后的条件语句走 gimple_simplify（fold_stmt_1 的 GIMPLE_COND 分支，12.5 与 15.2 同码）：`simplify.rkt` 新增 simplify-cond-at，按 replace_stmt_with_simplification 的条件分支取结果——比较直接成为条件，SSA 名 X 成为 `X != 0`，整型常量成为规范的真 / 假，其他运算物化为当前语句前的新语句 R 并取 `R != 0`；ccp.rkt 的 fold-stmt-generic 在常量分支之后、交换操作数之前以 'single-use 跟随调用它。同时移植 match.pd 的比较规则（按文件顺序，置于 `x == x` 之前；所有走 gimple_simplify 的条件都会用到，forwprop 跟随全部定义）：常量绝对值缩小（`X <= C` / `X > C`，C < 0 → `X < C+1` / `X >= C+1`；`X >= C` / `X < C`，C > 0 → `X > C-1` / `X <= C-1`）；`(X - Y) ==/!= 0 → X ==/!= Y`（single_use，含 pointer_diff）；`X * C cmp 0`（C = 0 → `0 cmp 0`；未定义溢出且单用 → `X cmp 0`，C < 0 时交换）；`-A cmp -B → B scmp A`、`-A cmp CST → A scmp -CST`（取负无溢出；浮点，或整型且未定义溢出；GCC ≥ 14 对 eq / ne 不论溢出，13.3 无此豁免）；`(X ^ Y) ==/!= 0 → X ==/!= Y`；`X +- C1 cmp C2 → X cmp C2 -+ C1`（eq / ne：C2 -+ C1 溢出且未定义溢出 → 常量 cmp == NE，否则要求单用；lt / le / gt / ge 只在未定义溢出时，溢出 → 常量 less == ovf_high）。新夹具 `ccpcond.c`（15 函数）两版全阶段对齐（12.5.0 81 阶段、15.2.0 89 阶段），ccp1 的 GCC 结果：k1 `x + 3 == 5` → `x_7(D) == 2`；k2 `-x == 5` → `x_7(D) == -5`；k3 / k4 `(x ^ y) == 0` / `(x - y) != 0` → `x == y` / `x != y`；k5 `x * 4 == 0` → `x == 0`；k6 无符号 `t < 7` → `t <= 6`；k7 / k8 / k9 的 t 另被调用使用，不跟随，保持原样；k10 无符号 `-x == 5`：15.2 → `x == 4294967291`，12.5 不变；k11 / k12 `x + 1 < INT_MIN` / `== INT_MIN` → 条件为假；forwprop1：k13 多处使用的 `x - y` 不变，k14 `x ^ y`（另有使用）与 k15 单用的 `x - y` → `x == y` / `x != y`。变异（未注明者两版 ccp1）：条件不走 simplify → k1–k6、k11、k12（15.2 另 k10）；全部跟随 → k8、k9；去掉缩小 → k6；去掉减法 → k4；减法去掉 single_use → 两版 forwprop1 k13；去掉乘法 → k5；去掉取负 → k2（15.2 另 k10）；eq / ne 豁免不分版本 → 12.5 k10；去掉异或 → k3（forwprop1 另 k14、k8）；去掉加减常量 → k1、k11、k12；eq / ne 溢出不取常量 → k12；lt 溢出常量取反 → k11。未验证：物化分支（结果为非比较运算），夹具未覆盖。未移植：GCC 15 回绕类型的 X +- C1 CMP C2 边界情形与其余比较规则、代入后的 fold_gimple_assign。
  1s. （已做，2026-11-12）第 2 步：CCP 的 substitute_and_fold 改在工作副本 mfn 上做（使用表实时；pvector 版本无法插入语句、使用计数早于代入）：PHI 代入与排队删除、语句代入后 fold_stmt (&i, follow_single_use_edges)（常量折叠，然后 gimple_simplify：'single-use 跟随单用名的定义，嵌套结果物化为当前语句前的新语句）、ccp_folder::fold_stmt、条件按不可执行边强制、后继 PHI 参数传播；之后转回 CFG 做 simple_dce_from_worklist / 排队删除。使用顺序戳由 mfn-replace! 维护（起点同 cfg-next-stamp；全套测试与旧版逐阶段一致）。随之按 GCC 的 ccp_finalize 顺序，代入使用导出非零位之后的状态（原先用导出之前的）。新夹具 `ccpsu.c`（5 函数）两版全阶段对齐（12.5.0 81 阶段、15.2.0 89 阶段）：ea `t * c` → `a * 4294967291`（t 单用）；eb 同理；ec `c + t` → `_9 = 5 - a; _7 = _9;`（新语句）；eb2 的 t 另被存储（两处使用）、ed 的 t 另被排队删除的 `_1 = t * z` 使用，两者 GCC 都保留 `t * 5`。变异（均两版 ccp1）：不跟随 → ea / eb / ec；全部跟随 → eb2 / ed；不物化 → ec；排队语句立即删除（计数不含它）→ ed。未移植：代入后对条件的 gimple_simplify、fold_gimple_assign。
  1r. （已做，2026-11-12）substitute_and_fold 的 fold_stmt (&i, follow_single_use_edges)，第 1 步：`simplify.rkt` 的 follow-ssa-edges? 增加 'single-use 模式——gimple-match 的 get_def 只在 valueize 回调非空时取定义，follow_single_use_edges 对非单用名返回 NULL，故模式的每一层只看恰有一处使用的名字的定义（计数取工作副本 mfn 的实时使用表，含排队删除尚在 IL 中的语句；操作数本身不被替换）；copyprop 的折叠改用该模式（原先为 follow_all_ssa_edges）。copyprop 实际做事的地方是 DOM 线程化后的单参数 PHI（copyprop2，如 thread.c 的 `x_16 = PHI <1(2)>`）。新夹具 `cpsu.c`（2 函数）：w1 的 `t` 定义在分叉前，线程化后有两处使用，GCC copyprop2 留下 `t_6 * 5`；w2 的 `t` 在汇合块内随块复制、单用，GCC 得到 `a * 4294967291`；两版全阶段对齐（12.5.0 81 阶段、15.2.0 89 阶段）。变异：恢复全部跟随 → 两版 copyprop2 的 w1；改为不跟随 → 两版 copyprop2 的 w2。CCP 的同一折叠仍不跟随定义（第 2 步：代入阶段改用 mfn）。
  1q. （已做，2026-11-12）此前夹具回避的 match.pd 规则（12.5 与 15.2 同码，除注明者）：`x + x -> x * 2`（浮点 x * 2.0；GCC 15 另要求整型精度大于 2 - TYPE_UNSIGNED）、`(-A) * (-B) -> A * B`（`(mult:c (convert1? (negate @0)) (convert2? negate_expr_p@1))`，negate_expr_p 取常量、取负定义、回绕类型的减法定义；变体按 genmatch 的 lower_opt 先保留可选转换再去掉、lower_commutative 先原序再交换）、`x * -1 -> -x`、`(X * CST) * Y -> (X * Y) * CST`（`mult:s`，CST 非 0 非 -1，Y 非常量）、`A + (-B) -> A - B` 与 `A - (-B) -> A + B`（!TYPE_SATURATING 下；结果为外层 convert 包内层运算，t1 与类型相同时内层作为嵌套结果物化为新语句、原语句成为拷贝，与 GCC "gimple_simplified to _6 = b - a; _4 = _6" 一致）。随之：(1) CCP 的 substitute_and_fold 之后的 fold_stmt 除常量外也接受不需新语句的 gimple_simplify 结果（GCC 用 follow_single_use_edges，本端不跟随定义：传播器的使用表早于替换）；(2) forwprop 的 simple_dce_from_worklist 与排队删除按释放顺序登记到 SSA 空闲表（原先由 run-pass 按降序补登，与 simple_dce 的升序弹出相反，r3 在 reassoc2 的版本号因此颠倒）。新夹具 `xplusx.c`（5 函数；12.5.0 91 阶段、15.2.0 99 阶段）与 `mulrule.c`（7 函数；12.5.0 81 阶段、15.2.0 89 阶段）两版全阶段对齐（含循环界）。变异（9 个，均两版检出，除注明者）：去掉 x + x → ccp1 的 x3（其余在 fre1）；去掉浮点 x + x → fre1 的 x5；CCP 不做 gimple_simplify → ccp1 的 x3；去掉 (-A) * (-B) → forwprop1 的 r1 / r2 / r5 / r6；去掉 x * -1 → ccp1 的 r7（r4 的 a * -1 在 GENERIC 已折叠，需 CCP 传播出的 -1）；去掉 (X * CST) * Y → forwprop1 的 r2 / r3；去掉取负收缩 → forwprop1 的 r4；收缩结果不作嵌套物化 → forwprop1 的 r4（名字不同）；forwprop 释放不登记 → 仅 15.2 reassoc2 的 r3。未移植：follow_single_use_edges 的定义跟随（CCP）、x + x 精度条件的 1 / 2 位类型（无夹具）。
  1p. （已做，2026-11-12）VN visit_nary_op 的 LSHIFT_EXPR 特例（GCC ≥ 13；13.3 / 14.2 / 15.2 源码相同，12.5 无）：回绕整型中 X << C（C 为小于精度的非负常量）取 X * (1 << C) 的值；表中没有该乘积时 vn_nary_build_or_lookup 建 needs_insertion 名，eliminate_insert 不重建 MULT_EXPR，于是该名只占一个 SSA 版本并在 free_rpo_vn 释放。新夹具 `vnshl.c`（5 函数：先乘后移、先移后乘、单独的移位、有符号移位、循环中两个存储）两版全阶段对齐（12.5.0 91 阶段、15.2.0 99 阶段）。变异：去掉特例 → 15.2 fre1 的 l1 / l2 / l5，l3 在 release_ssa 失败（临时名占用的版本改变了之后的重编号）；12.5 也启用 → 12.5 fre1 的 l1 / l2 / l5；不要求回绕类型 → 15.2 fre1 的 l4。夹具调整：原 l5 的 `(x << 5) + (x * 32)` 在 VN 后成为 `_1 + _1`，落到未移植的 match.pd `x + x -> x * 2`。
  1o. （已做，2026-11-12）reassoc 乘法中的取负操作数（12.5 与 15.2 同码）：try_special_add_to_ops 把单用的取负操作数换成其操作数与 -1 加入操作数表（取负语句标记 visited，之后无用而删除）；linearize_expr_tree 中只有两处会调用它并用到正确的定义——两个操作数都不可重结合时的两个操作数（右操作数被展开时交换语句的两个操作数），以及只有左操作数可重结合时的右操作数；交换之后与 linearize_expr 之后传入的仍是旧右操作数的定义，因此那里的取负操作数照常作为普通操作数。negate_result：乘法链排序合并后末尾为 -1 时去掉它，链按 changed 重写，根语句改定义一个新名，其后插入 LHS = -结果，遍历从新语句的前一条（根语句）继续。新夹具 `mneg.c`（5 函数）两版全阶段对齐（12.5.0 91 阶段、15.2.0 99 阶段，含循环界）。变异：去掉 try_special → 两版 reassoc1 的 m1 / m2 / m3 / m6；去掉 negate_result → m1 / m2 / m6；交换之后仍按取负展开 → m5；插入后不回到根语句 → m1 / m2 / m6；均两版失败。未检出：右操作数被展开时的操作数交换（被重写语句的操作数顺序不可见）。夹具调整：去掉 `(-a) * (-b)`、`(-a) * C` 与 `(X * C) * Y` 形式（forwprop 的 match.pd 规则先改写，后者未移植）。另：fx2 增加 GCC 15 ";; Loop" 头迭代界比较（o1-test 的 dump-loop-bounds 导出）。
  1n. （已做，2026-11-11）指针的全局值域导出（GCC 15 的 "[prange]" 行）：`range-info.rkt` 新增 SSA_NAME_PTR_INFO 的非空位（函数声明的 'ptr-nonnull 表；pt.null 清零即非空）。GCC 15 set_range_info 对指针名：值域恰为 [1, +INF]（prange::nonzero_p）且尚未非空时置非空并打印 "Global Exported: NAME = [prange] TYPE [1, +INF]"（set_nonzero 的位掩码为未知，故格式固定）；GCC 12 的 DOM 用 evrp_range_analyzer，对不含 0 的指针值域静默 set_ptr_nonnull。PTA 不清除该位（find_what_p_points_to 先置 pt.null = 1，再按全局值域恢复非空；GCC 15 探针中所有指针名的 points-to 集都含 NULL，包括只指向 g 的 p_1）；reset_flow_sensitive_info（LIM 外提出条件区域）与名字释放清除它，duplicate_ssa_name 复制它；gimple_range_global 对非空指针返回 [1, +INF]。新夹具 `prange.c`（7 函数：实参 a + 4、两个偏移指针的 PHI、ivopts 产生的指针、循环外不变指针、LIM 外提后重置再导出、cunroll 复制的非空名）两版全阶段对齐（12.5.0 91 阶段、15.2.0 99 阶段）。探针另暴露并修正与 prange 无关的六处：(1) GIMPLE COND_EXPR 赋值按 dump_ternary_rhs 打印为 `a ? b : c`（原为 `COND_EXPR <a, b, c>`）；(2) gimplify_modify_expr_rhs 对寄存器目标的 COND_EXPR 下推只在 GCC ≥ 15（12.5 / 13.3 / 14.2 只看 !is_gimple_reg_type，12 因此生成 iftmp 临时量）；(3) LIM 把 PHI 外提为 COND_EXPR 时 GCC 12 把比较直接放进 COND_EXPR（13 起另建布尔名）；(4) fold_gimple_assign 的 GIMPLE_TERNARY_RHS 走 fold_ternary：常量条件、A op B ? A : C 交给 fold_cond_expr_with_comparison（未移植，不折叠）、真值条件在 tree_swap_operands_p (op1, op2) 时取反并交换两臂、A ? 1 : 0 -> A、A ? 0 : 1 -> !A（两版同码；只有 GCC 12 的 COND_EXPR 条件可为比较）；(5) modref 晚期实例的 analyze_parms 与过去摘要的参数标志合并（"Flags for param N combined with IPA pass"，去掉读标志，PR111613；12.5 与 15.2 同码）；(6) IPA 阶段的 pure_const_generate_summary（analyze_function 的 IPA 模式：声明的读写交给 ipa_ref、非内部调用交给调用图，因而调用了 g 的函数仍是 const / pure 候选并执行 finite_function_p）记录循环迭代界与 GCC 15 的 finite_p；用 lldb 在 cc1 的 estimate_numbers_of_iterations 下断点确认调用链 pure_const_generate_summary → analyze_function → finite_function_p → finite_loop_p，-fdisable 关掉 ssa 到 cselim 之间的全部 pass 后界仍在。原先常数次循环（e12 / e13 的 i < 2）在 cselim / ch2 的 ";; Loop" 头中缺 upper_bound 2 / likely 2 / estimate 2（o1-test 的循环界检查发现，fx2 不比较 ";;" 行）。变异（15 个，12 个被检出）：不导出指针 → 15.2 dom2 的 6 个函数；重复导出 → 15.2 dom3 的 6 个函数；标签写成 irange → 15.2 dom2；复制时不带非空位 → 15.2 dom3 的 e12 / e13；外提时不重置 → 15.2 dom3 的 e9；不做两臂交换 → 12.5 forwprop4 的 e9；LIM 不嵌入比较 → 12.5 lim2 的 e9；寄存器目标下推不分版本 → 12.5 gimple 阶段的 e9 / e13；COND_EXPR 按尖括号打印 → 两版 lim2 的 e9；不合并过去标志 → 12.5 modref2 的 e9；IPA 阶段不做 pure-const 摘要、或 IPA 模式仍按调用降级 → 15.2 cselim 的 e12 循环界为空。未检出（未验证）：gimple_range_global 读非空位（夹具中没有在标记之后才读取指针全局值域的地方）、GCC 12 的静默 set_ptr_nonnull、释放时清除非空位。未移植：nonnull 参数属性（nonnull_arg_p）、retslot / static chain 标志与过去摘要的合并、fold_cond_expr_with_comparison 及 fold_ternary 中 A ? 0 : 1 之后的规则。
  1m. （已做，2026-11-11）验证串行重写的 uid 规则（1l 中改为 insert_stmt_after 取插入点的 uid）：探针为 3 种语句形状 × 12 种参数顺序（改变 rank）共 36 个函数，低 rank 的读内存操作数定义在链中第二条语句之后时，下一层 find_insert_point 用新语句的 uid 与父语句比较；按旧规则（新语句取被重写语句的 uid）36 个函数两版 reassoc1 全部失败（如 u1：`_14 = _13 + _2` 被放到 `x_11 = *p` 与 `_13` 的定义之前，使用先于定义），按现规则全部对齐。探针另暴露两处与 reassoc 无关的缺陷并已修正：(1) 赋值 / 初始化右侧的 INDIRECT_REF 在 gimplify_modify_expr_rhs 中应走 gimple_fold_indirect_ref（*&x、数组首元素、复数实部 / 虚部、`*(p + CST) -> MEM_REF <p, CST>`、`*(foo *)fooarrptr`），原先只做 `*&x`，`unsigned y = p[1];` 得到 `_3 = p + 4; y = *_3` 而 GCC 为 `y = MEM[(unsigned int *)p + 4B]`；GCC ≥ 13 另有 !TREE_ADDRESSABLE 条件（13.3 / 14.2 / 15.2 源码确认，12.5 无）；(2) 不含 int 的编译单元的 dump 没有 integer_type_node，slsr 的 integer_one_node / integer_zero_node 按名查找得到 #f 而崩溃；现由 import 在缺失时合成 int（`state.rkt integer-type`）。新夹具 `rauid.c`（7 函数：每种形状两个参数顺序，加一个常量加法）两版全阶段对齐（12.5.0 81 阶段、15.2.0 89 阶段）。变异：旧 uid 规则 → 两版 reassoc1 的 6 个 reassoc 函数；右侧仍只折叠 `*&x` → 两版 gimple 阶段的 u13 / u24 / u25 / u36；去掉 int 合成且 slsr 按名查找 → 两版 slsr 崩溃（create_add_ssa_cand）。未验证：GCC ≥ 13 的 TREE_ADDRESSABLE 条件（C 类型不会有该标志）、gimple_fold_indirect_ref 的数组 / 复数分支。
  1l. （已做，2026-11-11）reassoc2 的 rewrite_expr_tree_parallel：reassociate_bb 在 !insert_powi_p 且操作数多于 3 个时取 get_reassociation_width（aarch64_reassociation_width 对整型模式返回 int_reassoc_width，12.5 的 cortexa73 与 15.2 的 generic_armv8_a 均为 2；再按 get_required_cycles 二分取最小等周期宽度；13+ 的 FMA 项对整型不起作用），宽度大于 1 时走并行重写，两版算法不同：GCC 12 从链底依次生成语句，前 width 条各取两个操作数（剩余末三个先 swap_ops_for_binary_stmt），之后合并最早未用的结果，原语句成为最后一条；GCC 13+ 先把带环路偏置（biased_names）的操作数在其余多于 4 个时分出，正常与偏置两组各建至多 width 条链（每链至少两个操作数），余下操作数轮流挂到链上，链两两相加，原语句加上两组的结果（BIASED_END_STMT / NORMAL_END_STMT / SPECIAL_BIASED_END_STMT 三种收尾）。新语句经 build_and_add_sum 放在两个操作数定义中较晚者之后（都无定义语句时放在入口后继块的开头），uid 按 insert_stmt_after 取插入点的 uid（串行重写的 find_insert_point 插入也改为此规则）。四个操作数时两版最后一条的操作数顺序即不同（p1：15.2 为 `_2 + _1`，12.5 为 `_1 + _2`）。随之修正 DOM 线程化：estimate_threading_killed_stmts 在块不以 COND / GOTO / SWITCH 结尾时于 dump 之前返回，原先总打印 "threading bb N kills K stmts"。新夹具 `rpar.c`（9 函数：参数、内存、常量、按位与、乘法、减法拆分后的链、单个与两个偏置累加量）两版全阶段对齐（12.5.0 91 阶段、15.2.0 99 阶段）。变异：12.5 用 13+ 算法 → 仅 12.5 reassoc2 的 8 个函数；15.2 用 12 算法 → 仅 15.2 的 8 个函数；不走并行 → 两版 9 个函数；不分偏置 → 仅 15.2 的 p5 / p8 / p9；入口块插到块尾 → 两版 p1 / p7 / p9（12.5 另有 p8）；去掉并行中的 swap → 两版 p3 / p6 / p8；目标宽度改 3 → 两版 p7；kills 行总打印 → 两版 dom3 的 p5 / p8 / p9。夹具调整：p8 不用 `a[i + 1]`（GCC 15 dom3 导出指针的 [prange]，未移植）。insert_stmt_after 的 uid 规则改动由 1m 的 `rauid.c` 验证。未移植：build_and_add_sum 遇入口块 returns_twice 调用时的拆边、stmt_to_insert（undistribute / powi 产生）。
  1k. （已做，2026-11-11）VN visit_nary_op 的 CASE_CONVERT 特例（12.5 与 15.2 同码）：lhs 为整型、rhs1 为 SSA 名，且为同精度的符号变换，或 rhs1 类型无符号 / 有符号溢出未定义并向更宽类型扩展；rhs1 由 + - * 定义时，两个操作数经 valueized_wider_op 取宽值（表中已有的宽类型转换；rhs1 类型无符号时可取截断转换的宽源；常量直接扩展），再查宽类型的同一运算；所得领导者的类型不回绕时须在当前块可用（eliminate_avail，PR86554）。同精度或有符号扩展：值为 (T) w，化简为 w；零扩展：值为 w & mask(rhs_prec)，表中没有时经 vn_nary_build_or_lookup 建新名（needs_insertion），eliminate_insert 扩到转换与常量掩码的 BIT_AND_EXPR。vn_nary_build_or_lookup_1 的再化简装上 mprts_hook（vn_lookup_simplify_result：嵌套结果只能取表中、在 vn_context_bb 可用的值；`simplify.rkt` 新增 lookup-hook，build-operand 在构建前先查它），并移植 match.pd 的第二个收窄规则 `(bit_and (op:s (convert@2 @0) (convert@3 @1)) INTEGER_CST@4)`（op 为 plus / minus；@0 类型回绕时在该类型中计算，否则在 unsigned_type_for 中）：c2 的 `(ul) (a + b)` 由此化为表中已有的 `a + b`（t_7）再转换，表中无此转换，插入新名。新夹具 `vnconv.c`（6 函数）两版全阶段对齐（12.5.0 81 阶段、15.2.0 89 阶段）。变异（两版结果相同，均在 fre1）：去掉特例 → 6 个函数；零扩展也走 NOP → c2 / c4；去掉截断来源 → c4；去掉常量扩展 → c5；去掉 lookup-hook → c2；去掉收窄规则 → c2；eliminate_insert 不收 BIT_AND → c4；去掉 PR86554 的可用性分支 → c1 / c5 / c6。夹具为避开其他未移植规则作了调整：c3 不用 `u + u`（match.pd 的 `x + x -> x * 2`）、不用 `u * u`（reassoc1 的 powi，`powmult`）、不用 `u ^ (u + 1)`（GCC 15 ranger 由操作数关系得出非零值域）；c4 不用 `u ^ (u & m)`。未移植：BIT_AND 读内存的特例、GCC 15 的左移特例（X << C 按 X * (1 << C) 取值）、try_to_simplify 中的 mprts_hook。
  1j. （已做，2026-11-11）reassoc 的减法拆分：break_up_subtract_bb（should_break_up_subtract：操作数由单用、可重结合的加法定义，或结果的唯一使用是加法、乘法或以其为被减数的减法；negate_value 对单用加法逐操作数取负，旧加法标记 visited、之后由 reassociate_bb 删除；常量操作数直接折叠；新取负语句的 uid 取插入点语句的 uid）、plus_negates（break_up 遇到的取负语句，以及 eliminate_plus_minus_pair 未消去的取负操作数）、eliminate_plus_minus_pair（x + -x → 0、x + ~x → -1，经 nop 转换比较；消去后同一下标重查并整表重跑 optimize_ops_list）与 repropagate_negates（x + -y → x - y；-x - y → -(x + y) 并再入队；y - -x → y + x）。被拆出的取负语句留在 reassoc 的输出中，由其后的 DCE 删除。支配树遍历按版本：GCC 12 的 break_up_subtract_bb / reassociate_bb 递归前序，GCC 13+ 用 LIFO 工作表；子节点取 first_dom_son 序（calculate_dominance_info 按 FOR_EACH_BB_FN 顺序 et_set_father，新子节点插在最前，即块链降序）。新夹具 `subtract.c`（10 函数）两版全阶段对齐（12.5.0 91 阶段、15.2.0 99 阶段）；s7 的 if/else 两臂各建一个取负，12.5 先给 bb4 编号、15.2 先给 bb3 编号。变异：遍历统一用 13+ 方式 → 只有 12.5 reassoc1 的 s7 失败；子节点序反转 → 两版 s7；去掉“唯一使用是乘法” → 两版 s1；去掉 negate_value 的递归 → 两版 s3；去掉 -x - y 分支 → 两版 s9；去掉 eliminate_plus_minus_pair 的入队 → 两版 8 个函数。未覆盖：y - -x 分支（更早的折叠已改写这种形式）；乘法中的取负操作数（try_special_add_to_ops / negate_result）未移植。探针另见：reassoc2 在四个及以上操作数时走 rewrite_expr_tree_parallel（未移植），s3 因此改为三个操作数。
  1i. （已做，2026-11-11）GCC 12 reassoc1 的操作数顺序：两版的 rank 相同（nn2.c 的 nn_ptr：_1 458753、t_16 458752、p.0_2 5），差别在 swap_ops_for_binary_stmt——GCC 12 还在最后三个操作数中有且只有一个是该语句的累加 PHI（is_phi_for_stmt：由一个以语句 lhs 为参数的 PHI 定义）时把它换到最前（13.3 / 14.2 / 15.2 已删去此条件），于是 12.5 的 `t_12 = _3 + t_16` 链保持原样。新夹具 `reassoc.c`（3 函数）两版全阶段对齐（12.5.0 90 阶段、15.2.0 98 阶段）；去掉该条件时 12.5 reassoc1 的 r1 / r2 失败，15.2 不变。探针另见：reassoc2 的 rewrite_expr_tree_parallel（"Width = 2"，链宽 > 1 时并行重写并把不变部分放到函数入口块）未移植；nn2.c 的 nn_diff 在 ivopts 中 GCC 用 IV 消除改写出口比较（`p_12 != e_9(D)`），本端未得到消除的 bound。
  1h. （已做，2026-11-11）LIM 的不变量外提：`opt/lim.rkt` 按 tree-ssa-loop-im.cc 移植语句与 PHI 的不变量外提（lim2 先 LOOPS_NORMAL 规范化，lim4 在循环流水线内）：mark_ssa_maybe_undefs、fill_always_executed_in（GCC 15 先内层且只接受内层循环本身总执行的块，此前外层优先、已设的头跳过）、最冷外层循环 / 更热内层循环（get_coldest_out_loop，按前置块计数）、compute_invariantness（movement_possibility、determine_max_movement、stmt_cost、set_profitable_level、rewrite_bittest）、move_computations_worker（语句移到前置边，PHI 改写为复制或 COND_EXPR，GCC 15 复用 `bool != 0`；非总执行时清值域并把有符号算术改写为无符号：rewrite_to_defined_overflow）、gsi_commit_edge_inserts。finite_loop_p 按版本：15 先看 finite_p（有正常出口时 dump "Assume loop N to be finite: …"），const / pure 与上界两分支置位 finite_p；12 先 const / pure、再上界（max_loop_iterations 估计）、finite_p 最后。版本门限（12.5 / 13.3 / 14.2 / 15.2 源码）：比较与 COND_EXPR 计为 LIM_EXPENSIVE、移位按次数保留执行 ≥ 14；returns_twice 调用不外提 ≥ 13；`bool != 0` 复用与内层优先的 always-executed ≥ 15。随之修正：alias.rkt maybe_skip_until 遇到 clobber 即失败（GCC 以 TR_DISAMBIGUATE 调用 translate，从不翻译引用；原实现在 PHI 续接里经 VN 的 covering-store 翻译插入了 `(*_3, .MEM_8) → _5`，fre3 因此把 l8 的存储当作冗余删除）；state.rkt ssa-queue-release 同时清掉该版本的值域信息（release_ssa_name_fn 对节点 memset，复用的版本不带旧值域；原实现使 ivopts 复用的 `ivtmp.58_6` 继承 bittest 删除语句的掩码，dom3 把 IV 当成 0）；range-op 补 operator_lshift::fold_range（get_shift_range、常数次数改为环绕乘法、wi_fold 的界内叉积）；ch2（≥ 14）复制头后判断 "Peeled all exits" 时，内层循环中的块要求其所在的内层循环 finite_p（niter-bounds.rkt 的 'finite-loops 标记），原实现对内层循环一律判为不精确（l8 外层循环的上界在 15.2 因此少减 1）。未移植（推断：现有夹具不触发）：存储外提（do_store_motion）与内存引用分析——load 只经其 VUSE 判不变（MEM_ANALYZABLE 为假：循环内无任何存储时才外提，GCC 还会证明与循环内存储无关）；rewrite_reciprocal；事务内存。新夹具 `lim.c`（8 函数）两版全阶段对齐（12.5.0 90 阶段、15.2.0 98 阶段）；GCC 15 外提 l1–l5、l7、l8 的语句（l2 的 `p != q` 只在 15），GCC 12 外提 l1、l3–l5、l7（shifttmp）、l8。
  1g. （已做，2026-11-11）ethread：`opt/threadbackward.rkt` 按源码移植 tree-ssa-threadbackward.cc 的 back_threader（BT_NONE：按体积优化，路径上复制的 insn 数减去出口分支须 ≤ 1）与 tree-ssa-threadupdate.cc 的 back_jt_path_registry（update_cfg、duplicate_thread_path：copy_bbs 的块复制与边重定向、离开路径的边回到原块、末块去掉分支只留一条 always 边、入口边重定向与 flush_pending_stmts、add_phi_args_after_copy、adjust_paths_after_duplication；边按对象跟踪）。版本：GCC 12 为旧搜索（compute_imports 用求解器上一条路径、resolve_phi 永久加入 imports、profitable_path_p 在注册前后各一次、param_max_fsm_thread_length、PHI 计数、落入已访问块的边视为不可达）；13 / 14 / 15 为新搜索（possibly_profitable_path_p + profitable_path_p、OVERALL_PATHS 上限 64、局部定义换成其 range-op 操作数）；13 仍按名字计 PHI；13 / 14 的已访问检查在入口，15 在继续搜索的条件里（13.3 / 14.2 / 15.2 源码 diff 确认）。路径求解器 `ranger.rkt rg-path-query` 增加非 resolve 模式（路径外名字取全局值域、入口 PHI 用全局值折叠：≥ 13 问 ranger，12 问本查询；UNDEFINED 记为路径不可达），并按源码顺序在导出之后做 adjust_for_non_null_uses、PHI 同时求值。随之移植 pass_merge_phi（`opt/mergephi.rkt`，mergephi1/2/3；12.5 与 15.2 同码）；修正 cfg.rkt replace-uses-by 的 use 链序：FOR_EACH_IMM_USE_STMT 自新到旧处理旧名字的 use，逐个重链到新名字表头，被替换处的新戳记按旧戳记降序分配（ethread 后 t4 的 modref1 依赖此序）；forwprop 补 forward_propagate_into_gimple_cond 的 "Replaced '…' with '…'" 输出、`_Bool == 0` / `_Bool != 1` 换边规范化、`(T) b != 0` 折成 `b`、比较结果与 0 比较时操作数可为指针（取反只限整数 / 指针）——这四处与源码一致但现有夹具未覆盖（推断）。新夹具 `ethread.c`（7 函数）两版全阶段对齐（12.5.0 91 阶段、15.2.0 99 阶段），GCC 15 线程化 11 条路径、GCC 12 线程化 9 条（t4 因 PHI 计数被拒）；分别撤掉：ethread → 两版 ethread 阶段全部函数失败；GCC 12 的 PHI 计数 → 12.5 t4 被错误线程化；求解器改 resolve 模式 → 两版 t4 / t6；mergephi2 → 两版 t7；replace-uses-by 戳记顺序反转 → 15.2 modref1 的 t4。探针暴露、未移植：phiopt（nn.c 的 nn_branch 在 phiopt2 把 0 / -1 PHI 改成 `-(int)(p == 0)`）、uncprop、forwprop 中 bool 转 int 的条件经 fold_stmt 静默化简（match.pd 的 fold_widened_comparison 与 12 / 15 不同的条件规则：12 中 `(ne bool 0)` 先命中 bool_var 规则）；
  1f. （已做，2026-11-11）VN 的取负匹配（visit_nary_op 的 MULT_EXPR / RDIV_EXPR / 有符号 TRUNC_DIV_EXPR，12.5 与 15.2 同码）：`([-]a) {*,/} ([-])b` 与已有的 `v = a {*,/} b` 匹配，值为 `-v`；先取负操作数 0 再取负操作数 1。随之移植 vn_nary_build_or_lookup_1（simplify 时先 vn_valueize 再以 lseq NULL 重新化简，值结果取 SSA_VAL；否则查 n 元表；insert 时为缺失的表达式建新 SSA 名，值编号为自身、入表、记为 needs_insertion）与 eliminate_insert（无 leader 时在语句前按操作数的 leader 重建 `-leader`；gimple_build 写入新序列时用 gimple_build_valueize，只跟随不在块内的定义，即不看 IL 中的定义）。释放顺序按源码：eliminate_cleanup 的 release_defs（出栈顺序，语句的 VDEF 先于 SSA lhs），之后 free_rpo_vn 按版本升序释放 needs_insertion 名。版本差异：GCC ≥ 13.1 的 eliminate_stmt 不把无使用的定义放入可用表（"avoid picking up dead defs"），GCC 12 全部放入——12.5 的 fre3 因此用 forwprop2 留下的死定义 `a_3` 重建 `-a_3`。match.pd 的 `-(A * B) -> A * -B`（有符号、`single_use (@0)`、negate_expr_p：可无溢出取负的常量或由 NEGATE_EXPR 定义的名字；12.5 与 15.2 同码）也已移植。新夹具 `vnneg.c`（9 函数）两版全阶段对齐（12.5.0 81 阶段、15.2.0 89 阶段）；分别撤掉：取负匹配 → 两版 fre1 8 个函数失败；eliminate_insert 跟随 IL 定义 → 两版 fre1 的 n3 / n7 / n8；GCC 12 也跳过死定义 → 12.5 fre3 的 n8；`-(A * B)` → 两版 forwprop2 的 n8。释放顺序未经突变验证（推断：fre1 的释放在 release_ssa 压缩编号前没有被后续分配观察到）。未移植：visit_nary_op 的转换 / 收窄 / BIT_AND 读 / BIT_FIELD_REF / （≥ 15）左移特例，eliminate_insert 的 VIEW_CONVERT / BIT_FIELD_REF / BIT_AND 分支，`-(A / B)` 的 rdiv 规则与浮点 negate_expr_p，vn_lookup_simplify_result 作为 mprts_hook 在化简中途查表；
  1a. （已做，2026-11-10）ranger 的非空推断：GCC 13 起按 gimple-range-infer.cc（infer_range_manager 的按需 use 扫描；接入 ranger_cache::edge_range、range_from_dom、gimple_ranger::range_on_edge、路径查询的 range_defined_in_block 与 adjust_for_non_null_uses），GCC 12 按 non_null_ref（只限指针；adjust_range 只去掉含 0 值域中的 0；range_from_dom 只把 VARYING 变为非零；range_on_entry 沿支配树查）。GCC 12 的 DOM 实际用 evrp_range_analyzer，本端以 ranger 代替，并补上 EVRP 的同块规则（推断语句之后，含该语句）。新夹具 `nonnull.c`（4 个函数）两版全阶段对齐；去掉推断时两版 nn_pre 的 dom2 均失败。未移植：nonnull / nonnull_if_nonzero 属性（插件未导出属性参数，遇到时报错）、IFN_ASSUME、指针值域的导出（SSA_NAME_PTR_INFO 非空位与 PTA 的 pt.null，GCC 15 打印 [prange] 行）。探针另见：LIM 未外提 `p != q`（15.2）、GCC 12 reassoc1 的 rank 顺序、ethread（后向线程化）未移植；
  2. （已做，2026-11-08）`determine_unlikely_bbs`：插件导出 `DECL_ATTRIBUTES` / `TYPE_ATTRIBUTES` 的属性名与 builtin 编码，`abort` 的 cold 使其块计数为精确 0（`[count: 0]`）；
  3. （已做，2026-11-08）估频中自递归调用块的频率封顶（12.5 与 15.2 都有），以及 `pass_rebuild_frequencies` 的一致性检查与重估（原为恒打印 "Profile is consistent" 的桩）。
- 未改的模型限制：每条语句只有一个 use stamp（GCC 的 SET_USE 只重链一个操作数）；forwprop 的删除顺序仍按"未记录名字降序"入释放队列。

## 6. 执行顺序与依赖

```
Phase 0 ──> Phase 1 ──> Phase 2 ──> Phase 3 ──> Phase 5 / Phase 6
                 └──────> Phase 4（与 2/3 独立，可并行）
Phase 6.1 插件（独立目录）不依赖任何 Phase，可立即并行启动；6.2 依赖 Phase 2.4（自有 prefab BlockId）与 Phase 3.3（pass 框架接入）。
```

Phase 0 之前不能跑任何测试，是唯一的硬前置。Phase 1 #3（支配 RPO）可能改变 SSA 输出，必须在 Phase 3 拆分前完成，否则拆分的"输出 equal?"验收基线会漂移。

## 7. 提交约定（沿用现有）

- 每个 commit 的 message 以 `(FEAT|FIX|REFACT|REFACTOR|TEST "subject" "body")` 形式同步写入根目录 `.commit`。
- body 末尾列 `Modified:` 文件清单与测试计数变化（如 `258 → 260 (+2)`）。
- 提交前至少跑本阶段验收命令。

## 8. 决策记录

### 2026-11-05

1. **prefab struct 保留**。IR 中的引用尽可能以 typed id（`VarId`、`BlockId`、`NodeId` 等 prefab 包装的整数）存储，保证 `write`/`read` 可序列化、可持久化。Phase 2.4 的同名冲突按"加前缀、仍为 prefab"处理，不改用非 prefab。
2. **`component/aarch64/backend/emit.rkt` 的缺陷挂起**（Phase 4 #2-#5 不修）。后端不再走直出汇编文本模式，未来接入 rktasm。Phase 4 只保留 parser（#1、#6）、liveness/regalloc（#7、#8）、interp（#9）项。
3. **pass 框架保留**（Phase 3.3 选项 A）：`run-pass` 校验 `requires`，java 与 aarch64-asm pipeline 接入 `pass.rkt`。
4. **新开发方向**：GCC 插件导出 AST/GIMPLE，接入当前框架作为新前端（对齐细节见 Phase 6，待确认）。
5. **ordered-map 不保留**，按键类型换成 `racket/intmap` / 不可变 hash；typed-id 键用 `idmap`（intmap 存储，见 Phase 0.2）。标准库已有的 pvector 函数优先于自有版本（`pvector-map`/`pvector-filter` 等按标准库参数顺序：pvector 在前）。
6. **GCC 前端走 GENERIC**（`PLUGIN_PRE_GENERICIZE`，逐函数），追求保留尽可能多的原始 AST 信息；GIMPLE 导出不做。模块名 `gccast`。
7. **只支持 GCC 15**（本机 Homebrew gcc-15 15.2.0）。
8. **插件独立目录、独立开发、独立许可证（GPLv3 兼容）**，只负责序列化中间表示，不含任何分析。
9. 类型信息放 `Cfg-info` 中 `VarId → type` 的 intmap。
10. 内存状态边：AST 无虚拟操作数；在 lowering 之后线程化内存状态，再由 cfg-to-rvsdg 建状态边。Java 链路目前也没有内存状态边（已验证 `cfg-to-rvsdg.rkt` 无 state 处理，仅有 `current-exn-out`），该工作对两个前端共用。
11. **GCC 插件源码由 Racket 生成器按版本生成**（细节见 6.1），本机以 gcc-15 为主、gcc@12 作第二版本做兼容验证。
12. **GENERIC → GIMPLE 降级按 GCC trunk 算法逐函数改写**（6.3），用 gcc-15 的 `-fdump-tree-*` 作对齐基准；在 `alpha` 分支开发。
14. **优化做在 GIMPLE 层，逐 pass 对齐 GCC -O1 的 dump**（2026-11-06，用户在 RVSDG 层优化 / GIMPLE 层对齐 / 先只做兼容层三案中选定）。Java 链路暂不推进；RVSDG 侧只保证能承接。见 Phase 7。
13. **GIMPLE 层改为持久化数据 + 纯函数式状态线程，并泛化 SSA / CFG→RVSDG 算法**（2026-11-06，设计见 `doc/gimple-functional-ir.md`）。可变的 `src/component/gccast/` 是移植期权宜，按阶段 S1–S6 替换为 `src/kernel/ir/gimple/` + `src/component/gimple/`，每阶段以现有 dump 对齐测试验收。用户在"持久化值 + 命令式算法"与"纯函数式状态线程"两案中选了后者。
