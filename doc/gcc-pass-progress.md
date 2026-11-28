# GCC -O1 流水线对照表：移植进展（完整清单）

更新：2026-11-28。

## 0. 数据来源与口径

- **pass 清单**：`gcc-15 -O1 -fdump-passes` 与 `gcc-12 -O1 -fdump-passes`（Homebrew gcc 15.2.0 / gcc@12 12.5.0）打印的完整 pass 树，含 gate 关闭的 pass。这是 GCC 对 `passes.def` 的实例化结果。此前版本的表只列了夹具实际产生 dump 文件的 pass，漏掉了无 dump 名的 `*` pass 与 gate 关闭的 pass。
- **passes.def 规模**（`gcc.git` 的 releases/gcc-15 与 releases/gcc-12 分支）：NEXT_PASS / INSERT_PASS 条目 426（gcc-15）、406（gcc-12）；不同 pass 名 294（gcc-15）。-fdump-passes 展开为 388 个实例（gcc-15）、360 个（gcc-12）。
- **优化开关**：`gcc-15 -O{0,1,2,3} -Q --help=optimizers`：275 个开关；-O0 启用 54，-O1 新增 43（共 96），-O2 再增 46（共 142），-O3 再增 14（共 156），135 个在 -O0 到 -O3 下都不默认启用。另有 316 个 `--param`，不在本表。
- **对齐判据**：`src/component/gimple/o1-test.rkt`，187 夹具（basic.c、calls.c、struct.c、ccp.c、thread.c、sink.c、audit.c、nonnull.c、slsr.c、factor.c、vnneg.c、ethread.c、lim.c、reassoc.c、subtract.c、vnconv.c、rpar.c、rauid.c、prange.c、mneg.c、vnshl.c、xplusx.c、mulrule.c、cpsu.c、ccpsu.c、ccpcond.c、ccpfga.c、constagg.c、ehlower.c、noret.c、addrtk.c、sccopy.c、domord.c、domord2.c、aexec.c、divmod.c、divrng.c、nullret.c、boolnot.c、shared.c、analyze.c、used.c、ipaloop.c、callheur.c、fnspec.c、ptrquery.c、latches.c、phiopt.c、phiminmax.c、phiabs.c、phifactor.c、inlvop.c、inltopo.c、uselist.c、ccpalloc.c、inlparm.c、chstatic.c、inlcnt.c、strlenrng.c、initcond.c、cdtor.c、cdtor2.c、cdtor3.c、cdtor4.c、cdtor5.c、deadloop.c、unrolldia.c、ivfixed.c、complit.c、stdiofold.c、stdiokeep.c、einl.c、fresz.c、remuxpat.c、ipainl.c、chkfold.c、vrphi.c、objsize.c、attrs.c、userfmt.c、swtree.c、memfold.c、constpool.c、ctorclear.c、fwaddr.c、negsub.c、domload.c、strphi.c、dom12thr.c、useorder.c、clobrm.c、memchk.c、memal.c、objsz.c、cmpmerge.c、loopsib.c、loopnum.c、ivscale.c、domrng.c、ivexpand.c、peeled.c、lcvirt.c、dcevuse.c、thrrt.c、accattr.c、domhdr.c、inlloop.c、unionctor.c、ivouter.c、domrq.c、finitep.c、stackinl.c、relorder.c、ivspeed.c、scevrange.c、localalign.c、profscale.c、coldch.c、vnskip.c、escloc.c、dsekill.c、ipasum.c、coldpred.c、sracand.c、icomb.c、ctrlalt.c、aggarg.c、cpreeval.c、cpreeval2.c、inlunused.c、dom12nn.c、nitstep.c、orpred.c、muxflags.c、sra2.c、alwinl.c、tcmain.c、localext.c、strchk.c、shcount.c、fnaddr.c、inlcanon.c、inlprob.c、noexit.c、ipapc.c、nestinl.c、memalias.c、laddr.c、ptrcmp.c、nonnullthr.c、chfold.c、thrmerge.c、reassocpd.c、latchvop.c、infloop.c、ifcvar.c、noretnd.c、chuse.c、ivptr.c、modparm.c、scevsplit.c、ccpcap.c、assocsub.c、ivarr.c、snpchk.c、shmask.c、inlstatic.c、anonu.c、einlpred.c、vnpd.c、phipred.c、domsing.c、mmcmp.c、dommm.c、loopord.c、constagg.c、swpre.c、swdense.c、dsetrim.c、mcchk.c、callclob.c、notand.c、swstr.c、loopphi.c、cstore.c、ptrnn.c、rtest.c）× 2 版本逐函数比较 dump（去掉 `;;` 行；SSA 版本号与临时量编号按原样比较，只把 D.N 的 uid 重新编号）。状态：**完成** = 已移植且对齐；**恒等** = 未移植算法、夹具上 GCC 不改变函数、dump 对齐（换夹具可能触发差异）；**未移植**；**不比较** = 无函数 dump 或夹具上无效果；**范围外** = IPA 跨函数 / RTL 后端（后端为自有 aarch64）；**gate 关闭** = -O1 下 GCC 不执行。
；ctorclear.c 只比较 dse1 之前的阶段（dse1 以恒等运行：DSE 对清零存储的部分死区裁剪未移植）
- **执行与否**：`-fdump-passes` 在编译任何函数之前对每个 gate 求值一次，所以看函数的 gate（循环 pass、postreload）打印 OFF，而关闭分组里的子 pass 可能打印 ON。GIMPLE pass 改用夹具的 dump 文件判定：4 个夹具中任一个有该 pass 的 dump 文件即为执行；两者不一致时 gcc-15 列写成 `ON（实际未执行）` / `OFF（实际执行）`。IPA、RTL 与无 dump 名的 pass 仍按 `-fdump-passes`。统计表的“执行 / 不执行”按此口径。

## 1. 统计（gcc-15 pass 树实例，-O1）

| 类别 | 执行 | 不执行 | 完成 | 恒等 | 未移植（执行） |
|---|---|---|---|---|---|
| GIMPLE（tree-） | 110 | 116 | 70 | 29 | 0 |
| IPA（ipa-） | 19 | 17 | 4 | 0 | 0 |
| RTL（rtl-） | 49 | 45 | 0 | 0 | 0 |
| 无 dump 名（*） | 20 | 12 | 1 | 0 | 0 |
| 合计 | 198 | 190 | 75 | 29 | 0 |

完成的 pass 覆盖 early 序列（`ipa-build_ssa_passes` + `ipa-opt_local_passes`）到 `tree-release_ssa`，IPA 阶段的子集（inline into all callers、static 变量 readonly 发现、符号移除；见 `opt/ipa.rkt`、`opt/inline.rkt`），以及 `all_optimizations` 从 ccp2 到 optimized（其间每个 -O1 执行的 pass 都是完成或恒等）；晚期 GIMPLE 序列全部完成或恒等。 gimplify（`-fdump-tree-gimple`，不是 pass）与 genericize 已完成并对齐。

## 2. 夹具上真正改变代码的晚期 pass（release_ssa 之后）

按 dump 两两比较函数体得到（`;;` 行与函数之间的消息不计）；没有列出的晚期 pass 在该夹具上是恒等的（对齐时只需输出与前一 pass 相同的 dump）。这是晚期序列的移植优先级依据。gcc-12 的 dump 编号与 gcc-15 不同，两表分列。

**gcc-15**

| 夹具 | 改变代码的 pass |
|---|---|
| basic.c | `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `151t.lim2`, `161t.loop`, `162t.loopinit`, `165t.sccp`, `168t.cddce2`, `169t.ivcanon`, `186t.cunroll`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `211t.ccp4`, `214t.dce7` |
| calls.c | `100t.fixup_cfg3`, `117t.forwprop2`, `126t.dce2`, `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| struct.c | `109t.ccp2`, `129t.cselim`, `140t.dom2`, `143t.reassoc1`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `198t.switchlower1`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `215t.forwprop4`, `224t.crited1`, `270t.optimized` |
| ccp.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `165t.sccp`, `168t.cddce2`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `207t.dom3`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| thread.c | `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| sink.c | `154t.sink1` |
| audit.c | `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `202t.slsr`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| nonnull.c | `135t.ch2`, `140t.dom2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| slsr.c | `135t.ch2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `202t.slsr`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| factor.c | `117t.forwprop2`, `126t.dce2`, `143t.reassoc1`, `145t.forwprop3`, `201t.reassoc2`, `215t.forwprop4` |
| vnneg.c | `117t.forwprop2`, `126t.dce2`, `143t.reassoc1`, `145t.forwprop3`, `201t.reassoc2`, `202t.slsr`, `215t.forwprop4` |
| ethread.c | `121t.mergephi2`, `135t.ch2`, `140t.dom2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `208t.strlen1`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| lim.c | `135t.ch2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `192t.lim4`, `193t.loopdone`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| reassoc.c | `135t.ch2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| subtract.c | `135t.ch2`, `143t.reassoc1`, `144t.dce3`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| vnconv.c | `120t.fre3`, `143t.reassoc1`, `145t.forwprop3`, `154t.sink1`, `197t.veclower21`, `201t.reassoc2`, `215t.forwprop4`, `224t.crited1`, `270t.optimized` |
| rpar.c | `135t.ch2`, `143t.reassoc1`, `144t.dce3`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `208t.strlen1`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| rauid.c | `143t.reassoc1`, `145t.forwprop3`, `201t.reassoc2`, `214t.dce7`, `215t.forwprop4` |
| prange.c | `135t.ch2`, `140t.dom2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `169t.ivcanon`, `186t.cunroll`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| mneg.c | `135t.ch2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| vnshl.c | `135t.ch2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `208t.strlen1`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| xplusx.c | `135t.ch2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `191t.ivopts`, `192t.lim4`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `202t.slsr`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| mulrule.c | `143t.reassoc1`, `144t.dce3`, `145t.forwprop3`, `201t.reassoc2`, `213t.dse5`, `214t.dce7`, `215t.forwprop4` |
| cpsu.c | `140t.dom2`, `141t.copyprop2`, `143t.reassoc1`, `144t.dce3`, `145t.forwprop3`, `154t.sink1`, `197t.veclower21`, `201t.reassoc2`, `214t.dce7`, `215t.forwprop4`, `224t.crited1`, `270t.optimized` |
| ccpsu.c |  |
| ccpcond.c | `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| ccpfga.c |  |
| constagg.c |  |
| ehlower.c | `109t.ccp2`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `151t.lim2`, `154t.sink1`, `158t.dse3`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| noret.c |  |
| addrtk.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| sccopy.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| domord.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| domord2.c | `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| aexec.c | `135t.ch2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| divmod.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| divrng.c | `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `144t.dce3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| nullret.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `198t.switchlower1`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| boolnot.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `208t.strlen1`, `216t.sink2`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| shared.c | `202t.slsr`, `207t.dom3`, `211t.ccp4`, `213t.dse5` |
| analyze.c | `100t.fixup_cfg3`, `109t.ccp2`, `120t.fre3`, `126t.dce2` |
| used.c | `100t.fixup_cfg3`, `109t.ccp2`, `120t.fre3`, `126t.dce2` |
| ipaloop.c | `100t.fixup_cfg3`, `109t.ccp2`, `117t.forwprop2`, `129t.cselim`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `193t.loopdone`, `208t.strlen1`, `216t.sink2`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| callheur.c | `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| fnspec.c | `154t.sink1`, `197t.veclower21`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| ptrquery.c | `154t.sink1`, `197t.veclower21`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| latches.c | `109t.ccp2`, `121t.mergephi2`, `129t.cselim`, `130t.copyprop1`, `132t.mergephi3`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `201t.reassoc2`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| phiopt.c | `109t.ccp2`, `121t.mergephi2`, `129t.cselim`, `130t.copyprop1`, `132t.mergephi3`, `133t.phiopt2`, `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `208t.strlen1`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| phiminmax.c | `125t.dse2`, `126t.dce2`, `133t.phiopt2`, `143t.reassoc1`, `145t.forwprop3`, `201t.reassoc2`, `214t.dce7`, `215t.forwprop4` |
| phiabs.c | `133t.phiopt2`, `154t.sink1`, `197t.veclower21`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| phifactor.c | `133t.phiopt2`, `144t.dce3`, `154t.sink1`, `197t.veclower21`, `214t.dce7`, `216t.sink2`, `217t.phiopt4`, `222t.sccopy2`, `224t.crited1`, `270t.optimized` |
| inlvop.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `151t.lim2`, `162t.loopinit`, `169t.ivcanon`, `186t.cunroll`, `201t.reassoc2`, `207t.dom3`, `211t.ccp4`, `214t.dce7` |
| inltopo.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `151t.lim2`, `162t.loopinit`, `169t.ivcanon`, `186t.cunroll`, `201t.reassoc2`, `207t.dom3`, `211t.ccp4`, `214t.dce7` |
| uselist.c | `100t.fixup_cfg3`, `109t.ccp2`, `117t.forwprop2`, `129t.cselim`, `135t.ch2`, `151t.lim2`, `154t.sink1`, `193t.loopdone`, `208t.strlen1`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| ccpalloc.c | `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| inlparm.c | `100t.fixup_cfg3`, `117t.forwprop2`, `126t.dce2`, `135t.ch2`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `193t.loopdone`, `208t.strlen1`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| chstatic.c | `100t.fixup_cfg3`, `135t.ch2`, `140t.dom2`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `193t.loopdone`, `208t.strlen1`, `216t.sink2`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| inlcnt.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2`, `129t.cselim`, `135t.ch2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `192t.lim4`, `193t.loopdone`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| strlenrng.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| initcond.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| cdtor.c | `100t.fixup_cfg3`, `117t.forwprop2`, `126t.dce2`, `154t.sink1`, `197t.veclower21`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| cdtor2.c | `100t.fixup_cfg3`, `120t.fre3` |
| cdtor3.c |  |
| cdtor4.c | `100t.fixup_cfg3` |
| cdtor5.c | `100t.fixup_cfg3`, `117t.forwprop2`, `126t.dce2`, `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `213t.dse5`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| deadloop.c | `161t.loop`, `194t.no_loop`, `197t.veclower21` |
| unrolldia.c | `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `201t.reassoc2`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| ivfixed.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| complit.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| stdiofold.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `165t.sccp`, `173t.copyprop3`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| stdiokeep.c | `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| einl.c | `100t.fixup_cfg3`, `109t.ccp2`, `117t.forwprop2`, `126t.dce2`, `135t.ch2`, `140t.dom2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| fresz.c | `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| remuxpat.c | `100t.fixup_cfg3`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| ipainl.c | `100t.fixup_cfg3`, `109t.ccp2`, `117t.forwprop2`, `120t.fre3`, `126t.dce2`, `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `202t.slsr`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| chkfold.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2`, `208t.strlen1` |
| vrphi.c | `109t.ccp2`, `140t.dom2`, `141t.copyprop2`, `144t.dce3`, `145t.forwprop3`, `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| objsize.c | `143t.reassoc1`, `145t.forwprop3`, `201t.reassoc2`, `215t.forwprop4` |
| attrs.c | `100t.fixup_cfg3`, `117t.forwprop2`, `126t.dce2` |
| userfmt.c |  |
| swtree.c | `100t.fixup_cfg3`, `117t.forwprop2`, `126t.dce2`, `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `198t.switchlower1`, `207t.dom3`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| memfold.c | `208t.strlen1` |
| constpool.c |  |
| ctorclear.c |  |
| fwaddr.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `169t.ivcanon`, `186t.cunroll`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `202t.slsr`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| negsub.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2`, `129t.cselim`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `143t.reassoc1`, `144t.dce3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `208t.strlen1`, `213t.dse5`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| domload.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| strphi.c | `140t.dom2`, `141t.copyprop2`, `154t.sink1`, `197t.veclower21`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| dom12thr.c | `140t.dom2`, `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| useorder.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `208t.strlen1`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| clobrm.c |  |
| memchk.c |  |
| memal.c |  |
| objsz.c | `110t.objsz1`, `117t.forwprop2`, `120t.fre3`, `126t.dce2`, `135t.ch2`, `140t.dom2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| cmpmerge.c | `109t.ccp2`, `121t.mergephi2`, `129t.cselim`, `130t.copyprop1`, `132t.mergephi3`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `143t.reassoc1`, `144t.dce3`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| loopsib.c | `140t.dom2`, `151t.lim2`, `191t.ivopts`, `193t.loopdone`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| loopnum.c | `100t.fixup_cfg3`, `135t.ch2`, `140t.dom2`, `143t.reassoc1`, `144t.dce3`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| ivscale.c | `135t.ch2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `191t.ivopts`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| domrng.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `191t.ivopts`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| ivexpand.c | `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `143t.reassoc1`, `144t.dce3`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| peeled.c | `135t.ch2`, `144t.dce3`, `151t.lim2`, `154t.sink1`, `191t.ivopts`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| lcvirt.c | `100t.fixup_cfg3`, `135t.ch2`, `140t.dom2`, `151t.lim2`, `154t.sink1`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `208t.strlen1`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| dcevuse.c |  |
| thrrt.c | `135t.ch2`, `140t.dom2`, `147t.ccp3`, `151t.lim2`, `154t.sink1`, `158t.dse3`, `162t.loopinit`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `214t.dce7`, `216t.sink2`, `221t.cddce3`, `222t.sccopy2`, `224t.crited1`, `270t.optimized` |
| accattr.c | `110t.objsz1`, `154t.sink1`, `197t.veclower21`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| domhdr.c | `100t.fixup_cfg3`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| inlloop.c | `100t.fixup_cfg3`, `109t.ccp2`, `129t.cselim`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `224t.crited1`, `270t.optimized` |
| unionctor.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2`, `129t.cselim`, `135t.ch2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| ivouter.c | `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `169t.ivcanon`, `191t.ivopts`, `192t.lim4`, `193t.loopdone`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| domrq.c | `135t.ch2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| finitep.c | `135t.ch2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| stackinl.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2` |
| relorder.c | `100t.fixup_cfg3`, `109t.ccp2`, `113t.rebuild_frequencies1`, `126t.dce2`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| ivspeed.c | `100t.fixup_cfg3`, `109t.ccp2`, `129t.cselim`, `135t.ch2`, `140t.dom2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| scevrange.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| localalign.c | `109t.ccp2` |
| profscale.c | `100t.fixup_cfg3`, `109t.ccp2`, `113t.rebuild_frequencies1`, `126t.dce2`, `129t.cselim`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| coldch.c | `100t.fixup_cfg3`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| vnskip.c |  |
| escloc.c |  |
| dsekill.c | `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| ipasum.c |  |
| coldpred.c | `100t.fixup_cfg3`, `109t.ccp2`, `121t.mergephi2`, `129t.cselim`, `130t.copyprop1`, `132t.mergephi3`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `144t.dce3`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `222t.sccopy2`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| sracand.c | `100t.fixup_cfg3`, `109t.ccp2`, `117t.forwprop2`, `126t.dce2`, `140t.dom2`, `141t.copyprop2`, `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| icomb.c | `131t.ifcombine`, `140t.dom2`, `141t.copyprop2`, `143t.reassoc1`, `145t.forwprop3`, `154t.sink1`, `197t.veclower21`, `201t.reassoc2`, `215t.forwprop4`, `224t.crited1`, `270t.optimized` |
| ctrlalt.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2`, `129t.cselim`, `135t.ch2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| aggarg.c |  |
| cpreeval.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `207t.dom3`, `208t.strlen1`, `213t.dse5`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| cpreeval2.c |  |
| inlunused.c | `100t.fixup_cfg3`, `109t.ccp2`, `117t.forwprop2`, `125t.dse2`, `126t.dce2`, `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| dom12nn.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `144t.dce3`, `151t.lim2`, `154t.sink1`, `191t.ivopts`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| nitstep.c | `135t.ch2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| orpred.c | `121t.mergephi2`, `129t.cselim`, `130t.copyprop1`, `132t.mergephi3`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `143t.reassoc1`, `144t.dce3`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `193t.loopdone`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| muxflags.c | `100t.fixup_cfg3`, `140t.dom2`, `141t.copyprop2`, `144t.dce3`, `154t.sink1`, `197t.veclower21`, `207t.dom3`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| sra2.c |  |
| alwinl.c | `100t.fixup_cfg3`, `140t.dom2`, `141t.copyprop2` |
| tcmain.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2`, `129t.cselim`, `131t.ifcombine`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `215t.forwprop4`, `224t.crited1`, `270t.optimized` |
| localext.c |  |
| strchk.c |  |
| shcount.c |  |
| fnaddr.c | `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| inlcanon.c | `100t.fixup_cfg3` |
| inlprob.c | `100t.fixup_cfg3`, `133t.phiopt2`, `154t.sink1`, `197t.veclower21`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| noexit.c | `140t.dom2`, `154t.sink1`, `161t.loop`, `194t.no_loop`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| ipapc.c |  |
| nestinl.c | `100t.fixup_cfg3`, `135t.ch2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `193t.loopdone`, `208t.strlen1`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| memalias.c | `100t.fixup_cfg3`, `117t.forwprop2`, `135t.ch2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| laddr.c | `100t.fixup_cfg3`, `117t.forwprop2`, `135t.ch2`, `145t.forwprop3`, `150t.laddress`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| ptrcmp.c | `154t.sink1`, `197t.veclower21`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| nonnullthr.c | `140t.dom2`, `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| chfold.c | `100t.fixup_cfg3`, `135t.ch2`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| thrmerge.c | `140t.dom2`, `141t.copyprop2`, `144t.dce3`, `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| reassocpd.c | `140t.dom2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `193t.loopdone`, `201t.reassoc2`, `202t.slsr`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `213t.dse5`, `215t.forwprop4`, `216t.sink2` |
| latchvop.c | `109t.ccp2`, `121t.mergephi2`, `129t.cselim`, `132t.mergephi3`, `135t.ch2`, `140t.dom2`, `154t.sink1`, `193t.loopdone`, `224t.crited1`, `270t.optimized` |
| infloop.c | `100t.fixup_cfg3`, `121t.mergephi2`, `129t.cselim`, `132t.mergephi3`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `144t.dce3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| ifcvar.c | `100t.fixup_cfg3`, `131t.ifcombine`, `135t.ch2`, `140t.dom2`, `143t.reassoc1`, `144t.dce3`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `201t.reassoc2`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| noretnd.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2`, `129t.cselim`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `144t.dce3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `193t.loopdone`, `208t.strlen1`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| chuse.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `193t.loopdone`, `208t.strlen1`, `216t.sink2`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| ivptr.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| modparm.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| scevsplit.c | `109t.ccp2`, `121t.mergephi2`, `129t.cselim`, `130t.copyprop1`, `132t.mergephi3`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `165t.sccp`, `191t.ivopts`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| ccpcap.c | `154t.sink1`, `197t.veclower21`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| assocsub.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `191t.ivopts`, `193t.loopdone`, `207t.dom3`, `208t.strlen1`, `213t.dse5`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| ivarr.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `191t.ivopts`, `193t.loopdone`, `201t.reassoc2`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| snpchk.c |  |
| shmask.c | `135t.ch2`, `151t.lim2`, `154t.sink1`, `161t.loop`, `191t.ivopts`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `207t.dom3`, `208t.strlen1`, `211t.ccp4`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| inlstatic.c | `100t.fixup_cfg3`, `109t.ccp2`, `126t.dce2` |
| anonu.c | `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| einlpred.c | `100t.fixup_cfg3`, `109t.ccp2`, `117t.forwprop2`, `126t.dce2`, `143t.reassoc1`, `145t.forwprop3`, `154t.sink1`, `197t.veclower21`, `201t.reassoc2`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| vnpd.c |  |
| phipred.c | `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| domsing.c | `140t.dom2`, `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| mmcmp.c | `133t.phiopt2`, `143t.reassoc1`, `145t.forwprop3`, `201t.reassoc2`, `215t.forwprop4` |
| dommm.c | `140t.dom2`, `141t.copyprop2`, `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| loopord.c | `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `151t.lim2`, `154t.sink1`, `191t.ivopts`, `193t.loopdone`, `208t.strlen1`, `214t.dce7`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| constagg.c |  |
| swpre.c | `109t.ccp2`, `129t.cselim`, `135t.ch2`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `198t.switchlower1`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| swdense.c | `154t.sink1`, `197t.veclower21`, `198t.switchlower1`, `207t.dom3`, `224t.crited1`, `270t.optimized` |
| dsetrim.c |  |
| mcchk.c | `145t.forwprop3`, `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| callclob.c | `154t.sink1`, `197t.veclower21`, `224t.crited1`, `270t.optimized` |
| notand.c | `133t.phiopt2`, `145t.forwprop3`, `154t.sink1`, `197t.veclower21`, `214t.dce7`, `224t.crited1`, `228t.uncprop1`, `270t.optimized` |
| swstr.c | `154t.sink1`, `197t.veclower21`, `198t.switchlower1`, `224t.crited1`, `270t.optimized` |
| loopphi.c | `109t.ccp2`, `121t.mergephi2`, `129t.cselim`, `130t.copyprop1`, `132t.mergephi3`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `151t.lim2`, `154t.sink1`, `169t.ivcanon`, `191t.ivopts`, `193t.loopdone`, `198t.switchlower1`, `208t.strlen1`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| cstore.c | `109t.ccp2`, `121t.mergephi2`, `129t.cselim`, `130t.copyprop1`, `135t.ch2`, `140t.dom2`, `141t.copyprop2`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `158t.dse3`, `161t.loop`, `162t.loopinit`, `169t.ivcanon`, `186t.cunroll`, `193t.loopdone`, `194t.no_loop`, `197t.veclower21`, `207t.dom3`, `211t.ccp4`, `213t.dse5`, `214t.dce7`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| ptrnn.c | `100t.fixup_cfg3`, `129t.cselim`, `131t.ifcombine`, `135t.ch2`, `143t.reassoc1`, `145t.forwprop3`, `151t.lim2`, `154t.sink1`, `162t.loopinit`, `191t.ivopts`, `193t.loopdone`, `201t.reassoc2`, `208t.strlen1`, `215t.forwprop4`, `216t.sink2`, `224t.crited1`, `270t.optimized` |
| rtest.c | `143t.reassoc1`, `144t.dce3`, `145t.forwprop3`, `154t.sink1`, `197t.veclower21`, `201t.reassoc2`, `207t.dom3`, `211t.ccp4`, `213t.dse5`, `215t.forwprop4`, `224t.crited1`, `270t.optimized` |

**gcc-12**

| 夹具 | 改变代码的 pass |
|---|---|
| basic.c | `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `151t.loop`, `152t.loopinit`, `154t.sccp`, `158t.cddce2`, `159t.ivcanon`, `162t.copyprop3`, `175t.cunroll`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `199t.ccp4`, `252t.optimized` |
| calls.c | `094t.fixup_cfg3`, `109t.forwprop2`, `118t.stdarg`, `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| struct.c | `102t.ccp2`, `120t.cselim`, `130t.dom2`, `133t.reassoc1`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `187t.switchlower1`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| ccp.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `154t.sccp`, `158t.cddce2`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `195t.dom3`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| thread.c | `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| sink.c | `144t.sink1` |
| audit.c | `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `190t.slsr`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| nonnull.c | `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `133t.reassoc1`, `134t.dce3`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| slsr.c | `126t.ch2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `190t.slsr`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| factor.c | `133t.reassoc1`, `135t.forwprop3`, `148t.dse3`, `189t.reassoc2`, `203t.forwprop4`, `252t.optimized` |
| vnneg.c | `109t.forwprop2`, `112t.fre3`, `133t.reassoc1`, `135t.forwprop3`, `148t.dse3`, `189t.reassoc2`, `190t.slsr`, `201t.dse5`, `203t.forwprop4`, `252t.optimized` |
| ethread.c | `113t.mergephi2`, `126t.ch2`, `130t.dom2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| lim.c | `126t.ch2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `181t.lim4`, `182t.loopdone`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| reassoc.c | `126t.ch2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| subtract.c | `126t.ch2`, `133t.reassoc1`, `134t.dce3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| vnconv.c | `112t.fre3`, `133t.reassoc1`, `135t.forwprop3`, `144t.sink1`, `186t.veclower21`, `189t.reassoc2`, `203t.forwprop4`, `211t.crited1`, `252t.optimized` |
| rpar.c | `126t.ch2`, `133t.reassoc1`, `134t.dce3`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `196t.strlen1`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| rauid.c | `133t.reassoc1`, `135t.forwprop3`, `189t.reassoc2`, `203t.forwprop4`, `252t.optimized` |
| prange.c | `126t.ch2`, `130t.dom2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `159t.ivcanon`, `175t.cunroll`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| mneg.c | `126t.ch2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| vnshl.c | `126t.ch2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| xplusx.c | `126t.ch2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `148t.dse3`, `151t.loop`, `180t.ivopts`, `181t.lim4`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `210t.dce7`, `211t.crited1`, `252t.optimized` |
| mulrule.c | `133t.reassoc1`, `134t.dce3`, `135t.forwprop3`, `148t.dse3`, `189t.reassoc2`, `201t.dse5`, `203t.forwprop4`, `210t.dce7`, `252t.optimized` |
| cpsu.c | `130t.dom2`, `131t.copyprop2`, `133t.reassoc1`, `134t.dce3`, `135t.forwprop3`, `144t.sink1`, `186t.veclower21`, `189t.reassoc2`, `203t.forwprop4`, `211t.crited1`, `252t.optimized` |
| ccpsu.c |  |
| ccpcond.c | `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| ccpfga.c |  |
| constagg.c |  |
| ehlower.c | `102t.ccp2`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `144t.sink1`, `148t.dse3`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `195t.dom3`, `196t.strlen1`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| noret.c |  |
| addrtk.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| sccopy.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| domord.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| domord2.c | `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `195t.dom3`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| aexec.c | `126t.ch2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| divmod.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| divrng.c | `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `134t.dce3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| nullret.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `187t.switchlower1`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `204t.sink2`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| boolnot.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| shared.c | `190t.slsr`, `195t.dom3`, `199t.ccp4`, `201t.dse5` |
| analyze.c | `094t.fixup_cfg3`, `102t.ccp2`, `112t.fre3`, `118t.stdarg` |
| used.c | `094t.fixup_cfg3`, `102t.ccp2`, `112t.fre3`, `118t.stdarg` |
| ipaloop.c | `094t.fixup_cfg3`, `102t.ccp2`, `109t.forwprop2`, `116t.dse2`, `120t.cselim`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `182t.loopdone`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| callheur.c | `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| fnspec.c | `144t.sink1`, `186t.veclower21`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| ptrquery.c | `144t.sink1`, `186t.veclower21`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| latches.c | `102t.ccp2`, `113t.mergephi2`, `120t.cselim`, `121t.copyprop1`, `123t.mergephi3`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `189t.reassoc2`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| phiopt.c | `102t.ccp2`, `113t.mergephi2`, `120t.cselim`, `121t.copyprop1`, `123t.mergephi3`, `124t.phiopt2`, `126t.ch2`, `134t.dce3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| phiminmax.c | `109t.forwprop2`, `116t.dse2`, `118t.stdarg`, `124t.phiopt2`, `130t.dom2`, `144t.sink1`, `186t.veclower21`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| phiabs.c | `124t.phiopt2`, `144t.sink1`, `186t.veclower21`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| phifactor.c | `144t.sink1`, `186t.veclower21`, `204t.sink2`, `205t.phiopt4`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| inlvop.c | `094t.fixup_cfg3`, `102t.ccp2`, `118t.stdarg`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `152t.loopinit`, `159t.ivcanon`, `175t.cunroll`, `189t.reassoc2`, `195t.dom3`, `199t.ccp4`, `252t.optimized` |
| inltopo.c | `094t.fixup_cfg3`, `102t.ccp2`, `118t.stdarg`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `152t.loopinit`, `159t.ivcanon`, `175t.cunroll`, `189t.reassoc2`, `195t.dom3`, `199t.ccp4`, `252t.optimized` |
| uselist.c | `094t.fixup_cfg3`, `102t.ccp2`, `109t.forwprop2`, `116t.dse2`, `120t.cselim`, `126t.ch2`, `141t.lim2`, `144t.sink1`, `182t.loopdone`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| ccpalloc.c | `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| inlparm.c | `094t.fixup_cfg3`, `109t.forwprop2`, `118t.stdarg`, `126t.ch2`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `182t.loopdone`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| chstatic.c | `094t.fixup_cfg3`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `144t.sink1`, `152t.loopinit`, `182t.loopdone`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| inlcnt.c | `094t.fixup_cfg3`, `109t.forwprop2`, `118t.stdarg`, `120t.cselim`, `126t.ch2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `181t.lim4`, `182t.loopdone`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| strlenrng.c | `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| initcond.c | `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| cdtor.c | `094t.fixup_cfg3`, `109t.forwprop2`, `118t.stdarg`, `144t.sink1`, `186t.veclower21`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| cdtor2.c | `094t.fixup_cfg3`, `112t.fre3` |
| cdtor3.c |  |
| cdtor4.c | `094t.fixup_cfg3` |
| cdtor5.c | `094t.fixup_cfg3`, `109t.forwprop2`, `118t.stdarg`, `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| deadloop.c | `151t.loop`, `183t.no_loop`, `186t.veclower21` |
| unrolldia.c | `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `159t.ivcanon`, `175t.cunroll`, `182t.loopdone`, `195t.dom3`, `199t.ccp4`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `210t.dce7`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| ivfixed.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| complit.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| stdiofold.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `154t.sccp`, `162t.copyprop3`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| stdiokeep.c | `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| einl.c | `094t.fixup_cfg3`, `102t.ccp2`, `109t.forwprop2`, `116t.dse2`, `118t.stdarg`, `126t.ch2`, `130t.dom2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| fresz.c | `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| remuxpat.c | `094t.fixup_cfg3`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| ipainl.c | `094t.fixup_cfg3`, `102t.ccp2`, `109t.forwprop2`, `112t.fre3`, `116t.dse2`, `118t.stdarg`, `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `190t.slsr`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| chkfold.c | `094t.fixup_cfg3`, `102t.ccp2`, `118t.stdarg`, `196t.strlen1` |
| vrphi.c | `102t.ccp2`, `133t.reassoc1`, `135t.forwprop3`, `144t.sink1`, `186t.veclower21`, `189t.reassoc2`, `203t.forwprop4`, `211t.crited1`, `252t.optimized` |
| objsize.c | `133t.reassoc1`, `135t.forwprop3`, `189t.reassoc2`, `203t.forwprop4` |
| attrs.c | `094t.fixup_cfg3`, `109t.forwprop2`, `118t.stdarg` |
| userfmt.c |  |
| swtree.c | `094t.fixup_cfg3`, `109t.forwprop2`, `118t.stdarg`, `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `187t.switchlower1`, `195t.dom3`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| memfold.c | `196t.strlen1` |
| constpool.c |  |
| ctorclear.c |  |
| fwaddr.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `159t.ivcanon`, `175t.cunroll`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `190t.slsr`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| negsub.c | `094t.fixup_cfg3`, `102t.ccp2`, `109t.forwprop2`, `118t.stdarg`, `120t.cselim`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `133t.reassoc1`, `134t.dce3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `159t.ivcanon`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `196t.strlen1`, `201t.dse5`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| domload.c | `094t.fixup_cfg3`, `109t.forwprop2`, `118t.stdarg`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `159t.ivcanon`, `180t.ivopts`, `182t.loopdone`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| strphi.c | `130t.dom2`, `131t.copyprop2`, `144t.sink1`, `186t.veclower21`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| dom12thr.c | `130t.dom2`, `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| useorder.c | `094t.fixup_cfg3`, `102t.ccp2`, `109t.forwprop2`, `118t.stdarg`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `159t.ivcanon`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| clobrm.c |  |
| memchk.c |  |
| memal.c |  |
| objsz.c | `103t.objsz1`, `109t.forwprop2`, `112t.fre3`, `116t.dse2`, `117t.dce2`, `118t.stdarg`, `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| cmpmerge.c | `102t.ccp2`, `113t.mergephi2`, `120t.cselim`, `121t.copyprop1`, `123t.mergephi3`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `133t.reassoc1`, `134t.dce3`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| loopsib.c | `130t.dom2`, `141t.lim2`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| loopnum.c | `094t.fixup_cfg3`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `133t.reassoc1`, `134t.dce3`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `189t.reassoc2`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| ivscale.c | `126t.ch2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `180t.ivopts`, `182t.loopdone`, `195t.dom3`, `196t.strlen1`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| domrng.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `180t.ivopts`, `182t.loopdone`, `195t.dom3`, `196t.strlen1`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| ivexpand.c | `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `159t.ivcanon`, `180t.ivopts`, `182t.loopdone`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| peeled.c | `126t.ch2`, `134t.dce3`, `141t.lim2`, `144t.sink1`, `180t.ivopts`, `182t.loopdone`, `195t.dom3`, `196t.strlen1`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| lcvirt.c | `094t.fixup_cfg3`, `126t.ch2`, `130t.dom2`, `141t.lim2`, `144t.sink1`, `159t.ivcanon`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| dcevuse.c |  |
| thrrt.c | `130t.dom2`, `141t.lim2`, `144t.sink1`, `182t.loopdone`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `202t.cddce3`, `204t.sink2`, `210t.dce7`, `211t.crited1`, `252t.optimized` |
| accattr.c | `103t.objsz1`, `116t.dse2`, `144t.sink1`, `186t.veclower21`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| domhdr.c | `094t.fixup_cfg3`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| inlloop.c | `094t.fixup_cfg3`, `102t.ccp2`, `120t.cselim`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `159t.ivcanon`, `180t.ivopts`, `182t.loopdone`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `202t.cddce3`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| unionctor.c | `094t.fixup_cfg3`, `102t.ccp2`, `118t.stdarg`, `120t.cselim`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| ivouter.c | `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `159t.ivcanon`, `180t.ivopts`, `181t.lim4`, `182t.loopdone`, `189t.reassoc2`, `190t.slsr`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `202t.cddce3`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| domrq.c | `126t.ch2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `159t.ivcanon`, `180t.ivopts`, `182t.loopdone`, `195t.dom3`, `196t.strlen1`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| finitep.c | `126t.ch2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `159t.ivcanon`, `180t.ivopts`, `182t.loopdone`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| stackinl.c | `094t.fixup_cfg3`, `102t.ccp2`, `118t.stdarg` |
| relorder.c | `094t.fixup_cfg3`, `102t.ccp2`, `118t.stdarg`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `159t.ivcanon`, `180t.ivopts`, `182t.loopdone`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `203t.forwprop4`, `211t.crited1`, `252t.optimized` |
| ivspeed.c | `094t.fixup_cfg3`, `102t.ccp2`, `120t.cselim`, `126t.ch2`, `130t.dom2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| scevrange.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `159t.ivcanon`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| localalign.c | `102t.ccp2`, `116t.dse2` |
| profscale.c | `094t.fixup_cfg3`, `102t.ccp2`, `118t.stdarg`, `120t.cselim`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `159t.ivcanon`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| coldch.c | `094t.fixup_cfg3`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `159t.ivcanon`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| vnskip.c | `215t.uncprop1` |
| escloc.c |  |
| dsekill.c | `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| ipasum.c |  |
| coldpred.c | `094t.fixup_cfg3`, `102t.ccp2`, `109t.forwprop2`, `113t.mergephi2`, `120t.cselim`, `121t.copyprop1`, `123t.mergephi3`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `134t.dce3`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| sracand.c | `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| icomb.c | `122t.ifcombine`, `130t.dom2`, `133t.reassoc1`, `135t.forwprop3`, `144t.sink1`, `186t.veclower21`, `189t.reassoc2`, `203t.forwprop4`, `211t.crited1`, `252t.optimized` |
| ctrlalt.c | `094t.fixup_cfg3`, `102t.ccp2`, `109t.forwprop2`, `118t.stdarg`, `120t.cselim`, `126t.ch2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| aggarg.c |  |
| cpreeval.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `195t.dom3`, `196t.strlen1`, `201t.dse5`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| cpreeval2.c |  |
| inlunused.c | `094t.fixup_cfg3`, `102t.ccp2`, `109t.forwprop2`, `116t.dse2`, `118t.stdarg`, `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| dom12nn.c | `094t.fixup_cfg3`, `102t.ccp2`, `118t.stdarg`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `134t.dce3`, `141t.lim2`, `144t.sink1`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| nitstep.c | `126t.ch2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `201t.dse5`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| orpred.c | `109t.forwprop2`, `113t.mergephi2`, `120t.cselim`, `121t.copyprop1`, `123t.mergephi3`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `133t.reassoc1`, `134t.dce3`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `182t.loopdone`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `202t.cddce3`, `203t.forwprop4`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| muxflags.c | `094t.fixup_cfg3`, `130t.dom2`, `131t.copyprop2`, `134t.dce3`, `144t.sink1`, `186t.veclower21`, `195t.dom3`, `199t.ccp4`, `201t.dse5`, `202t.cddce3`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| sra2.c |  |
| alwinl.c | `094t.fixup_cfg3`, `130t.dom2`, `131t.copyprop2` |
| tcmain.c | `094t.fixup_cfg3`, `102t.ccp2`, `118t.stdarg`, `120t.cselim`, `122t.ifcombine`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `182t.loopdone`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `202t.cddce3`, `203t.forwprop4`, `211t.crited1`, `252t.optimized` |
| localext.c |  |
| strchk.c |  |
| shcount.c |  |
| fnaddr.c | `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| inlcanon.c | `094t.fixup_cfg3` |
| inlprob.c | `094t.fixup_cfg3`, `124t.phiopt2`, `144t.sink1`, `186t.veclower21`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| noexit.c | `130t.dom2`, `144t.sink1`, `151t.loop`, `183t.no_loop`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| ipapc.c |  |
| nestinl.c | `094t.fixup_cfg3`, `126t.ch2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `182t.loopdone`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| memalias.c | `094t.fixup_cfg3`, `109t.forwprop2`, `126t.ch2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| laddr.c | `094t.fixup_cfg3`, `109t.forwprop2`, `126t.ch2`, `135t.forwprop3`, `140t.laddress`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| ptrcmp.c | `144t.sink1`, `186t.veclower21`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| nonnullthr.c | `130t.dom2`, `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| chfold.c | `094t.fixup_cfg3`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| thrmerge.c | `130t.dom2`, `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| reassocpd.c | `130t.dom2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `182t.loopdone`, `189t.reassoc2`, `190t.slsr`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `203t.forwprop4`, `204t.sink2` |
| latchvop.c | `102t.ccp2`, `113t.mergephi2`, `120t.cselim`, `123t.mergephi3`, `126t.ch2`, `130t.dom2`, `144t.sink1`, `182t.loopdone`, `211t.crited1`, `252t.optimized` |
| infloop.c | `094t.fixup_cfg3`, `113t.mergephi2`, `120t.cselim`, `123t.mergephi3`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `134t.dce3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `195t.dom3`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| ifcvar.c | `094t.fixup_cfg3`, `122t.ifcombine`, `126t.ch2`, `130t.dom2`, `133t.reassoc1`, `134t.dce3`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `189t.reassoc2`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| noretnd.c | `094t.fixup_cfg3`, `102t.ccp2`, `118t.stdarg`, `120t.cselim`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `134t.dce3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `182t.loopdone`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| chuse.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `182t.loopdone`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| ivptr.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| modparm.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| scevsplit.c | `109t.forwprop2`, `113t.mergephi2`, `120t.cselim`, `121t.copyprop1`, `123t.mergephi3`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `154t.sccp`, `158t.cddce2`, `180t.ivopts`, `182t.loopdone`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| ccpcap.c | `144t.sink1`, `186t.veclower21`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| assocsub.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `180t.ivopts`, `182t.loopdone`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| ivarr.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `180t.ivopts`, `182t.loopdone`, `189t.reassoc2`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `201t.dse5`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| snpchk.c |  |
| shmask.c | `126t.ch2`, `141t.lim2`, `144t.sink1`, `151t.loop`, `180t.ivopts`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `195t.dom3`, `196t.strlen1`, `199t.ccp4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| inlstatic.c | `094t.fixup_cfg3`, `102t.ccp2`, `118t.stdarg` |
| anonu.c | `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| einlpred.c | `094t.fixup_cfg3`, `102t.ccp2`, `109t.forwprop2`, `118t.stdarg`, `133t.reassoc1`, `135t.forwprop3`, `144t.sink1`, `186t.veclower21`, `189t.reassoc2`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| vnpd.c |  |
| phipred.c | `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| domsing.c | `130t.dom2`, `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| mmcmp.c | `124t.phiopt2`, `133t.reassoc1`, `135t.forwprop3`, `189t.reassoc2`, `203t.forwprop4` |
| dommm.c | `133t.reassoc1`, `135t.forwprop3`, `144t.sink1`, `186t.veclower21`, `189t.reassoc2`, `203t.forwprop4`, `211t.crited1`, `252t.optimized` |
| loopord.c | `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `144t.sink1`, `180t.ivopts`, `182t.loopdone`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| constagg.c |  |
| swpre.c | `102t.ccp2`, `120t.cselim`, `126t.ch2`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `187t.switchlower1`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| swdense.c | `144t.sink1`, `186t.veclower21`, `187t.switchlower1`, `195t.dom3`, `211t.crited1`, `252t.optimized` |
| dsetrim.c |  |
| mcchk.c | `135t.forwprop3`, `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| callclob.c | `144t.sink1`, `186t.veclower21`, `211t.crited1`, `252t.optimized` |
| notand.c | `109t.forwprop2`, `116t.dse2`, `124t.phiopt2`, `135t.forwprop3`, `144t.sink1`, `186t.veclower21`, `211t.crited1`, `215t.uncprop1`, `252t.optimized` |
| swstr.c | `144t.sink1`, `186t.veclower21`, `187t.switchlower1`, `211t.crited1`, `252t.optimized` |
| loopphi.c | `102t.ccp2`, `113t.mergephi2`, `120t.cselim`, `121t.copyprop1`, `123t.mergephi3`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `141t.lim2`, `144t.sink1`, `159t.ivcanon`, `180t.ivopts`, `182t.loopdone`, `187t.switchlower1`, `196t.strlen1`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| cstore.c | `102t.ccp2`, `113t.mergephi2`, `120t.cselim`, `121t.copyprop1`, `126t.ch2`, `130t.dom2`, `131t.copyprop2`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `148t.dse3`, `151t.loop`, `152t.loopinit`, `159t.ivcanon`, `175t.cunroll`, `182t.loopdone`, `183t.no_loop`, `186t.veclower21`, `195t.dom3`, `199t.ccp4`, `201t.dse5`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| ptrnn.c | `094t.fixup_cfg3`, `120t.cselim`, `122t.ifcombine`, `126t.ch2`, `130t.dom2`, `133t.reassoc1`, `135t.forwprop3`, `141t.lim2`, `144t.sink1`, `152t.loopinit`, `180t.ivopts`, `182t.loopdone`, `189t.reassoc2`, `196t.strlen1`, `203t.forwprop4`, `204t.sink2`, `211t.crited1`, `252t.optimized` |
| rtest.c | `133t.reassoc1`, `134t.dce3`, `135t.forwprop3`, `144t.sink1`, `186t.veclower21`, `189t.reassoc2`, `195t.dom3`, `199t.ccp4`, `201t.dse5`, `203t.forwprop4`, `211t.crited1`, `252t.optimized` |

gcc-15 合并去重：已对齐 53 个（`sink1`, `crited1`, `optimized`, `sink2`, `lim2`, `ch2`, `loopdone`, `strlen1`, `veclower21`, `ivopts`, `forwprop4`, `loopinit`, `dom3`, `dom2`, `dce7`, `forwprop3`, `fixup_cfg3`, `reassoc2`, `ccp4`, `loop`, `no_loop`, `copyprop2`, `ccp2`, `reassoc1`, `dce2`, `dse5`, `cselim`, `ivcanon`, `dce3`, `forwprop2`, `uncprop1`, `mergephi2`, `mergephi3`, `slsr`, `copyprop1`, `switchlower1`, `phiopt2`, `cunroll`, `fre3`, `sccp`, `lim4`, `ifcombine`, `dse3`, `sccopy2`, `cddce2`, `dse2`, `objsz1`, `rebuild_frequencies1`, `phiopt4`, `copyprop3`, `ccp3`, `cddce3`, `laddress`）；仍需移植 0 个（按出现次数）：。

gcc-12 合并去重：已对齐 51 个（`optimized`, `sink1`, `crited1`, `sink2`, `lim2`, `loopdone`, `ch2`, `strlen1`, `veclower21`, `ivopts`, `forwprop4`, `loopinit`, `dom2`, `dom3`, `forwprop3`, `fixup_cfg3`, `reassoc2`, `loop`, `no_loop`, `ccp4`, `copyprop2`, `dse5`, `reassoc1`, `ccp2`, `stdarg`, `forwprop2`, `cselim`, `ivcanon`, `uncprop1`, `dce3`, `mergephi2`, `dse2`, `mergephi3`, `slsr`, `copyprop1`, `cunroll`, `switchlower1`, `fre3`, `dse3`, `phiopt2`, `cddce3`, `sccp`, `lim4`, `dce7`, `ifcombine`, `cddce2`, `copyprop3`, `objsz1`, `phiopt4`, `dce2`, `laddress`）；仍需移植 0 个（按出现次数）：。

`optimized` 的变化来自 pass_cleanup_cfg_post_optimizing 与 out-of-SSA 前的整理。

## 3. 完整 pass 树（gcc-15 顺序；缩进 = 嵌套层级；gcc-12 列 = 该 pass 在 gcc-12 的 gate 状态，`无` = gcc-12 没有该 pass）

| # | pass（gcc-15） | gcc-15 | gcc-12 | 状态 |
|---|---|---|---|---|
| 1 | 　`*warn_unused_result` | ON | ON | 不比较（诊断） |
| 2 | 　`*diagnose_omp_blocks` | OFF | OFF | gate 关闭（-O1 不执行） |
| 3 | 　`*diagnose_tm_blocks` | OFF | OFF | gate 关闭（-O1 不执行） |
| 4 | 　`tree-omp_oacc_kernels_decompose` | OFF | OFF | gate 关闭（-O1 不执行） |
| 5 | 　`tree-omplower` | ON | ON | 不比较（无 OpenMP） |
| 6 | 　`tree-lower` | ON | ON | 完成 |
| 7 | 　`tree-tmlower` | OFF | OFF | gate 关闭（-O1 不执行） |
| 8 | 　`tree-ehopt` | OFF | OFF | gate 关闭（-O1 不执行） |
| 9 | 　`tree-eh` | ON | ON | 不比较（C 无异常） |
| 10 | 　`tree-coro-lower-builtins` | OFF | OFF | gate 关闭（-O1 不执行） |
| 11 | 　`tree-cfg` | ON | ON | 完成 |
| 12 | 　`*warn_function_return` | ON | ON | 不比较（诊断） |
| 13 | 　`tree-coro-early-expand-ifns` | OFF | OFF | gate 关闭（-O1 不执行） |
| 14 | 　`tree-ompexp` | ON | ON | 不比较 |
| 15 | 　`*build_cgraph_edges` | ON | ON | 范围外（cgraph） |
| 16 | 　`*free_lang_data` | ON | ON | 不比较 |
| 17 | 　`ipa-visibility` | ON | ON | 范围外 |
| 18 | 　`ipa-strubm` | OFF | 无 | gate 关闭（-O1 不执行） |
| 19 | 　`ipa-build_ssa_passes` | ON | ON | （分组） |
| 20 | 　　`tree-fixup_cfg1` | ON | ON | 不比较（SSA 前，夹具无变化） |
| 21 | 　　`tree-ssa` | ON | ON | 完成 |
| 22 | 　　`tree-walloca1` | ON | ON | 不比较（诊断） |
| 23 | 　　`tree-warn-printf` | OFF | OFF | gate 关闭（-O1 不执行） |
| 24 | 　　`*nonnullcmp` | OFF | OFF | gate 关闭（-O1 不执行） |
| 25 | 　　`tree-early_uninit` | OFF | OFF | gate 关闭（-O1 不执行） |
| 26 | 　　`tree-waccess1` | ON | ON | 不比较（诊断） |
| 27 | 　　`tree-ubsan` | OFF | OFF | gate 关闭（-O1 不执行） |
| 28 | 　　`tree-nothrow` | ON | ON | 不比较（C 下恒 nothrow） |
| 29 | 　　`*rebuild_cgraph_edges` | ON | ON | 范围外（cgraph） |
| 30 | 　`ipa-opt_local_passes` | ON | ON | （分组） |
| 31 | 　　`tree-fixup_cfg2` | ON | ON | 完成 |
| 32 | 　　`*rebuild_cgraph_edges` | ON | ON | 范围外 / 不比较 |
| 33 | 　　`tree-local-fnsummary1` | ON | ON | 范围外（IPA 摘要） |
| 34 | 　　`tree-einline` | ON | ON | 恒等（dump 对齐，不内联） |
| 35 | 　　`*infinite-recursion` | OFF | OFF | gate 关闭（-O1 不执行） |
| 36 | 　　`tree-early_optimizations` | ON | ON | （分组） |
| 37 | 　　　`*remove_cgraph_callee_edges` | ON | ON | 范围外（cgraph） |
| 38 | 　　　`tree-early_objsz` | ON | ON | 完成（type 1 / 3 的 MIN_EXPR / MAX_EXPR） |
| 39 | 　　　`tree-ccp1` | ON | ON | 完成 |
| 40 | 　　　`tree-forwprop1` | ON | ON | 完成 |
| 41 | 　　　`tree-ethread` | ON | ON | 完成（`opt/threadbackward.rkt`：back_threader BT_NONE，12 / 13 / 14 / 15 的搜索与收益判定，back_jt_path_registry 的 duplicate_thread_path） |
| 42 | 　　　`tree-esra` | ON | ON | 完成（`opt/sra.rkt`：early_intra_sra，全标量化、替换变量、语句改写、参数归约） |
| 43 | 　　　`tree-ealias` | ON | ON | 恒等（PTA 未移植） |
| 44 | 　　　`tree-phiprop1` | ON | 无 | 恒等 |
| 45 | 　　　`tree-fre1` | ON | ON | 完成 |
| 46 | 　　　`tree-evrp` | OFF | OFF | gate 关闭（-O1 不执行） |
| 47 | 　　　`tree-mergephi1` | ON | ON | 完成（`opt/mergephi.rkt`：pass_merge_phi） |
| 48 | 　　　`tree-dse1` | ON | ON | 完成 |
| 49 | 　　　`tree-cddce1` | ON | ON | 完成 |
| 50 | 　　　`tree-phiopt1` | ON | ON | 恒等 |
| 51 | 　　　`tree-tailr1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 52 | 　　　`tree-iftoswitch` | ON | ON | 恒等 |
| 53 | 　　　`tree-switchconv` | OFF | OFF | gate 关闭（-O1 不执行） |
| 54 | 　　　`tree-ehcleanup1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 55 | 　　　`tree-sccopy1` | ON | 无 | 完成（`opt/sccopy.rkt`，gcc ≥ 14） |
| 56 | 　　　`tree-profile_estimate` | ON | ON | 完成（含 estimate_numbers_of_iterations：循环迭代上界） |
| 57 | 　　　`tree-local-pure-const1` | ON | ON | 完成 |
| 58 | 　　　`tree-modref1` | ON | ON | 完成 |
| 59 | 　　　`tree-fnsplit` | OFF | OFF | gate 关闭（-O1 不执行） |
| 60 | 　　　`*strip_predict_hints` | ON | ON | 完成（early 实例） |
| 61 | 　　`tree-release_ssa` | ON | ON | 完成 |
| 62 | 　　`*rebuild_cgraph_edges` | ON | ON | 范围外 / 不比较 |
| 63 | 　　`tree-local-fnsummary2` | ON | ON | 范围外（IPA 摘要） |
| 64 | 　`ipa-remove_symbols` | ON | ON | 完成（子集：被完全内联的 static 函数移出单元） |
| 65 | 　`ipa-strub` | OFF | 无 | gate 关闭（-O1 不执行） |
| 66 | 　`ipa-ipa_oacc` | OFF | OFF | gate 关闭（-O1 不执行） |
| 67 | 　　`ipa-pta1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 68 | 　　`ipa-ipa_oacc_kernels` | ON | ON | 范围外（IPA） |
| 69 | 　　　`tree-oacc_kernels` | OFF | OFF | gate 关闭（-O1 不执行） |
| 70 | 　　　　`tree-ch1` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 71 | 　　　　`tree-fre2` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 72 | 　　　　`tree-lim1` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 73 | 　　　　`tree-dom1` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 74 | 　　　　`tree-dce1` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 75 | 　　　　`tree-parloops1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 76 | 　　　　`tree-ompexpssa1` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 77 | 　　　　`*rebuild_cgraph_edges` | ON | ON | 范围外 / 不比较 |
| 78 | 　`ipa-targetclone` | ON | ON | 范围外（IPA） |
| 79 | 　`ipa-afdo` | OFF | OFF | gate 关闭（-O1 不执行） |
| 80 | 　`ipa-profile` | OFF | OFF | gate 关闭（-O1 不执行） |
| 81 | 　　`tree-feedback_fnsplit` | OFF | OFF | gate 关闭（-O1 不执行） |
| 82 | 　`ipa-free-fnsummary1` | ON | ON | 范围外（IPA） |
| 83 | 　`ipa-increase_alignment` | OFF | OFF | gate 关闭（-O1 不执行） |
| 84 | 　`ipa-tmipa` | OFF | OFF | gate 关闭（-O1 不执行） |
| 85 | 　`ipa-emutls` | ON | ON | 范围外（IPA） |
| 86 | 　`ipa-analyzer` | OFF | OFF | gate 关闭（-O1 不执行） |
| 87 | 　`ipa-odr` | OFF | OFF | gate 关闭（-O1 不执行） |
| 88 | 　`ipa-whole-program` | ON | ON | 范围外（IPA） |
| 89 | 　`ipa-profile_estimate` | ON | ON | 范围外（IPA） |
| 90 | 　`ipa-icf` | OFF | OFF | gate 关闭（-O1 不执行） |
| 91 | 　`ipa-devirt` | OFF | OFF | gate 关闭（-O1 不执行） |
| 92 | 　`ipa-cdtor` | ON | ON | 范围外（IPA） |
| 93 | 　`ipa-cp` | OFF | OFF | gate 关闭（-O1 不执行） |
| 94 | 　`ipa-sra` | OFF | OFF | gate 关闭（-O1 不执行） |
| 95 | 　`ipa-fnsummary` | ON | ON | 完成（子集：无谓词的 size 模型） |
| 96 | 　`ipa-inline` | ON | ON | 完成（子集：inline into all callers；小函数路径 -O1 下对非 inline 声明关闭） |
| 97 | 　`ipa-locality-clone` | OFF | 无 | gate 关闭（-O1 不执行） |
| 98 | 　`ipa-pure-const` | ON | ON | 范围外（IPA 传播未移植） |
| 99 | 　`ipa-modref` | ON | ON | 范围外（IPA 传播未移植） |
| 100 | 　`ipa-free-fnsummary2` | ON | ON | 范围外（IPA） |
| 101 | 　`ipa-static-var` | ON | ON | 完成（子集：ipa_discover_variable_flags 的 readonly 发现） |
| 102 | 　`ipa-single-use` | ON | ON | 范围外（IPA） |
| 103 | 　`ipa-comdats` | OFF | OFF | gate 关闭（-O1 不执行） |
| 104 | 　`ipa-pta2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 105 | 　`ipa-simdclone` | ON | ON | 范围外（IPA） |
| 106 | 　`tree-fixup_cfg3` | ON | ON | 完成（含 inline transform 的 TODO：cleanup、update_ssa、remove_unused_locals） |
| 107 | 　`tree-ehdisp` | OFF | OFF | gate 关闭（-O1 不执行） |
| 108 | 　`tree-oaccloops` | OFF | OFF | gate 关闭（-O1 不执行） |
| 109 | 　`tree-omp_oacc_neuter_broadcast` | OFF | OFF | gate 关闭（-O1 不执行） |
| 110 | 　`tree-oaccdevlow` | OFF | OFF | gate 关闭（-O1 不执行） |
| 111 | 　`tree-ompdevlow` | ON（实际未执行） | ON | 不比较（无 OpenMP） |
| 112 | 　`tree-omptargetlink` | OFF | OFF | gate 关闭（-O1 不执行） |
| 113 | 　`tree-adjust_alignment` | ON | ON | 恒等 |
| 114 | 　`tree-hardcfr` | OFF | 无 | gate 关闭（-O1 不执行） |
| 115 | 　`*all_optimizations` | ON | ON | 范围外 / 不比较 |
| 116 | 　　`*remove_cgraph_callee_edges` | ON | ON | 范围外 / 不比较 |
| 117 | 　　`*strip_predict_hints` | ON | ON | 范围外 / 不比较 |
| 118 | 　　`tree-ccp2` | ON | ON | 完成（nonzero_p：≥15 输出 Global Exported 范围） |
| 119 | 　　`tree-objsz1` | ON | ON | 完成（静态大小；dynamic 未移植） |
| 120 | 　　`tree-post_ipa_warn1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 121 | 　　`tree-waccess2` | ON | ON | 不比较（pointer_query 计数器随 GCC 内部缓存变化） |
| 122 | 　　`tree-rebuild_frequencies1` | ON | 无 | 完成（只有 "Profile is consistent"） |
| 123 | 　　`tree-cunrolli` | OFF | OFF | gate 关闭（-O1 不执行） |
| 124 | 　　`tree-backprop` | ON | ON | 恒等 |
| 125 | 　　`tree-phiprop2` | ON | 无 | 恒等 |
| 126 | 　　`tree-forwprop2` | ON | ON | 完成（复用 forwprop） |
| 127 | 　　`tree-alias` | ON | ON | 恒等（PTA 未移植；≥13 求解器进度行；12 排除） |
| 128 | 　　`tree-retslot` | ON | ON | 恒等 |
| 129 | 　　`tree-fre3` | ON | ON | 完成（复用 fre） |
| 130 | 　　`tree-mergephi2` | ON | ON | 完成（复用 mergephi） |
| 131 | 　　`tree-threadfull1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 132 | 　　`tree-vrp1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 133 | 　　`tree-bounds` | OFF | 无 | gate 关闭（-O1 不执行） |
| 134 | 　　`tree-dse2` | ON | ON | 完成（复用 dse） |
| 135 | 　　`tree-dce2` | ON | ON | 完成（复用 dce；remove_unused_locals 仅 ≥15） |
| 136 | 　　`tree-stdarg` | ON | ON | 恒等（TODO_remove_unused_locals 在 pass 开始处） |
| 137 | 　　`tree-cdce` | ON | ON | 恒等 |
| 138 | 　　`tree-cselim` | ON | ON | 完成（子集：只有 loop_optimizer_init (LOOPS_NORMAL) 的 latch 重建；条件存储消除未移植，夹具无触发） |
| 139 | 　　`tree-copyprop1` | ON | ON | 完成（`opt/copyprop.rkt`：copy-of 格 + SSA 传播 + substitute_and_fold） |
| 140 | 　　`tree-ifcombine` | ON | ON | 恒等 |
| 141 | 　　`tree-mergephi3` | ON | ON | 完成（复用 mergephi） |
| 142 | 　　`tree-phiopt2` | ON | ON | 恒等 |
| 143 | 　　`tree-tailr2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 144 | 　　`tree-ch2` | ON | ON | 完成（`opt/ch.rkt`：should_duplicate_loop_header_p 15/12 两版决策、do-while 判定、SEME 区域复制、update_profile_after_ch、按名字的增量 update_ssa 与其 dump、区域 VN 子集、TODO_cleanup_cfg；≥14 先估计迭代次数，复制后按 Peeled all / likely exits 调整上界） |
| 145 | 　　`tree-cplxlower1` | ON | ON | 恒等 |
| 146 | 　　`tree-bitintlower1` | ON | 无 | 恒等（gcc ≥ 14） |
| 147 | 　　`tree-sra` | ON | ON | 恒等 |
| 148 | 　　`tree-thread1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 149 | 　　`tree-dom2` | ON | ON | 完成（`opt/dom.rkt`：边等价 / 条件等价、常量与拷贝表、可用表达式表、cprop（含 ranger 单值）、PHI 等价、前向线程化的语句计数与 cancel_invalid_paths；`opt/ranger.rkt` + `irange.rkt` + `range-op.rkt`：≥15 的 Global Exported；thread.c 的 3 条线程经过同一块：`opt/threadupdate.rkt` 的模板块复制、GCC hash_table 槽序、update_ssa 的替换集合（x_20 -> { x_3 x_17 }）与待释放名；未做关系 oracle；path ranger 见 dom3） |
| 150 | 　　`tree-copyprop2` | ON | ON | 完成（同 copyprop1；basic.c 删掉 dom2 留下的单参数 PHI） |
| 151 | 　　`tree-isolate-paths` | OFF | OFF | gate 关闭（-O1 不执行） |
| 152 | 　　`tree-reassoc1` | ON | ON | 完成（`opt/reassoc.rkt`：rank、linearize、按 rank 排序、常量合并、串行 rewrite_expr_tree、减法拆分（break_up_subtract / negate_value）与 repropagate_negates、eliminate_plus_minus_pair；新名字取 SSA 空闲表；range test / undistribute 未移植） |
| 153 | 　　`tree-dce3` | ON | ON | 完成（复用 dce） |
| 154 | 　　`tree-forwprop3` | ON | ON | 完成（复用 forwprop） |
| 155 | 　　`tree-phiopt3` | ON | ON | 恒等 |
| 156 | 　　`tree-ccp3` | ON | ON | 完成（复用 ccp，nonzero_p） |
| 157 | 　　`tree-pow` | ON | 无 | 恒等 |
| 158 | 　　`tree-bswap` | OFF | OFF | gate 关闭（-O1 不执行） |
| 159 | 　　`tree-laddress` | ON | ON | 恒等 |
| 160 | 　　`tree-lim2` | ON | ON | 完成（`opt/lim.rkt`：语句与 PHI 的不变量外提；存储外提与内存引用分析未移植） |
| 161 | 　　`tree-walloca2` | ON | ON | 恒等 |
| 162 | 　　`tree-pre` | OFF | OFF | gate 关闭（-O1 不执行） |
| 163 | 　　`tree-sink1` | ON | ON | 完成（`opt/sink.rkt`：loop_optimizer_init + split_edges_for_insertion、statement_sink_location（单用途 / 多用途的最近公共支配块 / PHI 入边块，load 不越过 store：12 版 VUSE 立即使用、15 版 virtual_operand_live）、select_best_block（12：循环深度 + 75% 频率阈值；15：do_not_sink + 后支配）、死语句删除；thread.c 的 thr_join 下沉 z = b ^ y；sink_common_stores_to_bb：sink.c 的两个 *p store 合并为 join 块中一个 PHI 值的 store） |
| 164 | 　　`tree-sancov1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 165 | 　　`tree-asan1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 166 | 　　`tree-tsan1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 167 | 　　`tree-dse3` | ON | ON | 完成（复用 dse） |
| 168 | 　　`tree-dce4` | ON | ON | 完成（复用 dce） |
| 169 | 　　`tree-fix_loops` | ON | ON | 恒等 |
| 170 | 　　`tree-loop` | ON | ON | 完成（gate_loop：函数有循环才进入子流水线；`opt/loop-pipeline.rkt` 记录 loop-pipeline 与 loops-state 标志） |
| 171 | 　　　`tree-loopinit` | ON | ON | 完成（loop_optimizer_init (LOOPS_NORMAL) + rewrite_into_loop_closed_ssa（`opt/update-ssa.rkt` 的增量 update_ssa 与 dump；12 只处理实际操作数（SSA_OP_USE），≥13 含虚拟操作数（SSA_OP_ALL_USES））；loops-state 置 preheaders / simple-latches / lcssa / scev：cleanup 保护 latch 与 preheader、不压缩块号） |
| 172 | 　　　`tree-unswitch` | OFF | OFF | gate 关闭（-O1 不执行） |
| 173 | 　　　`tree-lsplit` | OFF | OFF | gate 关闭（-O1 不执行） |
| 174 | 　　　`tree-sccp` | ON | ON | 完成（`opt/sccp.rkt` final_value_replacement_loop；`opt/scev.rkt` 标量演化 + 迭代次数（lt/le、单位步长）；`opt/generic-fold.rkt` GENERIC fold 子集；≥13 常量直接替换使用） |
| 175 | 　　　`tree-lversion` | OFF | OFF | gate 关闭（-O1 不执行） |
| 176 | 　　　`tree-unrolljam` | OFF | OFF | gate 关闭（-O1 不执行） |
| 177 | 　　　`tree-cddce2` | ON | ON | 完成（复用 dce；释放顺序按 GCC 的支配树 BFS 逆序；≥13 在 loop-closed SSA 下保留退化的虚拟 PHI） |
| 178 | 　　　`tree-ivcanon` | ON | ON | 完成（`opt/ivcanon.rkt` create_canonical_iv，先 estimate_numbers_of_iterations；try_unroll 的 UL_SINGLE_ITER 只对不迭代的循环生效，未移植） |
| 179 | 　　　`tree-ldist` | OFF | OFF | gate 关闭（-O1 不执行） |
| 180 | 　　　`tree-crc` | OFF | 无 | gate 关闭（-O1 不执行） |
| 181 | 　　　`tree-linterchange` | OFF | OFF | gate 关闭（-O1 不执行） |
| 182 | 　　　`tree-copyprop3` | ON | ON | 完成（复用 copyprop；LCSSA 下不跨循环出口边传播） |
| 183 | 　　　`tree-graphite0` | OFF | OFF | gate 关闭（-O1 不执行） |
| 184 | 　　　　`tree-graphite` | OFF | OFF | gate 关闭（-O1 不执行） |
| 185 | 　　　　`tree-lim3` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 186 | 　　　　`tree-copyprop4` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 187 | 　　　　`tree-dce5` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 188 | 　　　`tree-parloops2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 189 | 　　　`tree-ompexpssa2` | ON（实际未执行） | ON | 不比较（无 OpenMP） |
| 190 | 　　　`tree-ch_vect` | OFF | OFF | gate 关闭（-O1 不执行） |
| 191 | 　　　`tree-ifcvt` | OFF | OFF | gate 关闭（-O1 不执行） |
| 192 | 　　　`tree-vect` | OFF | OFF | gate 关闭（-O1 不执行） |
| 193 | 　　　　`tree-dce6` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 194 | 　　　`tree-pcom` | OFF | OFF | gate 关闭（-O1 不执行） |
| 195 | 　　　`tree-cunroll` | ON | ON | 完成（`opt/cunroll.rkt`：UL_NO_GROWTH 的 try_unroll_loop_completely（tree_estimate_loop_size / estimated_unrolled_size 12、15 两版）、scale_loop_profile（≥13）、duplicate_loop_body_to_header_edge 的复制与 DLTHE 计数缩放、force_edge_cold、unloop + remove_path、update_ssa；basic.c g 完全展开） |
| 196 | 　　　`*pre_slp_scalar_cleanup` | OFF | OFF | gate 关闭（-O1 不执行） |
| 197 | 　　　　`tree-fre4` | OFF | OFF | gate 关闭（-O1 不执行） |
| 198 | 　　　　`tree-dse4` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 199 | 　　　`tree-slp1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 200 | 　　　`tree-aprefetch` | OFF | OFF | gate 关闭（-O1 不执行） |
| 201 | 　　　`tree-ivopts` | ON | ON | 完成（`opt/ivopts.rkt`：bivs / givs（alloc_iv 的 12 / 15 两种规范化）、nonlinear / compare / address 用途与分组、候选（标准、biv、原 biv、用途派生、公共基）、force_expr_to_var_cost / get_computation_aff / 地址代价 / 消去（may_eliminate_iv、cand_value_at）、iv_ca 贪心搜索、create_iv、create_mem_ref 子集（TARGET_MEM_REF）、adjust_iv_update_pos、remove_unused_ivs；`opt/tree-affine.rkt` 仿射组合；`opt/target-costs.rkt` aarch64 代价（expmed 代价表与 mult_by_coeff_cost 按源码移植：`opt/expmed.rkt`、`opt/aarch64-rtx-costs.rkt`）；autoinc 候选按目标宏（aarch64 关闭）；IVOPTS_DEBUG=1 输出 TDF_DETAILS 表；未移植：doloop、USE_PTR_ADDRESS、地址中的符号、add_offset_to_base） |
| 202 | 　　　`tree-lim4` | ON | ON | 完成（复用 lim） |
| 203 | 　　　`tree-loopdone` | ON | ON | 完成（loop_optimizer_finalize：clean_up_loop_closed_phi（按记录出口的逆序）、loops-state 清空，TODO_cleanup_cfg 删除 forwarder 并压缩块号） |
| 204 | 　　`tree-no_loop` | OFF（实际执行） | OFF | 恒等（gate：函数从未进入循环流水线） |
| 205 | 　　　`tree-slp2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 206 | 　　`tree-simduid1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 207 | 　　`tree-veclower21` | ON | ON | 完成（无向量运算；TODO_cleanup_cfg 删除 sink1 拆出的 forwarder） |
| 208 | 　　`tree-switchlower1` | ON | ON | 完成（`opt/switchlower.rkt`：simple cluster、balance_case_nodes（≤2 节点）、emit_case_nodes 的 do_jump_if_equal（GCC ≥13 缩放 false 块计数）、函数中途 dump、PHI 参数修补、.MEM 符号重命名的 update_ssa 消息；bit-test / jump-table 未移植） |
| 209 | 　　`tree-sincos` | ON | ON | 恒等 |
| 210 | 　　`tree-recip` | OFF | OFF | gate 关闭（-O1 不执行） |
| 211 | 　　`tree-reassoc2` | ON | ON | 完成（复用 reassoc，early_p = false；四个及以上操作数按宽度 2 走 rewrite_expr_tree_parallel，12 与 13+ 两套算法） |
| 212 | 　　`tree-slsr` | ON | ON | 完成（`opt/slsr.rkt`：支配树顺序的候选发现（phi / ref / mul / add / neg / cast / copy）与选基；REF 链、已知步长、SSA 名步长三类替换（增量统计、代价分析、初始化语句插入）；PHI 隐藏基址的边上插入与 gsi_commit_edge_inserts；GCC 15 的 simple_dce；夹具 slsr.c 与 audit.c；未移植（报错）：需要拆边的插入、build_aligned_type、指针对齐信息） |
| 213 | 　　`tree-split-paths` | OFF | OFF | gate 关闭（-O1 不执行） |
| 214 | 　　`tree-tracer` | OFF | OFF | gate 关闭（-O1 不执行） |
| 215 | 　　`tree-fre5` | OFF | OFF | gate 关闭（-O1 不执行） |
| 216 | 　　`tree-thread2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 217 | 　　`tree-dom3` | ON | ON | 完成（复用 dom，may_peel_loop_headers = false；PROP_loop_opts_done 下 cancel_invalid_paths 只做出口检查；thread.c 的 thr_loop：latch → 循环头的线程被 thread_through_loop_header 的失败分支取消；gcc 15 struct.c 的线程 (4,5)(5,6)(6,9)：path ranger 判定条件、`opt/threadupdate.rkt` 复制块 / 重定向边 / update_profile、cleanup 中的 update_ssa 替换表） |
| 218 | 　　`tree-strlen1` | ON | ON | 完成（只有 loop_optimizer_init (LOOPS_NORMAL)；无字符串函数） |
| 219 | 　　`tree-threadfull2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 220 | 　　`tree-vrp2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 221 | 　　`tree-ccp4` | ON | ON | 完成（复用 ccp，nonzero_p；ccp_fold 改为 gimple_simplify + valueize_op_1 跟随 SSA 定义） |
| 222 | 　　`tree-wrestrict` | ON | ON | 恒等 |
| 223 | 　　`tree-dse5` | ON | ON | 完成（复用 dse） |
| 224 | 　　`tree-dce7` | ON | ON | 完成（复用 dce） |
| 225 | 　　`tree-forwprop4` | ON | ON | 完成（复用 forwprop；match.pd 的连续转换合并与 (A±C1)±C2 穿过 nop_convert 的结合，genmatch 物化中间结果为新语句） |
| 226 | 　　`tree-sink2` | ON | ON | 完成（复用 sink，unsplit） |
| 227 | 　　`tree-phiopt4` | ON | ON | 恒等 |
| 228 | 　　`tree-fab1` | ON | ON | 恒等 |
| 229 | 　　`tree-widening_mul` | OFF | OFF | gate 关闭（-O1 不执行） |
| 230 | 　　`tree-store-merging` | OFF | OFF | gate 关闭（-O1 不执行） |
| 231 | 　　`tree-cddce3` | ON | ON | 完成（复用 dce） |
| 232 | 　　`tree-sccopy2` | ON | 无 | 完成（复用 sccopy） |
| 233 | 　　`tree-tailc` | OFF | OFF | gate 关闭（-O1 不执行） |
| 234 | 　　`tree-crited1` | ON | ON | 完成（split_critical_edges） |
| 235 | 　　`tree-uninit1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 236 | 　　`tree-local-pure-const2` | ON | ON | 完成（复用 pure-const；finite_p 按循环号保存） |
| 237 | 　　`tree-modref2` | ON | ON | 完成（复用 modref；Past summary（IPA 传播对不可用被调函数的 collapse；早期摘要无用时按 IPA 分析（跳过调用）判断 IPA 摘要是否存在）与参数标志比较） |
| 238 | 　　`tree-uncprop1` | ON | ON | 完成（`opt/uncprop.rkt`：条件 / switch 出边的等价、支配树遍历替换 PHI 常量参数，gimple_can_coalesce_p 的 -O1 形式；switch 分支在 -O1 下不可达：switchlower1 先把 switch 降成条件） |
| 239 | 　`*all_optimizations_g` | OFF | OFF | gate 关闭（-O1 不执行） |
| 240 | 　　`*remove_cgraph_callee_edges` | ON | ON | 范围外 / 不比较 |
| 241 | 　　`*strip_predict_hints` | ON | ON | 范围外 / 不比较 |
| 242 | 　　`tree-cplxlower2` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 243 | 　　`tree-bitintlower2` | ON（实际未执行） | 无 | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 244 | 　　`tree-veclower22` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 245 | 　　`tree-switchlower2` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 246 | 　　`tree-ccp5` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 247 | 　　`tree-post_ipa_warn2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 248 | 　　`tree-objsz2` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 249 | 　　`tree-fab2` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 250 | 　　`tree-strlen2` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 251 | 　　`tree-copyprop5` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 252 | 　　`tree-dce8` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 253 | 　　`tree-rebuild_frequencies2` | ON（实际未执行） | 无 | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 254 | 　　`tree-sancov2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 255 | 　　`tree-asan2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 256 | 　　`tree-tsan2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 257 | 　　`tree-crited2` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 258 | 　　`tree-uninit2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 259 | 　　`tree-uncprop2` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 260 | 　`tree-assumptions` | OFF | 无 | gate 关闭（-O1 不执行） |
| 261 | 　`*tminit` | OFF | OFF | gate 关闭（-O1 不执行） |
| 262 | 　　`tree-tmmark` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 263 | 　　`tree-tmmemopt` | OFF | OFF | gate 关闭（-O1 不执行） |
| 264 | 　　`tree-tmedge` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 265 | 　`tree-simduid2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 266 | 　`tree-vtable-verify` | OFF | OFF | gate 关闭（-O1 不执行） |
| 267 | 　`tree-lower_vaarg` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 268 | 　`tree-veclower` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 269 | 　`tree-cplxlower0` | ON（实际未执行） | ON | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 270 | 　`tree-bitintlower0` | ON（实际未执行） | 无 | 未执行（-O1 下 187 个夹具都没有该 pass 的 dump：所在分组关闭或函数级 gate 为假） |
| 271 | 　`tree-sancov_O0` | OFF | OFF | gate 关闭（-O1 不执行） |
| 272 | 　`tree-switchlower_O0` | OFF | OFF | gate 关闭（-O1 不执行） |
| 273 | 　`tree-asan0` | OFF | OFF | gate 关闭（-O1 不执行） |
| 274 | 　`tree-tsan0` | OFF | OFF | gate 关闭（-O1 不执行） |
| 275 | 　`tree-musttail` | OFF | 无 | gate 关闭（-O1 不执行） |
| 276 | 　`tree-sanopt` | OFF | OFF | gate 关闭（-O1 不执行） |
| 277 | 　`tree-ehcleanup2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 278 | 　`tree-resx` | OFF | OFF | gate 关闭（-O1 不执行） |
| 279 | 　`tree-nrv` | ON | ON | 恒等 |
| 280 | 　`tree-isel` | ON | ON | 恒等 |
| 281 | 　`tree-hardcbr` | OFF | OFF | gate 关闭（-O1 不执行） |
| 282 | 　`tree-hardcmp` | OFF | OFF | gate 关闭（-O1 不执行） |
| 283 | 　`tree-waccess3` | ON | ON | 完成（警告未移植；后期实例在夹具上不做 pointer query，计数为 0） |
| 284 | 　`tree-optimized` | ON | ON | 完成（execute_fixup_cfg + cleanup_tree_cfg，TODO_remove_unused_locals） |
| 285 | 　`*warn_function_noreturn` | OFF | OFF | gate 关闭（-O1 不执行） |
| 286 | 　`rtl-expand` | ON | ON | 范围外（RTL 后端） |
| 287 | 　`*rest_of_compilation` | ON | ON | 范围外 / 不比较 |
| 288 | 　　`rtl-vregs` | ON | ON | 范围外（RTL 后端） |
| 289 | 　　`rtl-into_cfglayout` | ON | ON | 范围外（RTL 后端） |
| 290 | 　　`rtl-jump` | ON | ON | 范围外（RTL 后端） |
| 291 | 　　`rtl-subreg1` | ON | ON | 范围外（RTL 后端） |
| 292 | 　　`rtl-dfinit` | ON | ON | 范围外（RTL 后端） |
| 293 | 　　`rtl-cse1` | ON | ON | 范围外（RTL 后端） |
| 294 | 　　`rtl-fwprop1` | ON | ON | 范围外（RTL 后端） |
| 295 | 　　`rtl-cprop1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 296 | 　　`rtl-hoist` | OFF | OFF | gate 关闭（-O1 不执行） |
| 297 | 　　`rtl-hardreg_pre` | ON | 无 | 范围外（RTL 后端） |
| 298 | 　　`rtl-cprop2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 299 | 　　`rtl-store_motion` | OFF | OFF | gate 关闭（-O1 不执行） |
| 300 | 　　`rtl-cse_local` | OFF | OFF | gate 关闭（-O1 不执行） |
| 301 | 　　`rtl-ce1` | ON | ON | 范围外（RTL 后端） |
| 302 | 　　`rtl-reginfo` | ON | ON | 范围外（RTL 后端） |
| 303 | 　　`rtl-loop2` | ON | ON | 范围外（RTL 后端） |
| 304 | 　　　`rtl-loop2_init` | ON | ON | 范围外（RTL 后端） |
| 305 | 　　　`rtl-loop2_invariant` | ON | ON | 范围外（RTL 后端） |
| 306 | 　　　`rtl-loop2_unroll` | OFF | OFF | gate 关闭（-O1 不执行） |
| 307 | 　　　`rtl-loop2_doloop` | OFF | OFF | gate 关闭（-O1 不执行） |
| 308 | 　　　`rtl-loop2_done` | ON | ON | 范围外（RTL 后端） |
| 309 | 　　`rtl-subreg2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 310 | 　　`rtl-web` | OFF | OFF | gate 关闭（-O1 不执行） |
| 311 | 　　`rtl-cprop3` | OFF | OFF | gate 关闭（-O1 不执行） |
| 312 | 　　`rtl-cse2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 313 | 　　`rtl-dse1` | ON | ON | 范围外（RTL 后端） |
| 314 | 　　`rtl-fwprop2` | ON | ON | 范围外（RTL 后端） |
| 315 | 　　`rtl-auto_inc_dec` | ON | ON | 范围外（RTL 后端） |
| 316 | 　　`rtl-init-regs` | ON | ON | 范围外（RTL 后端） |
| 317 | 　　`rtl-ud_dce` | OFF | OFF | gate 关闭（-O1 不执行） |
| 318 | 　　`rtl-ext_dce` | OFF | 无 | gate 关闭（-O1 不执行） |
| 319 | 　　`rtl-combine` | ON | ON | 范围外（RTL 后端） |
| 320 | 　　`rtl-late_combine1` | OFF | 无 | gate 关闭（-O1 不执行） |
| 321 | 　　`rtl-ce2` | ON | ON | 范围外（RTL 后端） |
| 322 | 　　`rtl-cc_fusion` | OFF | OFF | gate 关闭（-O1 不执行） |
| 323 | 　　`rtl-jump_after_combine` | OFF | OFF | gate 关闭（-O1 不执行） |
| 324 | 　　`rtl-bbpart` | OFF | OFF | gate 关闭（-O1 不执行） |
| 325 | 　　`rtl-outof_cfglayout` | ON | ON | 范围外（RTL 后端） |
| 326 | 　　`rtl-split1` | ON | ON | 范围外（RTL 后端） |
| 327 | 　　`rtl-subreg3` | ON | ON | 范围外（RTL 后端） |
| 328 | 　　`*stack_ptr_mod` | ON | ON | 范围外 / 不比较 |
| 329 | 　　`rtl-mode_sw` | ON | OFF | 范围外（RTL 后端） |
| 330 | 　　`rtl-asmcons` | ON | ON | 范围外（RTL 后端） |
| 331 | 　　`rtl-sms` | OFF | OFF | gate 关闭（-O1 不执行） |
| 332 | 　　`rtl-lr_shrinkage` | OFF | OFF | gate 关闭（-O1 不执行） |
| 333 | 　　`rtl-early_ra` | OFF | 无 | gate 关闭（-O1 不执行） |
| 334 | 　　`rtl-sched1` | OFF | OFF | gate 关闭（-O1 不执行） |
| 335 | 　　`rtl-avoid_store_forwarding` | OFF | 无 | gate 关闭（-O1 不执行） |
| 336 | 　　`rtl-ldp_fusion1` | ON | 无 | 范围外（RTL 后端） |
| 337 | 　　`rtl-early_remat` | OFF | OFF | gate 关闭（-O1 不执行） |
| 338 | 　　`rtl-ira` | ON | ON | 范围外（RTL 后端） |
| 339 | 　　`rtl-reload` | ON | ON | 范围外（RTL 后端） |
| 340 | 　　`*all-postreload` | OFF | OFF | gate 关闭（-O1 不执行） |
| 341 | 　　　`rtl-postreload` | OFF | OFF | gate 关闭（-O1 不执行） |
| 342 | 　　　`rtl-late_combine2` | OFF | 无 | gate 关闭（-O1 不执行） |
| 343 | 　　　`rtl-gcse2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 344 | 　　　`rtl-split2` | ON | ON | 范围外（RTL 后端） |
| 345 | 　　　`rtl-ree` | OFF | OFF | gate 关闭（-O1 不执行） |
| 346 | 　　　`rtl-cmpelim` | ON | ON | 范围外（RTL 后端） |
| 347 | 　　　`rtl-pro_and_epilogue` | ON | ON | 范围外（RTL 后端） |
| 348 | 　　　`rtl-dse2` | ON | ON | 范围外（RTL 后端） |
| 349 | 　　　`rtl-csa` | OFF | OFF | gate 关闭（-O1 不执行） |
| 350 | 　　　`rtl-jump2` | ON | ON | 范围外（RTL 后端） |
| 351 | 　　　`rtl-compgotos` | OFF | OFF | gate 关闭（-O1 不执行） |
| 352 | 　　　`rtl-sched_fusion` | OFF | OFF | gate 关闭（-O1 不执行） |
| 353 | 　　　`rtl-ldp_fusion2` | ON | 无 | 范围外（RTL 后端） |
| 354 | 　　　`rtl-peephole2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 355 | 　　　`rtl-ce3` | ON | ON | 范围外（RTL 后端） |
| 356 | 　　　`rtl-rnreg` | OFF | OFF | gate 关闭（-O1 不执行） |
| 357 | 　　　`rtl-fma_steering` | OFF | OFF | gate 关闭（-O1 不执行） |
| 358 | 　　　`rtl-fold_mem_offsets` | OFF | 无 | gate 关闭（-O1 不执行） |
| 359 | 　　　`rtl-cprop_hardreg` | ON | ON | 范围外（RTL 后端） |
| 360 | 　　　`rtl-rtl_dce` | ON | ON | 范围外（RTL 后端） |
| 361 | 　　　`rtl-speculation` | OFF | OFF | gate 关闭（-O1 不执行） |
| 362 | 　　　`rtl-bbro` | ON | ON | 范围外（RTL 后端） |
| 363 | 　　　`*leaf_regs` | ON | ON | 范围外 / 不比较 |
| 364 | 　　　`rtl-split3` | OFF | OFF | gate 关闭（-O1 不执行） |
| 365 | 　　　`rtl-sched2` | OFF | OFF | gate 关闭（-O1 不执行） |
| 366 | 　　　`*stack_regs` | OFF | OFF | gate 关闭（-O1 不执行） |
| 367 | 　　　　`rtl-split4` | OFF | OFF | gate 关闭（-O1 不执行） |
| 368 | 　　　　`rtl-stack` | ON | ON | 范围外（RTL 后端） |
| 369 | 　　`rtl-smstarts` | OFF | 无 | gate 关闭（-O1 不执行） |
| 370 | 　　`(null)` | OFF | 无 | gate 关闭（-O1 不执行） |
| 371 | 　　`rtl-late_pro_and_epilogue` | OFF | 无 | gate 关闭（-O1 不执行） |
| 372 | 　　`*all-late_compilation` | OFF | OFF | gate 关闭（-O1 不执行） |
| 373 | 　　　`rtl-zero_call_used_regs` | ON | ON | 范围外（RTL 后端） |
| 374 | 　　　`rtl-alignments` | ON | ON | 范围外（RTL 后端） |
| 375 | 　　　`rtl-vartrack` | OFF | OFF | gate 关闭（-O1 不执行） |
| 376 | 　　　`*free_cfg` | ON | ON | 范围外 / 不比较 |
| 377 | 　　　`rtl-mach` | OFF | OFF | gate 关闭（-O1 不执行） |
| 378 | 　　　`rtl-barriers` | ON | ON | 范围外（RTL 后端） |
| 379 | 　　　`rtl-dbr` | OFF | OFF | gate 关闭（-O1 不执行） |
| 380 | 　　　`rtl-split5` | ON | ON | 范围外（RTL 后端） |
| 381 | 　　　`rtl-eh_ranges` | OFF | OFF | gate 关闭（-O1 不执行） |
| 382 | 　　　`rtl-bti` | OFF | OFF | gate 关闭（-O1 不执行） |
| 383 | 　　　`rtl-shorten` | ON | ON | 范围外（RTL 后端） |
| 384 | 　　　`rtl-nothrow` | ON | ON | 范围外（RTL 后端） |
| 385 | 　　　`rtl-dwarf2` | ON | ON | 范围外（RTL 后端） |
| 386 | 　　　`rtl-final` | ON | ON | 范围外（RTL 后端） |
| 387 | 　　`rtl-dfinish` | ON | ON | 范围外（RTL 后端） |
| 388 | 　`*clean_state` | ON | ON | 范围外 / 不比较 |

gcc-12 独有的 pass（gcc-15 树中不存在）：`tree-phiprop`, `rtl-tag_collision_avoidance`。

## 4. 晚期 GIMPLE 序列的复用关系

`all_optimizations` 中可直接复用已实现 pass 的实例：ccp2/3/4（`opt/ccp.rkt`）、forwprop2/3/4、fre3 及后续、dse2/3/4/5、dce2 到 dce7、cddce2/3（≥O2 的 aggressive 模式未做）、phiprop2、mergephi2/3、sccopy2、local-pure-const2、modref2、profile 重建（rebuild_frequencies）。全新的：alias（PTA）、retslot、stdarg、cdce、cselim、copyprop、ifcombine、phiopt、ch、cplxlower、bitintlower、sra、dom、reassoc、pow、laddress、lim、sink、循环优化族（fix_loops 到 loopdone：sccp、ivcanon、cunroll、ivopts）、veclower、switchlower、sincos、slsr、strlen、wrestrict、fab、crited、uncprop、nrv、isel，以及 expand 前的 out-of-SSA（TER、变量合并）。IPA 阶段：inline（夹具中 static `twice` 在此被内联，之后 remove_symbols 删除它）、pure-const / modref 的 SCC 传播、cdtor、static-var、single-use、simdclone、targetclone、profile；cp / icf / sra / devirt 在 -O1 关闭。

## 5. 优化开关全表（`gcc-15 -Q --help=optimizers`）

| 开关 | -O0 | -O1 | -O2 | -O3 | 状态 |
|---|---|---|---|---|---|
| `--param=lto-partition-locality-cloning=` | maximal | maximal | maximal | maximal | 不在 -O1 范围（默认关闭） |
| `-faggressive-loop-optimizations` | ● | ● | ● | ● | 未移植 |
| `-falign-functions` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-falign-functions=` |  |  | 32:16 | 32:16 | 不在 -O1 范围（默认关闭） |
| `-falign-jumps` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-falign-jumps=` |  |  | 4 | 4 | 不在 -O1 范围（默认关闭） |
| `-falign-labels` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-falign-loops` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-falign-loops=` |  |  | 32:16 | 32:16 | 不在 -O1 范围（默认关闭） |
| `-fallocation-dce` | ● | ● | ● | ● | 未移植 |
| `-fallow-store-data-races` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fassociative-math` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fassume-sane-operators-new-delete` | available in C++, ObjC++ | available in C++, ObjC++ | available in C++, ObjC++ | available in C++, ObjC++ | 不在 -O1 范围（默认关闭） |
| `-fasynchronous-unwind-tables` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fauto-inc-dec` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-favoid-store-forwarding` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fbit-tests` | ○ | ● | ● | ● | 未移植（switchlower） |
| `-fbranch-count-reg` | ○ | ● | ● | ● | 未移植 |
| `-fbranch-probabilities` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fcaller-saves` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fcode-hoisting` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fcombine-stack-adjustments` | ○ | ● | ● | ● | 未移植 |
| `-fcompare-elim` | ○ | ● | ● | ● | 未移植 |
| `-fconserve-stack` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fcprop-registers` | ○ | ● | ● | ● | 未移植 |
| `-fcrossjumping` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fcse-follow-jumps` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fcx-fortran-rules` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fcx-limited-range` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fdce` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fdefer-pop` | ○ | ● | ● | ● | 未移植 |
| `-fdelayed-branch` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fdelete-dead-exceptions` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fdevirtualize` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fdevirtualize-speculatively` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fdse` | ○ | ● | ● | ● | 未移植 |
| `-fearly-inlining` | ● | ● | ● | ● | 恒等（不内联） |
| `-fexceptions` | available in D, Modula-2 | available in D, Modula-2 | available in D, Modula-2 | available in D, Modula-2 | 不在 -O1 范围（默认关闭） |
| `-fexcess-precision=[fast|standard|16]` | default | default | default | default | 不在 -O1 范围（默认关闭） |
| `-fexpensive-optimizations` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fext-dce` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-ffinite-loops` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-ffinite-math-only` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-ffloat-store` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-ffold-mem-offsets` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-ffold-simple-inlines` | available in C++, ObjC++ | available in C++, ObjC++ | available in C++, ObjC++ | available in C++, ObjC++ | 不在 -O1 范围（默认关闭） |
| `-fforward-propagate` | ○ | ● | ● | ● | 未移植 |
| `-ffp-contract=[off|on|fast]` | fast | fast | fast | fast | 不在 -O1 范围（默认关闭） |
| `-ffp-int-builtin-inexact` | ● | ● | ● | ● | 部分 |
| `-ffunction-cse` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fgcse` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fgcse-after-reload` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-fgcse-las` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fgcse-lm` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fgcse-sm` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fgraphite` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fgraphite-identity` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fguess-branch-probability` | ○ | ● | ● | ● | 完成（profile_estimate） |
| `-fhandle-exceptions` | -fexceptions | -fexceptions | -fexceptions | -fexceptions | 不在 -O1 范围（默认关闭） |
| `-fhardcfr-check-noreturn-calls=[always|no-xthrow|nothrow|never]` | default | default | default | default | 不在 -O1 范围（默认关闭） |
| `-fhardcfr-skip-leaf` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fharden-compares` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fharden-conditional-branches` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fharden-control-flow-redundancy` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fhoist-adjacent-loads` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fif-conversion` | ○ | ● | ● | ● | 未移植 |
| `-fif-conversion2` | ○ | ● | ● | ● | 未移植 |
| `-findirect-inlining` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-finline` | ○ | ● | ● | ● | 未移植 |
| `-finline-atomics` | ● | ● | ● | ● | 未移植 |
| `-finline-functions` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-finline-functions-called-once` | ○ | ● | ● | ● | 未移植 |
| `-finline-small-functions` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-finline-stringops` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-finline-stringops=` | default | default | default | default | 不在 -O1 范围（默认关闭） |
| `-fipa-bit-cp` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fipa-cp` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fipa-cp-clone` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-fipa-icf` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fipa-icf-functions` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fipa-icf-variables` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fipa-modref` | ○ | ● | ● | ● | 完成（local 实例）；IPA 传播未 |
| `-fipa-profile` | ○ | ● | ● | ● | 范围外 |
| `-fipa-pta` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fipa-pure-const` | ○ | ● | ● | ● | 完成（local 实例）；IPA 传播未 |
| `-fipa-ra` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fipa-reference` | ○ | ● | ● | ● | 范围外 |
| `-fipa-reference-addressable` | ○ | ● | ● | ● | 范围外 |
| `-fipa-reorder-for-locality` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fipa-sra` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fipa-stack-alignment` | ● | ● | ● | ● | 范围外 |
| `-fipa-strict-aliasing` | ● | ● | ● | ● | -O1 无 strict aliasing，alias set 恒 0 |
| `-fipa-vrp` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fira-algorithm=[CB|priority]` | CB | CB | CB | CB | 不在 -O1 范围（默认关闭） |
| `-fira-hoist-pressure` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fira-loop-pressure` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fira-region=[one|all|mixed]` | one | one | one | one | 不在 -O1 范围（默认关闭） |
| `-fira-share-save-slots` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fira-share-spill-slots` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fisolate-erroneous-paths-attribute` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fisolate-erroneous-paths-dereference` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fivopts` | ● | ● | ● | ● | 完成（ivopts） |
| `-fjump-tables` | ○ | ● | ● | ● | 未移植（switchlower） |
| `-fkeep-gc-roots-live` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-flate-combine-instructions` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-flifetime-dse` | ● | ● | ● | ● | 未移植 |
| `-flifetime-dse=<0,2>` | 2 | 2 | 2 | 2 | 不在 -O1 范围（默认关闭） |
| `-flimit-function-alignment` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-flive-patching` | -flive-patching=inline-clone | -flive-patching=inline-clone | -flive-patching=inline-clone | -flive-patching=inline-clone | 不在 -O1 范围（默认关闭） |
| `-flive-patching=[inline-only-static|inline-clone]` | default | default | default | default | 不在 -O1 范围（默认关闭） |
| `-flive-range-shrinkage` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-floop-interchange` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-floop-nest-optimize` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-floop-parallelize-all` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-floop-unroll-and-jam` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-flra-remat` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fmalloc-dce` | ● | ● | ● | ● | 未移植 |
| `-fmalloc-dce=<0,2>` | 0 | 0 | 0 | 0 | 不在 -O1 范围（默认关闭） |
| `-fmath-errno` | ● | ● | ● | ● | 部分（折叠子集） |
| `-fmin-function-alignment=` | 0 | 0 | 0 | 0 | 不在 -O1 范围（默认关闭） |
| `-fmodulo-sched` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fmodulo-sched-allow-regmoves` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fmove-loop-invariants` | ○ | ● | ● | ● | 未移植 |
| `-fmove-loop-stores` | ○ | ● | ● | ● | 未移植 |
| `-fno-inline-stringops` | ● | ● | ● | ● | 未移植 |
| `-fno-threadsafe-statics` | available in C++, ObjC++ | available in C++, ObjC++ | available in C++, ObjC++ | available in C++, ObjC++ | 不在 -O1 范围（默认关闭） |
| `-fnon-call-exceptions` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fnothrow-opt` | available in C++, ObjC++ | available in C++, ObjC++ | available in C++, ObjC++ | available in C++, ObjC++ | 不在 -O1 范围（默认关闭） |
| `-fomit-frame-pointer` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fopenmp-target-simd-clone=` | none | none | nohost | nohost | 不在 -O1 范围（默认关闭） |
| `-fopt-info` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-foptimize-crc` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-foptimize-sibling-calls` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-foptimize-strlen` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fpack-struct` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fpartial-inlining` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fpcc-struct-return` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fpeel-loops` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-fpeephole` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fpeephole2` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fplt` | ● | ● | ● | ● | 范围外 |
| `-fpredictive-commoning` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-fprintf-return-value` | ● | ● | ● | ● | 部分（折叠子集） |
| `-fprofile-partial-training` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fprofile-reorder-functions` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-freciprocal-math` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-free` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-freg-struct-return` | -fpcc-struct-return | -fpcc-struct-return | -fpcc-struct-return | -fpcc-struct-return | 不在 -O1 范围（默认关闭） |
| `-frename-registers` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-freorder-blocks` | ○ | ● | ● | ● | 未移植 |
| `-freorder-blocks-algorithm=[simple|stc]` | simple | simple | stc | stc | 不在 -O1 范围（默认关闭） |
| `-freorder-blocks-and-partition` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-freorder-functions` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-frerun-cse-after-loop` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-freschedule-modulo-scheduled-loops` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-frounding-math` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-frtti` | available in C++, D, ObjC++ | available in C++, D, ObjC++ | available in C++, D, ObjC++ | available in C++, D, ObjC++ | 不在 -O1 范围（默认关闭） |
| `-fsave-optimization-record` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fsched-critical-path-heuristic` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fsched-dep-count-heuristic` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fsched-group-heuristic` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fsched-interblock` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fsched-last-insn-heuristic` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fsched-pressure` | ○ | ● | ● | ● | 未移植 |
| `-fsched-rank-heuristic` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fsched-spec` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fsched-spec-insn-heuristic` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fsched-spec-load` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fsched-spec-load-dangerous` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fsched-stalled-insns` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fsched-stalled-insns-dep` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fsched2-use-superblocks` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fschedule-fusion` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fschedule-insns` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-fschedule-insns2` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fsection-anchors` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fsel-sched-pipelining` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fsel-sched-pipelining-outer-loops` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fsel-sched-reschedule-pipelined` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fselective-scheduling` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fselective-scheduling2` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fsemantic-interposition` | ● | ● | ● | ● | 简化模型 |
| `-fshort-enums` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fshort-wchar` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fshrink-wrap` | ○ | ● | ● | ● | 未移植 |
| `-fshrink-wrap-separate` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fsignaling-nans` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fsigned-zeros` | ● | ● | ● | ● | 部分 |
| `-fsimd-cost-model=[unlimited|dynamic|cheap|very-cheap]` | unlimited | unlimited | unlimited | unlimited | 不在 -O1 范围（默认关闭） |
| `-fsingle-precision-constant` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fsplit-ivs-in-unroller` | ● | ● | ● | ● | 未移植（-O1 的 cunroll 不用） |
| `-fsplit-loops` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-fsplit-paths` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-fsplit-wide-types` | ○ | ● | ● | ● | 未移植 |
| `-fsplit-wide-types-early` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fssa-backprop` | ● | ● | ● | ● | 未移植 |
| `-fssa-phiopt` | ○ | ● | ● | ● | 恒等 / 未移植 |
| `-fstack-clash-protection` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fstack-protector` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fstack-protector-all` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fstack-protector-explicit` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fstack-protector-strong` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fstack-reuse=[all|named_vars|none]` | all | all | all | all | 不在 -O1 范围（默认关闭） |
| `-fstdarg-opt` | ● | ● | ● | ● | 恒等（stdarg） |
| `-fstore-merging` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fstrict-aliasing` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-fstrict-enums` | available in C++, ObjC++ | available in C++, ObjC++ | available in C++, ObjC++ | available in C++, ObjC++ | 不在 -O1 范围（默认关闭） |
| `-fstrict-volatile-bitfields` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fthread-jumps` | ○ | ● | ● | ● | 部分（dom 的前向线程化：分析、path ranger（≥13）、取消规则、`opt/threadupdate.rkt` 的 CFG 更新（含同一块多条路径的模板块复制、joiner 块复制（thread.c 的 thr_join）、thread_through_loop_header 的判定与取消（thr_loop）；循环头剥离变换未移植）；后向线程器 ethread 完成（`opt/threadbackward.rkt`），thread / threadfull 在 -O1 关闭） |
| `-ftoplevel-reorder` | ○ | ● | ● | ● | 简化模型 |
| `-ftracer` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-ftrapping-math` | ● | ● | ● | ● | 部分 |
| `-ftrapv` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-ftree-bit-ccp` | ○ | ● | ● | ● | 完成（ccp1） |
| `-ftree-builtin-call-dce` | ○ | ● | ● | ● | 恒等（cdce） |
| `-ftree-ccp` | ○ | ● | ● | ● | 完成（ccp1） |
| `-ftree-ch` | ○ | ● | ● | ● | 完成（ch2） |
| `-ftree-coalesce-vars` | ○ | ● | ● | ● | 未移植（out-of-SSA） |
| `-ftree-copy-prop` | ○ | ● | ● | ● | 完成（copyprop1/2） |
| `-ftree-cselim` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-ftree-dce` | ○ | ● | ● | ● | 完成（cddce1、dce2；后续实例未） |
| `-ftree-dominator-opts` | ○ | ● | ● | ● | 完成（dom2） |
| `-ftree-dse` | ○ | ● | ● | ● | 完成（dse1） |
| `-ftree-forwprop` | ● | ● | ● | ● | 完成（forwprop1） |
| `-ftree-fre` | ○ | ● | ● | ● | 完成（fre1） |
| `-ftree-loop-distribute-patterns` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-ftree-loop-distribution` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-ftree-loop-im` | ● | ● | ● | ● | 部分（语句与 PHI 的不变量外提；存储外提、内存引用独立性分析未移植） |
| `-ftree-loop-ivcanon` | ● | ● | ● | ● | 完成（ivcanon） |
| `-ftree-loop-optimize` | ● | ● | ● | ● | 完成（loop 到 loopdone、no_loop） |
| `-ftree-loop-vectorize` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-ftree-lrs` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-ftree-parallelize-loops=<number>` | 1 | 1 | 1 | 1 | 不在 -O1 范围（默认关闭） |
| `-ftree-partial-pre` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-ftree-phiprop` | ● | ● | ● | ● | 恒等 |
| `-ftree-pre` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-ftree-pta` | ○ | ● | ● | ● | 恒等 / 未移植（PTA） |
| `-ftree-reassoc` | ● | ● | ● | ● | 完成（reassoc1 串行子集） |
| `-ftree-scev-cprop` | ● | ● | ● | ● | 完成（sccp） |
| `-ftree-sink` | ○ | ● | ● | ● | 完成（sink1 / sink2，含公共 store 合并） |
| `-ftree-slp-vectorize` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-ftree-slsr` | ○ | ● | ● | ● | 完成（slsr） |
| `-ftree-sra` | ○ | ● | ● | ● | 完成（esra）/ 恒等（late sra） |
| `-ftree-switch-conversion` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-ftree-tail-merge` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-ftree-ter` | ○ | ● | ● | ● | 未移植（out-of-SSA） |
| `-ftree-vectorize` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-ftree-vrp` | ○ | ○ | ● | ● | 不在 -O1 范围（-O2） |
| `-ftrivial-auto-var-init=[uninitialized|pattern|zero]` | uninitialized | uninitialized | uninitialized | uninitialized | 不在 -O1 范围（默认关闭） |
| `-funconstrained-commons` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-funreachable-traps` | ● | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-funroll-all-loops` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-funroll-completely-grow-size` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-funroll-loops` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-funsafe-math-optimizations` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-funswitch-loops` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-funwind-tables` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-fvar-tracking` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fvar-tracking-assignments` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fvar-tracking-assignments-toggle` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fvar-tracking-uninit` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fvariable-expansion-in-unroller` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fvect-cost-model=[unlimited|dynamic|cheap|very-cheap]` | default | default | very-cheap | dynamic | 不在 -O1 范围（默认关闭） |
| `-fversion-loops-for-strides` | ○ | ○ | ○ | ● | 不在 -O1 范围（-O3） |
| `-fvpt` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fweb` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fwrapv` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-fwrapv-pointer` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-gstatement-frontiers` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-mearly-ldp-fusion` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-mearly-ra=` | none | none | all | all | 不在 -O1 范围（默认关闭） |
| `-mlate-ldp-fusion` | ● | ● | ● | ● | -O0 即启用（语义 / 后端开关） |
| `-mlow-precision-div` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-mlow-precision-recip-sqrt` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |
| `-mlow-precision-sqrt` | ○ | ○ | ○ | ○ | 不在 -O1 范围（默认关闭） |

● 启用，○ 关闭，其他为开关的非布尔取值。

## 6. 测试

- 测试数未随本次生成记录（运行时加 `--o1-tests N --suite P/T`）。
- 测试驱动按 GCC 的阶段顺序：先对全部函数 gimplify 到 SSA（`ipa-build_ssa_passes`），再逐函数跑 `ipa-opt_local_passes`；调用的 ECF 位按被调声明动态查询（`gimple_call_flags` 语义）。
