# 2023 · Cryptic Clue Solving

在 `2023` 目录打开终端，编辑 `Solver.hs`。词库按当前目录读取，请保留 `thesaurus.txt` 的位置。

```sh
cd "$HOME/Desktop/past papers/2023"
cabal test
```

建议先做 `cleanUp`。每写完一个函数，可以只跑对应的测试。

```sh
cabal test --test-options="I/cleanUp"
cabal test --test-options="I/"
cabal test --test-options="II/matches"
cabal test --test-options="III/"
cabal test -fpartiv --test-options="IV/"
cabal test -fpartiv
```

| 部分 | 条数 | 检查内容 |
| --- | ---: | --- |
| I | 441 | 清理标点、大小写、切分、撤销插入、空列表和重复元素 |
| II | 154 | 五种树的匹配、嵌套、词库查询、长度限制和多解 |
| III | 102 | 解析规则、双向连接词、前 19 条线索的解析与完整解答 |
| IV（选做） | 31 | HiddenWord 的边界、跨词条件、后 5 条线索和全部 24 条的答案 |

默认共 697 条，开启 Part IV 后共 728 条。每组默认显示通过数和前两个失败示例。用 `cabal test --test-options="I/ --verbose"` 查看 Part I 每一条结果，用 `cabal test --test-options="--list"` 列出用例。单条限时 3 秒。原模板中的 `undefined` 会报 ERROR，`const []` 可能恰好通过期望空列表的用例。

完成 `split2` 和 `split3` 后，按模板注释启用 `split2M` 和 `split3M`。测试通过解析结果间接检查镜像切分。结果顺序不影响评分，多个切分位置和不同解析树会分别计数。对 `clues !! 16`，本地独立核对得到 45 个不含 HiddenWord 的解析，加入隐藏词规则后得到题面示例中的 72 个。Part III 仅统计前者。

[试卷](spec.pdf)、`Clues.hs`、`WordData.hs` 和词库取自 [Imperial 原题目录](https://www.doc.ic.ac.uk/~ajf/haskelltests/cluesolving/)。本目录的测试为配套练习自编，未使用学校的评分脚本。
