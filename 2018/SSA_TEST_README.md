# SSA Cabal 测试使用说明

## 目录

```text
ssa.cabal
ssa.pdf
src/
    SSA.hs
 test/
    tests.hs
```

`SSA.hs` 顶部：

```haskell
module SSA where

import Data.Maybe
import Data.List
```

本测试套件仅依赖 base

## 运行

在包含 ssa.cabal 的项目根目录打开 PowerShell。

如果需要cabal repl, 需要启用：

```
cabal configure --enable-tests
```

全部必做部分（10,614 条测试）：

```powershell
cabal test --test-show-details=direct
```

只显示失败、异常、超时和汇总：

```powershell
cabal test --test-show-details=direct --test-options="--quiet"
```

按测试名称中的子字符串筛选，以下分别只运行 Part I、II、III：

```powershell
cabal test --test-show-details=direct --test-options="I/"
cabal test --test-show-details=direct --test-options="II/"
cabal test --test-show-details=direct --test-options="III/"
```

只运行常量传播测试：

```powershell
cabal test --test-show-details=direct --test-options="II/propagate"
```

列出测试名称，不执行：

```powershell
cabal test --test-show-details=direct --test-options="--list"
```

启用可选 Part IV（额外 212 条，共 10,826 条）：

```powershell
cabal test -fpartiv --test-show-details=direct --test-options="--quiet"
```

只运行可选 Part IV：

```powershell
cabal test -fpartiv --test-show-details=direct --test-options="IV/"
```

也可以绕过 Cabal 直接运行必做部分：

```powershell
runghc -isrc test/tests.hs --quiet
```

## 覆盖范围

| 部分 | 数量 | 内容 |
| --- | ---: | --- |
| Part I | 1,539 | update、四种运算、eval（包括嵌套表达式）、赋值、条件分支、do-while、示例函数 |
| Part II | 8,507 | foldConst、sub、大量操作数组合、常量传播、长依赖链、分支与循环、固定点、幂等性 |
| Part III | 568 | unPhi 精确结构、多个 phi、嵌套条件、循环、optimise、独立解释器语义验证 |
| Part IV（默认关闭） | 212 | makeSSA 的函数信息保留、单赋值、表达式平坦化、转换前后返回值验证 |

Part II 严格使用题目指定的折叠规则，不要求乘零、乘一或 Phi(Var x, Var x) 等额外优化。原程序与优化程序的返回值通过测试文件内的独立解释器比较，避免学生解释器与优化器出现相同错误而互相掩盖。

Part IV 不要求特定变量命名方式，也不与示例 SSA 做逐字比较；它仍不是 SSA 正确性的完整证明。

## 失败与超时

- PASS：该条测试通过。
- FAIL：结果不符，显示期望值和实际值。
- ERROR：求值抛出异常，例如实现仍为 undefined。
- TIMEOUT：该条测试超过 1 秒。
