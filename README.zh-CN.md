> **译者说明**：本文为 [koalaman/shellcheck](https://github.com/koalaman/shellcheck) 官方英文 README（`master` 分支，对应 ShellCheck v0.12.0）的完整中文翻译。README 中的全部安装命令已于 2027-01-01 逐条实测与核验，核验结果见本 Pull Request 描述。译文遵循原项目 GNU GPLv3 许可提交。

[![Build Status](https://github.com/koalaman/shellcheck/actions/workflows/build.yml/badge.svg)](https://github.com/koalaman/shellcheck/actions/workflows/build.yml)


# ShellCheck —— Shell 脚本静态分析工具

ShellCheck 是一款 GPLv3 工具，可为 bash/sh Shell 脚本提供警告和改进建议：

![终端截图：高亮显示 Shell 脚本中有问题的代码行](doc/terminal.png)

ShellCheck 的目标是：

* 指出并解释典型的初学者语法问题，这类问题往往让 Shell 给出晦涩难懂的错误信息。

* 指出并解释典型的中级语义问题，这类问题会导致 Shell 出现奇怪、反直觉的行为。

* 指出细微的注意事项、边界情况和陷阱，以免高级用户原本可用的脚本在未来某些场景下失效。

想了解 ShellCheck 能帮你发现哪些问题，请查看[错误代码示例集](README.md#user-content-错误代码示例集)！

## 目录

* [如何使用](#如何使用)
  * [在线使用](#在线使用)
  * [在终端中使用](#在终端中使用)
  * [在编辑器中使用](#在编辑器中使用)
  * [在构建或测试套件中使用](#在构建或测试套件中使用)
* [安装](#安装)
* [从源码编译](#从源码编译)
  * [安装 Cabal](#安装-cabal)
  * [编译 ShellCheck](#编译-shellcheck)
  * [运行测试](#运行测试)
* [错误代码示例集](#错误代码示例集)
  * [引号](#引号)
  * [条件判断](#条件判断)
  * [常见误用命令](#常见误用命令)
  * [新手常见错误](#新手常见错误)
  * [代码风格](#代码风格)
  * [数据与类型错误](#数据与类型错误)
  * [健壮性](#健壮性)
  * [可移植性](#可移植性)
  * [其他问题](#其他问题)
* [用户评价](#用户评价)
* [忽略问题](#忽略问题)
* [报告缺陷](#报告缺陷)
* [参与贡献](#参与贡献)
* [版权](#版权)
* [其他资源](#其他资源)

## 如何使用

使用 ShellCheck 的方式有很多！

### 在线使用

将 Shell 脚本粘贴到 <https://www.shellcheck.net>，即可立即获得反馈。

[ShellCheck.net](https://www.shellcheck.net) 始终与最新的 git 提交保持同步，是体验 ShellCheck 最简单的方式。快推荐给你的朋友吧！

### 在终端中使用

在终端中运行 `shellcheck yourscript`，即可立刻得到如上图所示的输出。

### 在编辑器中使用

你可以在多种编辑器中直接看到 ShellCheck 的建议：

* Vim，通过 [ALE](https://github.com/w0rp/ale)、[Neomake](https://github.com/neomake/neomake) 或 [Syntastic](https://github.com/scrooloose/syntastic)：

![Vim 中内联显示 shellcheck 反馈的截图](doc/vim-syntastic.png)。

* Emacs，通过 [Flycheck](https://github.com/flycheck/flycheck) 或 [Flymake](https://github.com/federicotdn/flymake-shellcheck)：

![Emacs 中内联显示 shellcheck 反馈的截图](doc/emacs-flycheck.png)。

* Sublime，通过 [SublimeLinter](https://github.com/SublimeLinter/SublimeLinter-shellcheck)。

* Pulsar Edit（原 Atom），通过 [linter-shellcheck-pulsar](https://github.com/pulsar-cooperative/linter-shellcheck-pulsar)。

* VSCode，通过 [vscode-shellcheck](https://github.com/timonwong/vscode-shellcheck)。

* 大多数其他编辑器，通过 [GCC 错误格式兼容](shellcheck.1.md#user-content-formats)。

### 在构建或测试套件中使用

虽然 ShellCheck 主要用于交互式检查，但也可以轻松集成到构建或测试套件中。它规范地使用退出码，因此只需在流程中加入一条 `shellcheck` 命令即可。

例如，在 Makefile 中：

```Makefile
check-scripts:
    # Fail if any of these files have warnings
    shellcheck myscripts/*.sh
```

或在 Travis CI 的 `.travis.yml` 文件中：

```yaml
script:
  # Fail if any of these files have warnings
  - shellcheck myscripts/*.sh
```

已预装 ShellCheck、开箱即用的服务与平台：

* [Travis CI](https://travis-ci.org/)
* [Codacy](https://www.codacy.com/)
* [Code Climate](https://codeclimate.com/)
* [Code Factor](https://www.codefactor.io/)
* [Codety](https://www.codety.io/)（通过 [Codety Scanner](https://github.com/codetyio/codety-scanner)）
* [CircleCI](https://circleci.com)（通过 [ShellCheck Orb](https://circleci.com/orbs/registry/orb/circleci/shellcheck)）
* [Github](https://github.com/features/actions)（仅 Linux）
* [Trunk Code Quality](https://trunk.io/code-quality)（通用 linter；通过 [shellcheck 插件](https://github.com/trunk-io/plugins/blob/main/linters/shellcheck/plugin.yaml)，[可显式锁定 shellcheck 安装版本](https://github.com/trunk-io/plugins/blob/bcbb361dcdbe4619af51ea7db474d7fb87540d20/.trunk/trunk.yaml#L32)）
* [CodeRabbit](https://coderabbit.ai/)

包括 [GitLab](https://about.gitlab.com/) 在内的大多数其他服务，都允许你自己安装 ShellCheck：既可以通过系统包管理器（见[安装](#安装)），也可以下载并解压[预编译二进制包](#安装预编译二进制)。

无论如何，手动安装一个指定版本的 ShellCheck 都是个好习惯，可避免发布包含新警告的新版本时构建意外失败。

如需自定义过滤或报告格式，ShellCheck 支持输出简单 JSON、兼容 CheckStyle 的 XML、兼容 GCC 的警告以及人类可读文本（可带或不带 ANSI 颜色）。更多说明见 [Integration](https://github.com/koalaman/shellcheck/wiki/Integration) wiki 页面。

## 安装

在本地安装 ShellCheck 最简单的方式是使用包管理器。

在装有 Cabal 的系统上（安装到 `~/.cabal/bin`）：

    cabal update
    cabal install ShellCheck

在装有 Stack 的系统上（安装到 `~/.local/bin`）：

    stack update
    stack install ShellCheck

在基于 Debian 的发行版上：

    sudo apt install shellcheck

在基于 Arch Linux 的发行版上：

    pacman -S shellcheck

或者从 AUR 获取无依赖的 [shellcheck-bin](https://aur.archlinux.org/packages/shellcheck-bin/)。

在基于 Gentoo 的发行版上：

    emerge --ask shellcheck

在基于 EPEL 的发行版上：

    sudo yum -y install epel-release
    sudo yum install ShellCheck

在基于 Fedora 的发行版上：

    dnf install ShellCheck

在 FreeBSD 上：

    pkg install hs-ShellCheck

在 macOS（OS X）上使用 Homebrew：

    brew install shellcheck

或使用 MacPorts：

    sudo port install shellcheck

在 OpenBSD 上：

    pkg_add shellcheck

在 openSUSE 上：

    zypper in ShellCheck

或使用 OneClickInstall - <https://software.opensuse.org/package/ShellCheck>

在 Solus 上：

    eopkg install shellcheck

在 Windows 上（通过 [chocolatey](https://chocolatey.org/packages/shellcheck)）：

```cmd
C:\> choco install shellcheck
```

或 Windows（通过 [winget](https://github.com/microsoft/winget-pkgs)）：

```cmd
C:\> winget install --id koalaman.shellcheck
```

或 Windows（通过 [scoop](http://scoop.sh)）：

```cmd
C:\> scoop install shellcheck
```

从 [conda-forge](https://anaconda.org/conda-forge/shellcheck) 安装：

    conda install -c conda-forge shellcheck

从 Snap Store 安装：

    snap install --channel=edge shellcheck

从 Docker Hub 安装：

```sh
docker run --rm -v "$PWD:/mnt" koalaman/shellcheck:stable myscript
# Or :v0.4.7 for that version, or :latest for daily builds
```

如果你想基于一个更大的 Alpine Linux 镜像进行扩展，可以使用 `koalaman/shellcheck-alpine`。它的用法与常规 Alpine 镜像完全一致，只是预装了 shellcheck。

使用 [mise](https://mise.jdx.dev)：
```sh
mise use shellcheck
```

使用 [nix 包管理器](https://nixos.org/nix)：
```sh
nix-env -iA nixpkgs.shellcheck
```

使用 [Flox 包管理器](https://flox.dev/)
```sh
flox install shellcheck
```

或者，你也可以在此直接下载最新版本的预编译二进制文件：

* [Linux, x86_64](https://github.com/koalaman/shellcheck/releases/download/stable/shellcheck-stable.linux.x86_64.tar.xz)（静态链接）
* [Linux, armv6hf](https://github.com/koalaman/shellcheck/releases/download/stable/shellcheck-stable.linux.armv6hf.tar.xz)，即树莓派（静态链接）
* [Linux, aarch64](https://github.com/koalaman/shellcheck/releases/download/stable/shellcheck-stable.linux.aarch64.tar.xz)，即 ARM64（静态链接）
* [Linux, riscv64](https://github.com/koalaman/shellcheck/releases/download/stable/shellcheck-stable.linux.riscv64.tar.xz)（静态链接）
* [macOS, aarch64](https://github.com/koalaman/shellcheck/releases/download/stable/shellcheck-stable.darwin.aarch64.tar.xz)
* [macOS, x86_64](https://github.com/koalaman/shellcheck/releases/download/stable/shellcheck-stable.darwin.x86_64.tar.xz)
* [Windows, x86](https://github.com/koalaman/shellcheck/releases/download/stable/shellcheck-stable.zip)

或查看 [GitHub Releases](https://github.com/koalaman/shellcheck/releases) 获取其他版本
（包括用于每日 git 构建的 [latest](https://github.com/koalaman/shellcheck/releases/tag/latest) 元发布）。

> **译者核验注（2027-01-01）**：上述所有包管理器命令、7 个预编译二进制直链、Docker 镜像与 `mise use shellcheck` 均已逐条实测或经官方源核验有效；其中部分发行版仓库版本滞后于最新 v0.12.0（例如 Ubuntu 24.04 为 0.9.0、conda-forge 为 0.11.0），pre-commit 示例中的 `v0.11.0` 也仍可用但已有 `v0.12.0`。

发行版软件包已附带 `man` 手册页。如果你从源码构建，可以用以下命令安装：

```console
pandoc -s -f markdown-smart -t man shellcheck.1.md -o shellcheck.1
sudo mv shellcheck.1 /usr/share/man/man1
```

### pre-commit

要通过 [pre-commit](https://pre-commit.com/) 运行 ShellCheck，请将该 hook 添加到 `.pre-commit-config.yaml`：

```
repos:
-   repo: https://github.com/koalaman/shellcheck-precommit
    rev: v0.11.0
    hooks:
    -   id: shellcheck
#       args: ["--severity=warning"]  # Optionally only show errors and warnings
```

### Travis CI

Travis CI 现已默认集成 ShellCheck，无需手动安装。

如果你仍希望自行安装，以便自由升级或确保使用最新版本，请按以下步骤安装二进制版本。

### 安装预编译二进制

预编译二进制以 `tar.xz` 文件提供。解压前请确保已安装 `xz`。
在 Debian/Ubuntu/Mint 上可执行 `apt install xz-utils`。
在 Redhat/Fedora/CentOS 上可执行 `yum -y install xz`。

一个简单的安装脚本可以是这样：

```bash
scversion="stable" # or "v0.4.7", or "latest"
wget -qO- "https://github.com/koalaman/shellcheck/releases/download/${scversion?}/shellcheck-${scversion?}.linux.x86_64.tar.xz" | tar -xJv
cp "shellcheck-${scversion}/shellcheck" /usr/bin/
shellcheck --version
```

## 从源码编译

本节介绍如何从源码目录构建 ShellCheck。ShellCheck 使用 Haskell 编写，编译需要 2GB 内存。

### 安装 Cabal

ShellCheck 使用 Cabal 构建与打包。请通过系统包管理器（例如 `apt-get`、`brew`、`emerge`、`yum` 或 `zypper`）安装 `cabal-install` 包。

在 macOS（OS X）上，可用 brew 快速安装 Cabal，只需几分钟，而从源码编译则需要 30 分钟以上：

    $ brew install cabal-install

在 MacPorts 上，这个包名为 `hs-cabal-install`；原生 Windows 用户应从 <https://www.haskell.org/platform/> 安装最新版 Haskell Platform。

确认 `cabal` 已安装，并更新其依赖列表：

    $ cabal update

### 编译 ShellCheck

`git clone` 本仓库，并进入 ShellCheck 源码目录进行构建/安装：

    $ cabal install

这会编译 ShellCheck 并将其安装到 `~/.cabal/bin` 目录。

将该目录加入 `PATH`（对于 bash，可添加到 `~/.bashrc`）：

```sh
export PATH="$HOME/.cabal/bin:$PATH"
```

注销并重新登录后，确认 `PATH` 设置正确：

```sh
$ which shellcheck
~/.cabal/bin/shellcheck
```

在原生 Windows 上，`PATH` 通常已设置好，但系统可能仍使用旧版代码页。在 `cmd.exe`、`powershell.exe` 和 Powershell ISE 中，请务必使用 TrueType 字体而非 Raster 字体，并用 `chcp` 将活动代码页设为 UTF-8（65001）：

```cmd
chcp 65001
```

在 Powershell ISE 中，可能还需要额外更新输出编码：

```powershell
[Console]::OutputEncoding = [System.Text.Encoding]::UTF8
```

### 运行测试

运行单元测试套件：

    $ cabal test

## 错误代码示例集

那么 ShellCheck 具体会检查哪些问题呢？以下是一份并不完整的已检测问题清单。

### 引号

ShellCheck 可以识别多种类型的引号使用错误：

```sh
echo $1                           # 变量未加引号
find . -name *.ogg                # find/grep 模式未加引号
rm "~/my file.txt"                # 把波浪号展开括进了引号
v='--verbose="true"'; cmd $v      # 变量中含有字面引号
for f in "*.ogg"                  # 'for' 循环错误地加了引号
touch $@                          # $@ 未加引号
echo 'Don't forget to restart!'   # 单引号被撇号提前闭合
echo 'Don\'t try this at home'    # 试图在 '' 中转义 '
echo 'Path is $PATH'              # 单引号中的变量不会展开
trap "echo Took ${SECONDS}s" 0    # trap 过早展开
unset var[i]                      # 数组下标被当作通配符
```

### 条件判断

ShellCheck 可以识别多种错误的 test 语句：

```sh
[[ n != 0 ]]                      # 恒真的测试表达式
[[ -e *.mpg ]]                    # 对通配符做存在性检查
[[ $foo==0 ]]                     # 因缺少空格而恒为真
[[ -n "$foo " ]]                  # 因含字面量而恒为真
[[ $foo =~ "fo+" ]]               # =~ 右边加了引号的正则
[ foo =~ re ]                     # [ ] 不支持的运算符
[ $1 -eq "shellcheck" ]           # 对字符串做数值比较
[ $n && $m ]                      # 在 [ .. ] 中使用 &&
[ grep -q foo file ]              # 缺少 $(..) 的命令
[[ "$$file" == *.jpg ]]           # 永远无法成功的比较
(( 1 -lt 2 ))                     # 在 ((..)) 中使用 test 运算符
[ x ] & [ y ] | [ z ]             # 意外的后台执行与管道
```

### 常见误用命令

ShellCheck 可以识别命令被错误使用的情形：

```sh
grep '*foo*' file                 # 在正则上下文中使用通配符
find . -exec foo {} && bar {} \;  # 过早终止 find -exec
sudo echo 'Var=42' > /etc/profile # 重定向 sudo 的输出
time --format=%s sleep 10         # 把 time(1) 的参数传给 time 内建命令
while read h; do ssh "$h" uptime  # 命令耗尽 while 循环的 stdin
alias archive='mv $1 /backup'     # 在别名定义中使用参数
tr -cd '[a-zA-Z0-9]'              # 在 tr 范围两侧加 []
exec foo; bar                     # 误用 'exec'
find -name \*.bak -o -name \*~ -delete  # find 中隐式的优先级
# find . -exec foo > bar \;       # find 中的重定向
f() { whoami; }; sudo f           # 在外部调用内部函数
```

### 新手常见错误

ShellCheck 能识别许多常见的新手语法错误：

```sh
var = 42                          # 赋值时 = 两侧有空格
$foo=42                           # 赋值左侧带 $
for $var in *; do ...             # for 循环变量带 $
var$n="Hello"                     # 错误的间接赋值
echo ${var$n}                     # 错误的间接引用
var=(1, 2, 3)                     # 用逗号分隔数组元素
array=( [index] = value )         # 错误的下标初始化
echo $var[14]                     # 数组引用缺少 {}
echo "Argument 10 is $10"         # 位置参数引用错误
if $(myfunction); then ..; fi     # 把命令包在 $() 中作为条件
else if othercondition; then ..   # 使用 'else if'
f; f() { echo "hello world; }     # 在函数定义前调用
[ false ]                         # 把 'false' 当作真值
if ( -f file )                    # 用 (..) 代替 test
```

### 代码风格

ShellCheck 可以给出改善代码风格的建议：

```sh
[[ -z $(find /tmp | grep mpg) ]]  # 应改用 grep -q
a >> log; b >> log; c >> log      # 应使用重定向块
echo "The time is `date`"         # 应使用 $() 代替反引号
cd dir; process *; cd ..;         # 应使用子 shell
echo $[1+2]                       # 应使用标准 $((..)) 代替旧式 $[]
echo $(($RANDOM % 6))             # 在 $((..)) 中变量不要带 $
echo "$(date)"                    # 无意义地使用 echo
cat file | grep foo               # 无意义地使用 cat（可选检查）
```

### 数据与类型错误

ShellCheck 可以识别与数据和类型相关的问题：

```sh
args="$@"                         # 把数组赋值给字符串
files=(foo bar); echo "$files"    # 把数组当字符串引用
declare -A arr=(foo bar)          # 关联数组缺少下标
printf "%s\n" "Arguments: $@."    # 把字符串与数组拼接
[[ $# > 2 ]]                      # 用字符串比较数字
var=World; echo "Hello " var      # 未使用的小写变量
echo "Hello $name"                # 未赋值的小写变量
cmd | read bar; echo $bar         # 在子 shell 中赋值
cat foo | cp bar                  # 管道传给不读取 stdin 的命令
printf '%s: %s\n' foo             # printf 参数个数不匹配
eval "${array[@]}"                # eval 数组时丢失词边界
for i in "${x[@]}"; do ${x[$i]}   # 用数组值当下标
```

### 健壮性

ShellCheck 可以给出提升脚本健壮性的建议：

```sh
rm -rf "$STEAMROOT/"*            # 灾难性的 rm
touch ./-l; ls *                 # 通配符可能被当作选项
find . -exec sh -c 'a && b {}' \; # find -exec 中的 shell 注入
printf "Hello $name"             # printf 格式串中含变量
for f in $(ls *.txt); do         # 遍历 ls 的输出
export MYVAR=$(cmd)              # 掩盖退出码
case $version in 2.*) :;; 2.6.*) # 被前面分支遮蔽的 case 分支
```

### 可移植性

当使用了 shebang 所声明 Shell 不支持的特性时，ShellCheck 会给出警告。例如，若 shebang 设为 `#!/bin/sh`，ShellCheck 会给出类似 `checkbashisms` 的可移植性警告：

```sh
echo {1..$n}                     # ksh 可用，bash/dash/sh 不可用
echo {1..10}                     # ksh 和 bash 可用，dash/sh 不可用
echo -n 42                       # ksh、bash、dash 可用，sh 中未定义
expr match str regex             # `expr str : regex` 的不可移植别名
trap 'exit 42' sigint            # 不可移植的信号写法
cmd &> file                      # 不可移植的重定向运算符
read foo < /dev/tcp/host/22      # 不可移植的 /dev/tcp 用法
foo-bar() { ..; }                # 未定义/不支持的函数名
[ $UID = 0 ]                     # dash/sh 中未定义的变量
local var=value                  # sh 中未定义 local
time sleep 1 | sleep 5           # 'time' 的未定义用法
```

### 其他问题

ShellCheck 还能识别五花八门的其他问题：

```sh
PS1='\e[0;32m\$\e[0m '            # PS1 颜色未放进 \[..\]
PATH="$PATH:~/bin"                # $PATH 中字面的波浪号
rm “file”                         # Unicode 引号
echo "Hello world"                # 回车符 / DOS 行尾
echo hello \                      # \ 后面有多余空格
var=42 echo $var                  # 内联环境变量的展开
!# bin/bash -x -e                 # 常见的 shebang 错误
echo $((n/180*100))               # 不必要的精度损失
ls *[:digit:].txt                 # 错误的字符类通配符
sed 's/foo/bar/' file > file      # 重定向到输入文件本身
var2=$var2                        # 变量赋值给自身
[ x$var = xval ]                  # 过时的 x-前缀比较
ls() { ls -l "$@"; }              # 无限递归的包装函数
alias ls='ls -l'; ls foo          # 别名尚未生效就被使用
for x; do for x; do               # 嵌套循环复用同一变量名
set -o pipefail; cmd | grep -q x  # pipefail 干扰 grep -q
while getopts "a" f; do case $f in "b") # 未处理的 getopts 选项
```

## 用户评价

> 一开始你会觉得「shellcheck 太棒了」，接着就会想「我们怎么还在用 bash」

Alexander Tarasikov，
[via Twitter](https://twitter.com/astarasikov/status/568825996532707330)

## 忽略问题

可以通过环境变量、命令行参数，或在文件中逐条/全局地忽略问题：

<https://github.com/koalaman/shellcheck/wiki/Ignore>

## 报告缺陷

任何缺陷或功能建议请通过 GitHub issue 跟踪器提交：

<https://github.com/koalaman/shellcheck/issues>

## 参与贡献

欢迎通过 GitHub Pull Request 提交代码或文档补丁！请查阅 ShellCheck Wiki 上的
[DevGuide](https://github.com/koalaman/shellcheck/wiki/DevGuide)。

贡献内容必须以 GNU GPLv3 许可发布，贡献者保留其著作权。

## 版权

ShellCheck 采用 GNU General Public License v3 许可，许可副本见 [LICENSE](LICENSE) 文件。

Copyright 2012-2019, [Vidar 'koala_man' Holen](https://github.com/koalaman/) 及贡献者。

祝 ShellChecking 愉快！

## 其他资源

* Wiki 提供每条警告的[详细说明](https://github.com/koalaman/shellcheck/wiki/Checks)，例如 [SC2221](https://github.com/koalaman/shellcheck/wiki/SC2221)。
* ShellCheck 不强制任何格式化或缩进风格，因此也推荐看看 [shfmt](https://github.com/mvdan/sh)！
