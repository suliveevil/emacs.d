# AGENTS.md

给在本仓库（`~/.emacs.d`）里工作的 AI agent 的操作约束。这里只写「不做就会出错」的事；具体配置内容以 `readme.org`、`package.org` 为准。

## 仓库结构与唯一真相

| 文件 | 角色 |
| --- | --- |
| `readme.org`（6839 行） | **源文件**：early-init / init 的全部配置 |
| `package.org`（5390 行） | **源文件**：第三方包声明与配置 |
| `early-init.el`、`init.el` | `readme.org` 的 tangle 产物 |
| `site-lisp/my-package.el` | `package.org` 的 tangle 产物 |
| `.qoder/`、`.workbuddy/` | agent 工具自己的目录，保留在磁盘，永不入库 |

改配置 = 改 `readme.org` 或 `package.org`，保存即由 `org-auto-tangle` 织出。**不要手改三个 `.el` 产物**：下次保存 Org 会被覆盖，diff 里也会混进派生内容。

tangle 目标写在文件头，不要随手改：

- `readme.org` 全局是 `:header-args:emacs-lisp :tangle no`，只有「Emacs early-init」「Emacs init」两个 subtree 覆盖目标文件；
- `package.org` 的 header 直接织到 `site-lisp/my-package.el`。

## 代码块生效约定（最容易踩的坑）

- 写在两个 subtree 之外的块**不会生效**，但外观和正式配置一模一样。查真实清单用 `M-x my/tangle-manifest`（给出源文件、Org 行号、目标文件）。
- 不生效的块按性质打 tag：`:DRAFT:`（实验/待启用）、`:NOTE:`（教学/摘录）、`:DEAD:`（弃用待删），`C-c a m` 可一次列全。
- 新增块默认不生效。要生效就放进正确 subtree，或显式写 `:tangle (concat user-emacs-directory "init.el")`。
- `early-init.el` 的加载契约：在包系统初始化之前求值，**不要 `require` 任何 elpa 包**；跨节共享的变量用 `defvar`，不要在 init 节重复 `setq` 覆盖。
- 标题带 `:CUSTOM_ID:` 才有稳定回链；重名标题一律补，否则 `:comments link` 会跳到错的节。

## 包与子模块

- 现状：`elpa/` 下 129 个包目录（82 个 `use-package` 显式声明），`lib/` 下 21 个 submodule（其中 4 个是自己的 fork）。
- `:ensure nil` 只表示「不用 package.el 装」，**不会**把目录加进 `load-path`。`lib/` 由 `early-init.el` 里的 `add-subdirs-to-load-path` 统一加入，不要再给每个 `use-package` 撒 `:load-path`。
- submodule 只用于三类：需要打补丁的 fork、上游活跃且要跟进的（lsp-bridge）、纯数据超大（pyim 词典）。稳定小包留在 elpa，不要为了「统一」把全部包 submodule 化。
- 改 fork 的顺序：先进 `lib/<pkg>` 提交并推送，再回主仓库 `git add lib/<pkg>` 记指针。子模块里未推送的提交，会让另一台机器拿到指针却拉不到代码。
- 升级子模块：`git submodule update --remote --merge`，随后立刻在主仓库提交指针。`.gitmodules` 没有 `branch` 字段，`--remote` 跟的是各仓库默认分支。
- 已知状态：`lib/keyfreq` 处于 `+`（checkout 的 `4a8b34c` 与主仓库记录的指针不一致）。提交前先跑 `git submodule status`，确认是有意前进还是意外漂移。

## 路径只写一次

`my/notes-directory`（`readme.org:5507`）是笔记根目录的**唯一入口**，其余全部派生：

```elisp
org-directory          = my/notes-directory
org-roam-directory     = my/notes-directory
org-roam-db-location   = (expand-file-name "org-roam.db" org-roam-directory)
org-default-notes-file = (expand-file-name "notes/inbox.org" my/notes-directory)
```

不要再写 `~/org-roam`、`~/MyNotes` 这类字面量，也不要靠 `.dir-locals.el` 的 `eval` 兜底——`~/.emacs.d/.dir-locals.el` 正因这个原因被删除。

## 仓库卫生

`.gitignore` 是 37 条规则、6 段（macOS 系统文件 / Emacs 运行期产物 / 包管理器可重建 / 本地状态 / 内置功能占位 / 备份与临时），另有两段说明性例外：`assets/keyfreq-days/*.log` 用 `!` 白名单入库，`.qoder/repowiki` 是生成物。两条经验：

- `.gitignore` 对**已跟踪**文件无效。加规则后必须 `git rm --cached`，并验证：`git ls-files -i -c --exclude-standard` 应为空。判规则本身用 `git check-ignore --no-index -v <path>`——不带 `--no-index` 时没输出，说明是「文件已跟踪」而不是「规则写错」。
- 不要提交大二进制：`ds-pinyin/dict.db3`（108 MB）、`tree-sitter/*.dylib`（57 MB）、`elpa/`、`eln-cache/`、`var/` 都在忽略清单里。

## 验证怎么做

不实跑就别说「改好了」。默认手段：

```sh
emacs -Q --batch -l init.el                      # 加载探针，打印真实变量值
emacs -Q --batch -f batch-byte-compile <file>    # 必须零告警
```

- 判断某个变量在特定场景下的真实取值，用 batch 打印，不要从配置推。
- 改 `lib/keyfreq` 额外跑 `./verify/run-checks.sh`（六套 ERT + Python 模型校验），TLC 需 `TLA_JAR`；状态机、不变量与反例见 `lib/keyfreq/docs/state-machines.md`、`lib/keyfreq/verify/README.md`。
- 性能主张必须有 A/B 实测数字，并先算下限：一次 `gethash` 约 51 ns，一次 `pre-command-hook` 调度就是百纳秒级，「提速 100 倍」这类目标先验证可行性再动手。

## 工作方式

- 破坏性操作（删文件、`git rm`、重写历史、强制推送）先备份并说清代价；`--cached` 是默认选项，它只动索引不动磁盘。
- 汇报时区分 confirmed / unknown：读到的、跑出来的、推断的要分开写。
- 用户的字面要求做不到时（算术上不可能、会丢数据），先说明并给替代方案，不要硬做。
- 不擅自 `git commit` / `git push`。提交信息：主仓库用 `type(scope): 中文描述`（如 `chore(git): 整理 .gitignore…`）；`lib/keyfreq` 用英文祈使句，正文分 `keyfreq.el:` / `Tests:` 两段。

## 环境

- Emacs 32.0.50（aarch64-apple-darwin，NS build），位于 `/Applications/Emacs.app`。
- 安装命令：`brew install emacs-plus@32 --with-debug --with-xwidgets --with-mailutils`。Emacs 30+ 已移除 ImageMagick 支持，不要加 `--with-imagemagick`。
- macOS 大小写不敏感，`readme.org` 与 `README.org` 是同一个文件，只改一处。
