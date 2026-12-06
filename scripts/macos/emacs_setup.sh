#!/usr/bin/env bash
#
# 把 scripts/macos/patches/emacs-32/*.patch 注入 homebrew-emacs-plus 的
# emacs-plus@32 formula，然后重编译并安装到 /Applications/Emacs.app。
#
# 用法：
#   ./scripts/macos/emacs_setup.sh
#   HOMEBREW_EMACS_PLUS_32_REVISION=<sha> ./scripts/macos/emacs_setup.sh
#
# 说明：
#   - formula 里的 Emacs 默认跟 emacs master，master 每天都在动，补丁不一定还能
#     干净地打上（brew 会直接报 patch 失败）。补丁是对着 476db856b2cce49af7f
#     f00bac99dc08dc3aa80b8 验证过的，打不上时就用上面的环境变量把 revision 钉住。
#   - 脚本会先 `git checkout` formula 再 `git pull`，所以重复执行是安全的；
#     它只改 formula 和 patches 目录，不动你的其他配置。
#   - 这里是破坏性的一步：brew 会先卸载再重装 emacs-plus@32。
#
set -euo pipefail

EMACS_VERSION=32
TAP="/opt/homebrew/Library/Taps/d12frosted/homebrew-emacs-plus"
FORMULA="$TAP/Formula/emacs-plus@$EMACS_VERSION.rb"
PATCH_DIR="$HOME/.emacs.d/scripts/macos/patches/emacs-$EMACS_VERSION"
TARGET_PATCH_DIR="$TAP/patches/emacs-$EMACS_VERSION"
INSERTION_POINT="round-undecorated-frame"

die() { echo "error: $*" >&2; exit 1; }

[ -f "$FORMULA" ] || die "找不到 $FORMULA，先 brew tap d12frosted/emacs-plus"
[ -d "$PATCH_DIR" ] || die "找不到补丁目录 $PATCH_DIR"

# 1. 复位并更新 tap
git -C "$TAP" checkout -- "Formula/emacs-plus@$EMACS_VERSION.rb"
git -C "$TAP" pull --ff-only

# 2. 注入补丁
inject_patches() {
  local inserted=false
  local name sha

  # 2a. 已经以 user_patch 形式存在、但补丁文件已被删掉的，清理掉
  while read -r line; do
    if [[ $line =~ local_patch\ \"([^\"]+)\".*#\ user_patch ]]; then
      name=${BASH_REMATCH[1]}
      if [ ! -f "$PATCH_DIR/$name.patch" ]; then
        sed -i '' "/local_patch \"$name\".*# user_patch/d" "$FORMULA"
        rm -f "$TARGET_PATCH_DIR/$name.patch"
        echo "removed stale patch: $name"
      fi
    fi
  done < <(grep "local_patch" "$FORMULA" || true)

  # 2b. 逐个补丁登记 / 更新 sha
  for patch in "$PATCH_DIR"/*.patch; do
    [ -f "$patch" ] || continue
    name=$(basename "$patch" .patch)
    sha=$(shasum -a 256 "$patch" | awk '{print $1}')

    if grep -q "local_patch \"$name\"" "$FORMULA"; then
      if grep -q "local_patch \"$name\".*# user_patch" "$FORMULA"; then
        # 自己加的补丁：更新 sha
        sed -i '' "s|local_patch \"$name\", sha: \"[^\"]*\".*# user_patch|local_patch \"$name\", sha: \"$sha\" # user_patch|" "$FORMULA"
        ln -sf "$patch" "$TARGET_PATCH_DIR/${name}.patch"
        echo "updated sha: $name"
      else
        # emacs-plus 上游已自带同名补丁（system-appearance /
        # round-undecorated-frame 就是这种）。不动它，避免用旧副本盖掉上游维护的版本。
        echo "skipped (upstream already ships it): $name"
      fi
    else
      sed -i '' "/$INSERTION_POINT/a\\
  local_patch \"$name\", sha: \"$sha\" # user_patch
" "$FORMULA"
      ln -sf "$patch" "$TARGET_PATCH_DIR/${name}.patch"
      inserted=true
      echo "added patch: $name"
    fi
  done

  $inserted && echo "new patches injected" || echo "patches already up to date"
}

inject_patches

# 3. 重编译安装（沿用本机既有的编译选项）
if brew list --versions "emacs-plus@$EMACS_VERSION" > /dev/null 2>&1; then
  echo "uninstalling emacs-plus@$EMACS_VERSION ..."
  brew uninstall "emacs-plus@$EMACS_VERSION"
fi

if [ -n "${HOMEBREW_EMACS_PLUS_32_REVISION:-}" ]; then
  HOMEBREW_EMACS_PLUS_32_REVISION="$HOMEBREW_EMACS_PLUS_32_REVISION" \
    brew install "emacs-plus@$EMACS_VERSION" --with-debug --with-xwidgets --with-mailutils
else
  brew install "emacs-plus@$EMACS_VERSION" --with-debug --with-xwidgets --with-mailutils
fi

# 4. 安装 .app 到 /Applications
ditto "/opt/homebrew/opt/emacs-plus@$EMACS_VERSION/Emacs.app" "/Applications/Emacs.app"
echo "done: /Applications/Emacs.app 已更新（新参数需重启 Emacs 才生效）"
