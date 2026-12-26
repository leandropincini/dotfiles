# Mac OSX Setup

## Computer's name
```bash
sudo scutil --set ComputerName "tinydancer" &&
sudo scutil --set HostName "tinydancer" &&
sudo scutil --set LocalHostName "tinydancer" &&
sudo defaults write /Library/Preferences/SystemConfiguration/com.apple.smb.server NetBIOSName -string "tinydancer"
```

Add the following in the /etc/hosts file:
```bash
127.0.0.1	localhost	tinydancer
255.255.255.255	broadcasthost
::1             localhost
fe80::1%lo0	localhost
```
## Configuration Setup
Run this script and restart the computer, you can see each command in detail below:

```bash
defaults write com.apple.driver.AppleBluetoothMultitouch.trackpad Clicking -bool true
defaults write NSGlobalDomain com.apple.mouse.tapBehavior -int 1
defaults write com.apple.driver.AppleBluetoothMultitouch.trackpad TrackpadThreeFingerDrag -bool true
defaults write com.apple.AppleMultitouchTrackpad TrackpadThreeFingerDrag -bool true
defaults write com.apple.finder AppleShowAllExtensions -bool true
defaults write com.apple.finder ShowStatusBar -bool true
defaults write com.apple.finder ShowPathBar -bool true
defaults write com.apple.finder FXDefaultSearchScope -string "SCcf"
chflags nohidden ~/Library
defaults write com.apple.TimeMachine DoNotOfferNewDisksForBackup -bool true
defaults write com.apple.screensaver askForPassword -int 1
defaults write com.apple.screensaver askForPasswordDelay -int 0
defaults write -g AppleFontSmoothing -int 0
defaults write com.apple.desktopservices DSDontWriteNetworkStores -bool true
defaults write com.apple.desktopservices DSDontWriteUSBStores -bool true
defaults write com.apple.terminal StringEncodings -array 4
defaults write com.apple.screencapture location ~/Pictures
defaults write NSGlobalDomain NSAutomaticSpellingCorrectionEnabled -bool true
```

## Trackpad

### Enable tap to click
```bash
defaults write com.apple.driver.AppleBluetoothMultitouch.trackpad Clicking -bool true
defaults write NSGlobalDomain com.apple.mouse.tapBehavior -int 1
```

### Enable three finger drag
```bash
defaults write com.apple.driver.AppleBluetoothMultitouch.trackpad TrackpadThreeFingerDrag -bool true
defaults write com.apple.AppleMultitouchTrackpad TrackpadThreeFingerDrag -bool true
```

## Finder

### Setting finder to show all filename extensions
```bash
defaults write com.apple.finder AppleShowAllExtensions -bool true
```

### Setting finder to show status bar
```bash
defaults write com.apple.finder ShowStatusBar -bool true
```

### Seeting finder to show path bar
```bash
defaults write com.apple.finder ShowPathBar -bool true
```

### Setting finder to search the current folder by default
```bash
defaults write com.apple.finder FXDefaultSearchScope -string "SCcf"
```

### Show Library folder
```bash
chflags nohidden ~/Library
```

## Time Machine

### No more Time Machine prompting to use new HDs as backup volumes
```bash
defaults write com.apple.TimeMachine DoNotOfferNewDisksForBackup -bool true
```

### Require password immediataly after sleep or screen saver begins
```bash
defaults write com.apple.screensaver askForPassword -int 1
defaults write com.apple.screensaver askForPasswordDelay -int 0
```

## Display

### Better font display for external monitors
```bash
defaults write -g AppleFontSmoothing -int 0
```

## Utils

### Do not create .DS_Store files on network volumes
```bash
defaults write com.apple.desktopservices DSDontWriteNetworkStores -bool true
```

### Do not create .DS_Store files on usb volumes
```bash
defaults write com.apple.desktopservices DSDontWriteUSBStores -bool true
```

### Using only UTF-8 on Terminal.app
```bash
defaults write com.apple.terminal StringEncodings -array 4
```

### Save screen shots at ~/Pictures
```bash
defaults write com.apple.screencapture location ~/Pictures
```

### Enable Auto Correct
```bash
defaults write NSGlobalDomain NSAutomaticSpellingCorrectionEnabled -bool true
```

## Homebrew

Install [Homebrew](https://brew.sh/):
```bash
/bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)" &&
eval "$(/opt/homebrew/bin/brew shellenv)" >> ~/.zprofile
```

### Update
```bash
brew update && brew upgrade
```

## Programs
```bash
brew install \
  gnucash \
  obs \
  rcm \
  visual-studio-code \
  keepingyouawake \
  git \
  gh \
  ripgrep \
  bat \
  fzf \
  # font-fira-code-nerd-font \
  # font-iosevka-term-nerd-font \
  font-jetbrains-mono \
  font-jetbrains-mono-nerd-font \
  # alacritty \
  ghostty \
  starship
```

### Emacs
```bash
brew tap d12frosted/emacs-plus &&
brew install aspell d12frosted/emacs-plus/emacs-plus@30
```

### Github setup
#### ssh key
Create a new ssh-key
```bash
ssh-keygen -t ed25519 -C "leandropincini@gmail.com"
```

Enable your ssh-agent
```bash
eval "$(ssh-agent -s)"
```

Setup your `~/.ssh/config`
```
Host github.com
  AddKeysToAgent yes
  UseKeychain yes
  IdentityFile ~/.ssh/id_ed25519
```

Register your ssh key into apple-key-chain
```bash
ssh-add --apple-use-keychain ~/.ssh/id_ed25519
```

Paste the result into github session
```bash
cat ~/.ssh/id_ed25519.pub | pbcopy
```

#### gpg key - execute it after the [Dotfiles](#dotfiles) session.

Optionally, install a graphical prompt with save in keychain option
```bash
brew install pinentry-mac &&
echo "pinentry-program $(which pinentry-mac)" >> ~/.gnupg/gpg-agent.conf &&
killall gpg-agent
```

Generate the GPG Key

```bash
brew install gnupg &&
gpg --full-generate-key
```

Export the pub key and use it (change it to your id)
```bash
gpg --list-secret-keys --keyid-format=long &&
gpg --armor --export 3AA5C34371567BD2 &&
git config --global user.signingkey 3AA5C34371567BD2 &&
git config --global commit.gpgsign true &&
if [ -r ~/.zshrc ]; then echo -e '\nexport GPG_TTY=$(tty)' >> ~/.zshrc; \
  else echo -e '\nexport GPG_TTY=$(tty)' >> ~/.zprofile; fi
```

## Dotfiles
```bash
cd ~ &&
mkdir ~/.cache/zsh &&
git clone git@github.com:leandropincini/dotfiles.git .dotfiles --depth=1 &&
cd .dotfiles &&
./install-macos.sh &&
mkdir ~/projects &&
ln -s ~/.dotfiles ~/projects/dotfiles
```

## mise

Install [mise](https://mise.jdx.dev/) with brew:
```bash
brew install mise
```

### Java

Install java using mise:
```bash
mise use -g java@temurin-27.0.1+0
```

Install the LTS JDK too. Emacs runs the Java language server (jdtls) on it, and lists 17, 25 and 27 as project runtimes when they are installed:
```bash
mise install java@temurin-25 java@temurin-17
```

### Kotlin

Install the JetBrains Kotlin language server (about 1.2 GB). It ships under a JetBrains EULA, which the Homebrew launcher accepts for you; read it with `kotlin-lsp --show-eula`:
```bash
brew install JetBrains/utils/kotlin-lsp
```

### Emacs: tree-sitter grammars and Java server

Run once, after the [Dotfiles](#dotfiles) and the Java steps, and after Emacs has started once so its packages are installed. `init.el` already holds the grammar sources; this builds them all into `~/.emacs.d/tree-sitter/` (needs `git` and a C compiler). Keep `(package-activate-all)` before loading `init.el`: batch mode skips package activation, and without it the run installs broken copies of any missing package.
```bash
emacs --batch --eval '(package-activate-all)' -l ~/.emacs.d/init.el --eval '(mapc (function treesit-install-language-grammar) (mapcar (function car) treesit-language-source-alist))'
```
Then, inside Emacs:
```
M-x lsp-install-server RET jdtls RET
```
Restart Emacs afterwards: `init.el` switches Go, Python, YAML, JSON, Dockerfile and Java files to their tree-sitter modes only when the grammar is present.

### Go lang
```bash
mise use -g go@1.27.4 &&
brew install protobuf grpcurl grpcui &&
cd ~ &&
go-setup-dev-env
# libs
# go install github.com/swaggo/swag/cmd/swag@latest &&
# go install github.com/google/wire/cmd/wire@latest &&
```

Open your vscode and type Cmd + Shift + P
```bash
>go install/update tools
```

Select and install everything.

### Node
Needed by the caveman/ponytail Claude Code hooks:
```bash
mise use -g node@lts
```

### Setup ~/.zshrc
```bash
# mise
eval "$(mise activate zsh)"
```

## Claude Code

### Install
```bash
curl -fsSL https://claude.ai/install.sh | bash
# ~/.local/bin must be on PATH (already in zshrc)
```

### Token savers
```bash
brew install rtk hypabolic/tap/hypa &&
hypa init --global --agent claude --dry-run &&
hypa doctor
# RTK handles Bash, hypa handles Read: see docs/rtk-hypa.md. Don't run `rtk init`.
# settings.json/CLAUDE.md from the dotfiles already hold both hooks and the hypa block;
# run `hypa init` without --dry-run only if the dry run shows the hook (settings.json)
# missing. It always reports the CLAUDE.md block as "✓", and a real run duplicates
# its <!-- hypa --> markers in the tracked CLAUDE.md (fix by hand, check git diff).
```
RTK reads its config from `~/Library`, which rcm can't link, so create it by hand:
```bash
mkdir -p ~/Library/Application\ Support/rtk &&
cat > ~/Library/Application\ Support/rtk/config.toml <<'EOF'
[hooks]
# RTK loses failure details or the exit code on these. See ~/.dotfiles/docs/rtk-hypa.md
exclude_commands = ["golangci-lint", "eslint", "npm run lint", "gradle", "gradlew"]
EOF
```

### Plugins
Re-adding a marketplace that the tracked `settings.json` already declares is safe: it prints
`already on disk` and exits 0.
```bash
claude plugin marketplace add JuliusBrussee/caveman &&
claude plugin marketplace add DietrichGebert/ponytail &&
claude plugin marketplace add mattpocock/skills &&
claude plugin marketplace add google/elephant-goldfish-model &&
claude plugin install caveman@caveman &&
claude plugin install ponytail@ponytail &&
claude plugin install mattpocock-skills@mattpocock &&
claude plugin install egm@egm
```

### Config
`~/.claude/settings.json`, `~/.claude/CLAUDE.md`, `~/.claude/statusline.sh`, `~/.claude/update-skills.sh`
and `~/.hypa/config.json` come from `tag-global/` and are linked by `./install-macos.sh` (see the [Dotfiles](#dotfiles) section).
To track a new file: `mkrc -t global <file>`.

### Statusline (caveman + ponytail badges)
Nothing to do. The tracked `settings.json` runs `bash ~/.claude/statusline.sh` (also tracked),
which runs both badge scripts from the plugin cache. Restart `claude` once after installing
the plugins to see `[CAVEMAN] [PONYTAIL]`.

### Update plugins and skills
```bash
bua && claude-update-skills
```
`claude-update-skills` is an alias for `~/.claude/update-skills.sh`. It updates the user-scope plugins
and the `hypa`, `hypa-runtime` and `herdr` skills. Run `bua` first: those skills come from the
brew-installed binaries. Restart `claude` afterwards.

### Verify
```bash
claude --version && hypa doctor && claude plugin list
```
