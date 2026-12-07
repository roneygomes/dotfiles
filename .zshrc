# Enable Powerlevel10k instant prompt. Should stay close to the top of ~/.zshrc.
# Initialization code that may require console input (password prompts, [y/n]
# confirmations, etc.) must go above this block; everything else may go below.
if [[ -r "${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-${(%):-%n}.zsh" ]]; then
  source "${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-${(%):-%n}.zsh"
fi

#!/bin/zsh

# ==============================================================================
# OH-MY-ZSH
# ==============================================================================

ZSH=$HOME/.oh-my-zsh

# Lazy-load nvm/node/npm/npx/yarn/etc. on first use instead of at shell start
# (saves ~0.6s of startup time). See the oh-my-zsh `nvm` plugin for details.
zstyle ':omz:plugins:nvm' lazy yes

source "$ZSH"/oh-my-zsh.sh

# ==============================================================================
# SHELL OPTIONS
# ==============================================================================

unsetopt prompt_subst
setopt prompt_subst

autoload -U colors
colors

# ==============================================================================
# PATH & ENVIRONMENT
# ==============================================================================

### MANAGED BY RANCHER DESKTOP START (DO NOT EDIT)
export PATH="/Users/roney.gomes/.rd/bin:$PATH"

# ==============================================================================
# EXTERNAL SOURCES
# ==============================================================================

# 1Password plugins
if [[ -f "$HOME"/.config/op/plugins.sh ]]; then
	source "$HOME"/.config/op/plugins.sh
fi

# Google Cloud SDK
if [ -f '/opt/homebrew/share/google-cloud-sdk/path.zsh.inc' ]; then
	. '/opt/homebrew/share/google-cloud-sdk/path.zsh.inc'
fi

if [ -f '/opt/homebrew/share/google-cloud-sdk/completion.zsh.inc' ]; then
	. '/opt/homebrew/share/google-cloud-sdk/completion.zsh.inc'
fi

# ==============================================================================
# COMPLETIONS
# ==============================================================================

# Append completions to fpath
fpath=(${ASDF_DATA_DIR:-$HOME/.asdf}/completions $fpath)

# Initialise completions with ZSH's compinit
autoload -Uz compinit && compinit

# ==============================================================================
# KEY BINDINGS
# ==============================================================================


# ==============================================================================
# ALIASES
# ==============================================================================

# Local IP address
# alias ip="ifconfig | sed -En 's/127.0.0.1//;s/.*inet (addr:)?(([0-9]*\.){3}[0-9]*).*/\2/p'"

# Brew bundle install (profile by host: personal on bluestar, work elsewhere)
if [[ "$HOST" == "bluestar" ]]; then
  BREWFILE="$HOME/.config/Brewfile.personal"
else
  BREWFILE="$HOME/.config/Brewfile.work"
fi

alias bbi="brew update && \
    brew bundle install --force-cleanup --file=$BREWFILE && \
    brew upgrade --yes"

# Milliseconds since epoch
alias epoch="python3 -c 'import time; print(int(time.time() * 1000))'"

alias prettier="npx prettier"

# Edit Brewfile
alias brewfile="vim $BREWFILE"

# cco with additional directory access
alias cco="cco --add-dir ~/.config/gcloud:rw --add-dir ~/.config/docker:rw"

# personal assistant
alias zima="claude --channels plugin:telegram@claude-plugins-official"

# ==============================================================================
# UTILITY FUNCTIONS
# ==============================================================================

# Desktop notification (macOS)
notify() {
	osascript -e "display notification \"$1\" with title \"$2\""
}

# Generate UUID and copy to clipboard
uuid() {
	uuid_string=$(uuidgen | awk '{print tolower($0)}')
	printf "%s" "$uuid_string" | pbcopy
	echo "$uuid_string"
}

# Run command in the background in a tmux session.
# Usage: run_bg session_name "command"
tmux_bg() {
    tmux new-session -d -s "$1" "$2"
    echo "Task '$2' is running in tmux session: $1."
}

# Quote lines from file or stdin, adding commas (except last line)
quote_lines() {
	local quote_char="'"
	local input_source

	# Parse arguments
	while [[ $# -gt 0 ]]; do
		case $1 in
			-d|--double)
				quote_char='"'
				shift
				;;
			-s|--single)
				quote_char="'"
				shift
				;;
			-*)
				echo "Usage: quote_lines [-d|--double|-s|--single] [file]" >&2
				return 1
				;;
			*)
				input_source="$1"
				shift
				;;
		esac
	done

	# Read from file or stdin
	local lines=()

	if [[ -n "$input_source" ]]; then
		if [[ ! -f "$input_source" ]]; then
			echo "Error: File '$input_source' not found" >&2
			return 1
		fi

		while IFS= read -r line || [[ -n "$line" ]]; do
			lines+=("${line%$'\r'}")
		done < "$input_source"
	else
		while IFS= read -r line || [[ -n "$line" ]]; do
			lines+=("${line%$'\r'}")
		done
	fi

	# Quote lines and add commas
	local count=${#lines[@]}

	for ((i=1; i<=count; i++)); do
		if [[ $i -lt $count ]]; then
			echo "${quote_char}${lines[$i]}${quote_char},"
		else
			echo "${quote_char}${lines[$i]}${quote_char}"
		fi
	done
}

# Append a timestamped entry to today's markdown daily note in iCloud Drive
quicknote() {
  if [ -z "$1" ]; then
    echo "Usage: quicknote <your note text>"
    return 1
  fi

  local NOTES_DIR="$HOME/Library/Mobile Documents/com~apple~CloudDocs/Notes"
  local CURRENT_DATE=$(date +"%Y-%m-%d")
  local CURRENT_TIME=$(date +"%H:%M")
  local NOTE_FILE="$NOTES_DIR/$CURRENT_DATE.md"

  mkdir -p "$NOTES_DIR"

  if [ ! -f "$NOTE_FILE" ]; then
    echo "# $CURRENT_DATE" > "$NOTE_FILE"
  fi

  echo "- **$CURRENT_TIME** $*" >> "$NOTE_FILE"
}

# Open today's daily note in Vim
dailynote() {
  local NOTES_DIR="$HOME/Library/Mobile Documents/com~apple~CloudDocs/Notes"
  local NOTE_FILE="$NOTES_DIR/$(date +"%Y-%m-%d").md"
  mkdir -p "$NOTES_DIR"
  vim "$NOTE_FILE"
}

# Browse notes with fzf and open selection in Vim
notelist() {
  local NOTES_DIR="$HOME/Library/Mobile Documents/com~apple~CloudDocs/Notes"
  local file=$(ls -1t "$NOTES_DIR"/*.md 2>/dev/null | xargs -I{} basename {} | fzf --height 80% --reverse --prompt='Select note: ' --preview "cat '$NOTES_DIR/{}'")

  [ -n "$file" ] && vim "$NOTES_DIR/$file"
}

# Search notes content with fzf and open selection in Vim
notesearch() {
  local NOTES_DIR="$HOME/Library/Mobile Documents/com~apple~CloudDocs/Notes"
  local result=$(rg --line-number --no-heading . "$NOTES_DIR" 2>/dev/null | sed "s|$NOTES_DIR/||" | fzf --height 40% --reverse --prompt='Search notes: ')
  if [ -n "$result" ]; then
    local file=$(echo "$result" | cut -d: -f1)
    local line=$(echo "$result" | cut -d: -f2)
    vim "+$line" "$NOTES_DIR/$file"
  fi
}

# ==============================================================================
# CLAUDE CODE PROFILES
# ==============================================================================

# Switch Claude Code profile for the current shell
# Usage: claude-use <profile>   (e.g., claude-use personal)
claude-use() {
  if [[ $# -ne 1 ]]; then
    echo "Usage: claude-use <profile>"
    echo "Available profiles:"
    ls -1 "$HOME/.claude-profiles/" 2>/dev/null || echo "  (none — run claude-profile-setup <name> first)"
    return 1
  fi

  local profile_dir="$HOME/.claude-profiles/$1"
  if [[ ! -d "$profile_dir" ]]; then
    echo "Profile '$1' not found. Run: claude-profile-setup $1"
    return 1
  fi

  export CLAUDE_CONFIG_DIR="$profile_dir"
  echo "Claude profile: $1"
}

# Run cco with a specific profile (one-shot, doesn't change shell)
# Falls back to bare claude for initial login when no credentials exist yet.
# Usage: claude-as <profile> [cco/claude args...]
claude-as() {
  if [[ $# -lt 1 ]]; then
    echo "Usage: claude-as <profile> [args...]"
    return 1
  fi

  local profile="$1"
  shift
  local profile_dir="$HOME/.claude-profiles/$profile"

  if [[ ! -d "$profile_dir" ]]; then
    echo "Profile '$profile' not found. Run: claude-profile-setup $profile"
    return 1
  fi

  # Check if credentials exist (file or keychain) — if not, use bare claude
  # so the user can /login without cco's preflight blocking it.
  local has_creds=false
  if [[ -f "$profile_dir/.credentials.json" ]]; then
    has_creds=true
  elif command -v security &>/dev/null; then
    # Check macOS Keychain — Claude Code hashes custom config dirs into the
    # service name: "Claude Code-credentials-<sha256prefix8>"
    local hash
    hash=$(printf '%s' "$profile_dir" | shasum -a 256 | cut -c1-8)
    if security find-generic-password -s "Claude Code-credentials-$hash" -w &>/dev/null 2>&1; then
      has_creds=true
    fi
  fi

  if [[ "$has_creds" == false ]]; then
    echo "No credentials for profile '$profile' — launching bare claude for login."
    echo "Run /login, then exit. After that, claude-as $profile will use cco."
    CLAUDE_CONFIG_DIR="$profile_dir" command claude "$@"
  else
    CLAUDE_CONFIG_DIR="$profile_dir" cco "$@"
  fi
}

# Show current Claude profile
claude-profile() {
  if [[ -n "${CLAUDE_CONFIG_DIR:-}" ]]; then
    echo "Profile: $(basename "$CLAUDE_CONFIG_DIR")"
    echo "Config:  $CLAUDE_CONFIG_DIR"
  else
    echo "Using default config (~/.claude)"
  fi
}

# Fuzzy-pick a gcloud configuration
gcp-switch() {
  local config
  config="$(gcloud config configurations list --format='value(name)' | fzf --height 40% --reverse --prompt='GCP config: ')"
  [[ -n "$config" ]] && gcloud config configurations activate "$config"
}

# Fuzzy-pick a Claude profile and launch cco with it
claude-switch() {
  local profiles_dir="$HOME/.claude-profiles"
  if [[ ! -d "$profiles_dir" ]]; then
    echo "No profiles directory. Run: claude-profile-setup <name>"
    return 1
  fi
  local profile
  profile="$(ls -1 "$profiles_dir" | fzf --height 40% --reverse --prompt='Claude profile: ')"
  [[ -n "$profile" ]] && claude-as "$profile" "$@"
}

# ==============================================================================
# GIT FUNCTIONS
# ==============================================================================

# Git branch selector with fzf (sorted by recency)
git_branch_selector() {
	local branch=$(git for-each-ref --sort=-committerdate --format='%(refname:short)' refs/heads | fzf --height 40% --reverse --prompt='Select branch: ')
	[ -n "$branch" ] && git checkout "$branch"
}

# Delete local branches older than one week with deleted remote branches
git_cleanup_stale_branches() {
	local current_branch=$(git branch --show-current)
	local one_week_ago=$(date -v-7d +%s 2>/dev/null || date -d "7 days ago" +%s)
	local deleted_count=0

	# Fetch latest remote refs to check what exists
	git fetch --prune --quiet 2>/dev/null

	# Get all local branches except current
	local branches=($(git branch --format='%(refname:short)' | grep -v "^$current_branch$"))

	for branch in "${branches[@]}"; do
		# Get last commit timestamp for this branch
		local last_commit=$(git log -1 --format=%ct "$branch" 2>/dev/null)
		[[ -z "$last_commit" ]] && continue

		# Check if branch is older than one week
		if [[ $last_commit -lt $one_week_ago ]]; then
			# Check if remote branch exists
			if ! git ls-remote --heads origin "$branch" 2>/dev/null | grep -q "$branch"; then
				echo "Deleting stale branch: $branch (last updated: $(date -r $last_commit +%Y-%m-%d 2>/dev/null || date -d @$last_commit +%Y-%m-%d))"
				if git branch -D "$branch" 2>/dev/null; then
					((deleted_count++))
				fi
			fi
		fi
	done

	echo "Cleaned up $deleted_count stale branch(es)"
}



# ==============================================================================
# EMACS VTERM INTEGRATION
# ==============================================================================

vterm_printf() {
	if [ -n "$TMUX" ] &&
		{ [ "${TERM%%-*}" = "tmux" ] ||
			[ "${TERM%%-*}" = "screen" ]; }; then
		# Tell tmux to pass the escape sequences through
		printf "\ePtmux;\e\e]%s\007\e\\" "$1"
	elif [ "${TERM%%-*}" = "screen" ]; then
		# GNU screen (screen, screen-256color, screen-256color-bce)
		printf "\eP\e]%s\007\e\\" "$1"
	else
		printf "\e]%s\e\\" "$1"
	fi
}

if [[ "$INSIDE_EMACS" = 'vterm' ]]; then
	alias clear='vterm_printf "51;Evterm-clear-scrollback";tput clear'
fi

# ==============================================================================

# iTerm2 shell integration
test -e "${HOME}/.iterm2_shell_integration.zsh" && source "${HOME}/.iterm2_shell_integration.zsh" || true

# nodejs
export NODE_OPTIONS="--max-old-space-size=2048"

# nvm is lazy-loaded by the oh-my-zsh `nvm` plugin (see the `zstyle` above).
export NVM_DIR="$HOME/.nvm"

autoload -U add-zsh-hook

# Tab title: user@host — cwd (OSC 1 sets just the tab/icon title)
_set_tab_title() {
  print -Pn '\e]1;%n@%m — %1~\a'
}
add-zsh-hook precmd _set_tab_title

# To customize prompt, run `p10k configure` or edit ~/projects/dotfiles/.p10k.zsh.
[[ ! -f ~/projects/dotfiles/.p10k.zsh ]] || source ~/projects/dotfiles/.p10k.zsh
# aikido-endpoint-cert-config-start
# Allow Node.js tooling to trust the SafeChain MITM CA while preserving public roots.
export NODE_EXTRA_CA_CERTS="/Library/Application Support/AikidoSecurity/EndpointProtection/run/endpoint-protection-node-combined-ca.pem"
case "${NODE_OPTIONS:-}" in
  *--use-openssl-ca*) unset NODE_USE_SYSTEM_CA ;;
  *) export NODE_USE_SYSTEM_CA=1 ;;
esac
# aikido-endpoint-cert-config-end
# aikido-endpoint-pip-cert-config-start
# Allow Python package managers to trust the SafeChain MITM CA while preserving user-provided roots.
export PIP_CERT="/Library/Application Support/AikidoSecurity/EndpointProtection/run/endpoint-protection-pip-combined-ca.pem"
export REQUESTS_CA_BUNDLE="/Library/Application Support/AikidoSecurity/EndpointProtection/run/endpoint-protection-pip-combined-ca.pem"
export POETRY_CERTIFICATES_PYPI_CERT="/Library/Application Support/AikidoSecurity/EndpointProtection/run/endpoint-protection-pip-combined-ca.pem"
export UV_SYSTEM_CERTS=true
# aikido-endpoint-pip-cert-config-end
# aikido-endpoint-ruby-cert-config-start
# Allow Ruby Bundler to trust the SafeChain MITM CA while preserving public roots.
export BUNDLE_SSL_CA_CERT="/Library/Application Support/AikidoSecurity/EndpointProtection/run/endpoint-protection-ruby-combined-ca.pem"
# aikido-endpoint-ruby-cert-config-end
# aikido-endpoint-curl-cert-config-v2-start
# Allow curl and other OpenSSL-linked tools to trust the SafeChain MITM CA while preserving the system roots.
export SSL_CERT_FILE="/Library/Application Support/AikidoSecurity/EndpointProtection/run/endpoint-protection-openssl-combined-ca.pem"
export CURL_CA_BUNDLE="/Library/Application Support/AikidoSecurity/EndpointProtection/run/endpoint-protection-openssl-combined-ca.pem"
# aikido-endpoint-curl-cert-config-v2-end
