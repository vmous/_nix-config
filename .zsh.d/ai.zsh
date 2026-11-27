############################## ai ##############################################
# AI coding agents, generic part: Claude Code, its MCP servers, plugins and
# other tools. The Amazon-internal part is in .zsh.d/amzn/ai.zsh.
#
# j-ai-setup runs one _j-ai-setup-* step per kind of item. Each step holds one
# block per item that installs it and applies all its configuration, so what
# is installed, and how it is configured, is in one place. Helpers that work on
# a client are named after it (-claude); Claude Code is the only client so far.

#
# Claude Code
#

function _j-ai-configure-claude-settings {
  # Apply the JSON object $1 to ~/.claude/settings.json: each key is set to its
  # value, or removed when the value is null. Every other key is left alone:
  # AIM, plugins, herdr and Claude Code itself write the rest, so the file is
  # not linked from this repo. Lists what it changes. Skipped without Claude
  # Code.
  local _settings="${HOME}/.claude/settings.json" _wanted="${1}" _changes

  if ! cmd_exists claude; then
    echo_info "No AI client installed; skipping ${_settings}."
    return 0
  fi
  if ! cmd_exists jq; then
    echo_warning "claude: jq is needed to update ${_settings}. Skipping."
    return 1
  fi

  [[ -f "${_settings}" ]] || print '{}' > "${_settings}"
  _changes=$(jq -nr --argjson w "${_wanted}" --slurpfile cur "${_settings}" \
    '$w | to_entries[] as $e
     | select(if $e.value == null then ($cur[0] | has($e.key)) else $e.value != $cur[0][$e.key] end)
     | "  \($e.key): \($cur[0][$e.key]) -> \(if $e.value == null then "(none)" else $e.value end)"') \
    || return 1
  if [[ -z "${_changes}" ]]; then
    echo_info "claude: the settings are already set."
    return 0
  fi
  echo_info "claude: updating ${_settings}:"
  print -r -- "${_changes}"
  jq --argjson w "${_wanted}" \
    'reduce ($w | to_entries[]) as $e (.;
       if $e.value == null then del(.[$e.key]) else .[$e.key] = $e.value end)' \
    "${_settings}" > "${_settings}.tmp" \
    && mv "${_settings}.tmp" "${_settings}"
}

function _j-ai-setup-client-claude {
  # Claude Code's own preferences. The output style defaults to Concise;
  # a plugin that replaces it (Caveman, in _j-ai-setup-plugins) removes it
  # again, so this step runs before the plugins.
  if ! cmd_exists claude; then
    echo_info "Claude Code isn't installed; skipping its preferences."
    return 0
  fi
  _j-ai-configure-claude-settings '{
    "theme": "auto",
    "includeCoAuthoredBy": false,
    "tui": "fullscreen",
    "outputStyle": "Concise"
  }'
}

#
# MCP servers
#

function _j-ai-install-mcp-server-claude {
  # Install the MCP server $1 into Claude Code, at user scope, defined by the
  # JSON $2 as `claude mcp add-json` takes it, e.g.
  # '{"type":"stdio","command":"npx","args":["-y","<pkg>"]}', or update its
  # entry where it no longer matches. Settings added on top (see
  # _j-ai-configure-mcp-server-claude) don't count as a mismatch. Skipped
  # without Claude Code.
  local _server="${1}" _json="${2}"

  if ! cmd_exists claude; then
    echo_info "No AI client installed; skipping ${_server}."
    return 0
  fi
  if ! cmd_exists jq; then
    echo_warning "jq is needed to install ${_server}. Skipping."
    return 1
  fi
  if jq -e --arg s "${_server}" --argjson w "${_json}" \
      '(.mcpServers[$s] // {}) as $e | $w | to_entries | all(.value == $e[.key])' \
      "${HOME}/.claude.json" >/dev/null 2>&1; then
    echo_info "claude: ${_server} is already installed."
    return 0
  fi
  if jq -e --arg s "${_server}" '.mcpServers | has($s)' "${HOME}/.claude.json" >/dev/null 2>&1; then
    run claude mcp remove --scope user "${_server}" || return 1
  fi
  run claude mcp add-json --scope user "${_server}" "${_json}"
}

function _j-ai-configure-mcp-server-claude {
  # Configure Claude Code's MCP server $1 with `KEY=VALUE` pairs $2...:
  # `deny=<tool>` (e.g. `deny=send_email`) denies Claude Code that tool of the
  # server through `permissions.deny` in ~/.claude/settings.json, which Claude
  # Code itself enforces in every permission mode, whatever a prompt, skill or
  # tool output says; every other key is an environment variable added to the
  # server's entry, keeping its command, arguments and other variables. Rules
  # and variables already there are kept. Skipped without Claude Code, or when
  # it has no entry for the server.
  local _server="${1}" _settings="${HOME}/.claude/settings.json" _pair _want _entry _new
  local -a _env _deny
  shift

  if ! cmd_exists claude; then
    echo_info "No AI client installed; skipping ${_server}."
    return 0
  fi
  if ! cmd_exists jq; then
    echo_warning "jq is needed to configure ${_server}. Skipping."
    return 1
  fi
  if ! jq -e --arg s "${_server}" '.mcpServers | has($s)' "${HOME}/.claude.json" >/dev/null 2>&1; then
    echo_info "claude: ${_server} isn't installed. Skipping."
    return 0
  fi
  for _pair in "$@"; do
    if [[ "${_pair}" == deny=* ]]; then
      _deny+=("${_pair#deny=}")
    else
      _env+=("${_pair}")
    fi
  done

  if (( ${#_env} )); then
    _want=$(jq -nc '[$ARGS.positional[] | capture("^(?<k>[^=]+)=(?<v>.*)$")
      | {(.k): .v}] | add' --args "${_env[@]}") || return 1
    if jq -e --arg s "${_server}" --argjson w "${_want}" \
        '(.mcpServers[$s].env // {}) as $e | $w | to_entries | all(.value == $e[.key])' \
        "${HOME}/.claude.json" >/dev/null 2>&1; then
      echo_info "claude: ${_server}'s environment is already set."
    else
      _entry=$(jq -c --arg s "${_server}" --argjson w "${_want}" \
        '.mcpServers[$s] | .env = ((.env // {}) + $w)' "${HOME}/.claude.json") || return 1
      run claude mcp remove --scope user "${_server}" || return 1
      run claude mcp add-json --scope user "${_server}" "${_entry}" || return 1
    fi
  fi

  if (( ${#_deny} )); then
    [[ -f "${_settings}" ]] || print '{}' > "${_settings}"
    _new=$(jq -c --arg s "${_server}" \
      '[$ARGS.positional[] | "mcp__\($s)__\(.)"] - (.permissions.deny // [])' \
      --args "${_deny[@]}" < "${_settings}") || return 1
    if [[ "${_new}" == "[]" ]]; then
      echo_info "claude: ${_server}'s tools are already denied."
    else
      echo_info "claude: denying in ${_settings}:"
      jq -r '.[] | "  \(.)"' <<< "${_new}"
      jq --argjson n "${_new}" '.permissions.deny = ((.permissions.deny // []) + $n)' \
        "${_settings}" > "${_settings}.tmp" \
        && mv "${_settings}.tmp" "${_settings}" || return 1
    fi
  fi
}

function _j-ai-setup-mcp-servers {
  # One block per generic MCP server: install it, then configure it, e.g.
  #   echo_info "<name>..."
  #   _j-ai-install-mcp-server-claude <name> '<json>' \
  #     && _j-ai-configure-mcp-server-claude <name> KEY=VALUE || _status=1
  # There are none yet.
  echo_info "No generic MCP servers to set up yet."
}

#
# Plugins
#

function _j-ai-install-plugin-claude {
  # Install the plugin $1 (e.g. `ponytail@ponytail`) into Claude Code from the
  # marketplace $2 (a GitHub repository such as `DietrichGebert/ponytail`, or a
  # local path), or update it when it is installed already. Claude Code keeps a
  # disabled plugin disabled across updates. Skipped without Claude Code.
  local _plugin="${1}" _repo="${2}" _market="${1#*@}"

  if ! cmd_exists claude; then
    echo_info "No AI client installed; skipping ${_plugin}."
    return 0
  fi
  if claude plugin list --json 2>/dev/null | grep -q "\"${_plugin}\""; then
    run claude plugin marketplace update "${_market}" \
      && run claude plugin update "${_plugin}"
    return
  fi
  if ! claude plugin marketplace list --json 2>/dev/null | grep -q "${_repo}"; then
    run claude plugin marketplace add "${_repo}" || return 1
  fi
  run claude plugin install "${_plugin}"
}

function _j-ai-configure-plugin-claude {
  # Configure the Claude Code plugin $1 with `KEY=VALUE` pairs $2...:
  # `enabled=true` or `enabled=false` turns it on or off; every other key sets
  # one of the plugin's own options (`claude plugin configure $1` lists them).
  # Skipped without Claude Code.
  local _plugin="${1}" _pair _enabled _state _options
  shift

  if ! cmd_exists claude; then
    echo_info "No AI client installed; skipping ${_plugin}."
    return 0
  fi
  if ! cmd_exists jq; then
    echo_warning "jq is needed to configure ${_plugin}. Skipping."
    return 1
  fi
  for _pair in "$@"; do
    [[ "${_pair}" == enabled=* ]] && _enabled="${_pair#enabled=}"
  done

  if [[ -n "${_enabled}" ]]; then
    _state=$(claude plugin list --json 2>/dev/null \
      | jq -r --arg p "${_plugin}" '.[] | select(.id == $p) | .enabled')
    case "${_enabled}" in
      true)  [[ "${_state}" == "true" ]] && echo_info "claude: ${_plugin} is already enabled." \
               || run claude plugin enable "${_plugin}" --scope user || return 1 ;;
      false) [[ "${_state}" == "false" ]] && echo_info "claude: ${_plugin} is already disabled." \
               || run claude plugin disable "${_plugin}" --scope user || return 1 ;;
      *)     echo_warning "claude: ${_plugin}: enabled must be true or false, not '${_enabled}'."
             return 1 ;;
    esac
  fi

  _options=$(jq -nc '[$ARGS.positional[] | capture("^(?<k>[^=]+)=(?<v>.*)$")
    | select(.k != "enabled") | {(.k): .v}] | add // {}' --args "$@") || return 1
  if [[ "${_options}" != "{}" ]]; then
    run claude plugin configure "${_plugin}" --values-stdin <<< "${_options}" || return 1
  fi
}

function _j-ai-setup-plugins {
  # One block per plugin: install it, then apply all its configuration.
  local _status=0

  echo_info "Ponytail..."
  _j-ai-install-plugin-claude ponytail@ponytail DietrichGebert/ponytail || _status=1

  echo_info "Caveman..."
  # On, instead of Claude Code's Concise output style, which
  # _j-ai-setup-client-claude sets: using both doubles the brevity
  # instructions.
  _j-ai-install-plugin-claude caveman@caveman JuliusBrussee/caveman \
    && _j-ai-configure-plugin-claude caveman@caveman enabled=true \
    && _j-ai-configure-claude-settings '{"outputStyle": null}' || _status=1

  echo_info "jazzy-dev..."
  _j-ai-install-plugin-claude jazzy-dev@jazzy-dev \
    "${HOME}/Workspace/personal/_nix-config/agents" || _status=1

  return ${_status}
}

#
# Other tools
#

function _j-ai-setup-other {
  # One block per tool that is neither an MCP server nor a plugin: install or
  # update it, then configure it.
  local _status=0

  echo_info "herdr..."
  if [[ "${JMACHINE}" == "mac" ]]; then
    if cmd_exists herdr; then
      run brew upgrade herdr || _status=1
    else
      run brew install herdr || _status=1
    fi
  elif cmd_exists herdr; then
    run herdr update || _status=1
  else
    # herdr isn't packaged for Amazon Linux 2, so Linux uses herdr's own
    # installer, which puts it in ~/.local/bin.
    run sh -c 'curl -fsSL https://herdr.dev/install.sh | sh' && rehash || _status=1
  fi
  if cmd_exists herdr && cmd_exists claude; then
    if herdr integration status 2>/dev/null | grep -q "^claude: current"; then
      echo_info "herdr: the claude integration is already installed."
    else
      run herdr integration install claude || _status=1
    fi
  fi

  return ${_status}
}

#
# Setup
#

function j-ai-setup {
  # Set up Claude Code on this machine, generic part: its own preferences, then
  # the MCP servers, the plugins (Ponytail, Caveman and this repo's jazzy-dev in
  # agents/) and the other tools (herdr). Each item is installed, or updated
  # when it is installed already, and then configured. Without Claude Code only
  # herdr is set up. The Amazon-internal part is j-amzn-ai-setup
  # (.zsh.d/amzn/ai.zsh).
  local _status=0

  if [[ $(yes_or_no "This process will install or update AI tools on your machine. Proceed?") != "y" ]]; then
    echo_warning "Aborted by user! Nothing was installed or updated."
    return 0
  fi

  echo_info "Setting up clients..."
  _j-ai-setup-client-claude || _status=1
  echo_info "Setting up MCP servers..."
  _j-ai-setup-mcp-servers || _status=1
  echo_info "Setting up plugins..."
  _j-ai-setup-plugins || _status=1
  echo_info "Setting up other tools..."
  _j-ai-setup-other || _status=1

  cmd_exists claude && echo_warning "Start new client sessions to pick up the changes."
  return ${_status}
}
