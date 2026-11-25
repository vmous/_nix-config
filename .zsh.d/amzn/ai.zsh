############################## ai ##############################################
# AI coding agents, Amazon-internal part: AIM's MCP servers for Claude Code. The
# generic part, and _j-ai-configure-mcp-server-claude used here, are in
# .zsh.d/ai.zsh, which also explains the block-per-item layout.

function _j-amzn-ai-install-mcp-server-claude {
  # Install the AIM MCP server $1 (e.g. `slack-mcp`) into Claude Code, or update
  # it when AIM has it already. Claude Code only: AIM's other client, Kiro, is
  # out of scope. Skipped without Claude Code.
  local _server="${1}"

  if ! cmd_exists claude; then
    echo_info "No AI client installed; skipping ${_server}."
    return 0
  fi
  if aim mcp list --installed -o JSON 2>/dev/null | grep -q "\"${_server}\""; then
    run aim mcp update "${_server}"
  else
    run aim mcp install --clients=claude-code "${_server}" && rehash
  fi
}

function _j-amzn-ai-setup-mcp-servers {
  # One block per Amazon-internal MCP server: install it through AIM, then
  # configure it, since an install or update can drop my settings.
  local _status=0

  if ! cmd_exists aim; then
    echo_warning "AIM is needed for the Amazon-internal MCP servers. Skipping."
    return 1
  fi

  echo_info "slack-mcp..."
  # `WRITE_MODE=safe` instead of its default, `direct`, which carries out sends,
  # edits and deletes in Slack directly.
  _j-amzn-ai-install-mcp-server-claude slack-mcp \
    && _j-ai-configure-mcp-server-claude slack-mcp WRITE_MODE=safe || _status=1

  return ${_status}
}

function j-amzn-ai-setup {
  # Set up Claude Code on this machine, Amazon-internal part: so far its MCP
  # servers. The generic part is j-ai-setup (.zsh.d/ai.zsh).
  if [[ $(yes_or_no "This process will install or update Amazon-internal AI tools on your machine. Proceed?") != "y" ]]; then
    echo_warning "Aborted by user! Nothing was installed or updated."
    return 0
  fi
  _j-amzn-ai-setup-mcp-servers || return 1
  echo_warning "Start new client sessions to pick up the changes."
}
