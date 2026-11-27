############################## ai ##############################################
# AI coding agents, Amazon-internal part: AIM's MCP servers for Claude Code. The
# generic part, and _j-ai-configure-mcp-server-claude used here, are in
# .zsh.d/ai.zsh, which also explains the block-per-item layout.

function _j-amzn-ai-install-mcp-server-claude {
  # Install the AIM MCP server $1 (e.g. `slack-mcp`) into Claude Code, or update
  # it when AIM has it already and Claude Code has its entry: `aim mcp update`
  # never writes Claude Code's configuration. Claude Code only: AIM's other
  # client, Kiro, is out of scope. Skipped without Claude Code.
  local _server="${1}"

  if ! cmd_exists claude; then
    echo_info "No AI client installed; skipping ${_server}."
    return 0
  fi
  if aim mcp list --installed -o JSON 2>/dev/null | grep -q "\"${_server}\"" \
      && jq -e --arg s "${_server}" '.mcpServers | has($s)' "${HOME}/.claude.json" >/dev/null 2>&1; then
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

  ##########
  # MCP Registry recommended
  ##########

  # https://ai-registry.amazon.dev/mcp-registry/server/builder-mcp
  echo_info "builder-mcp..."
  _j-amzn-ai-install-mcp-server-claude builder-mcp || _status=1

  # https://ai-registry.amazon.dev/mcp-registry/server/amazon-meetings-mcp
  echo_info "amazon-meetings-mcp..."
  # Claude may read calendars but not notify other people: the denied tools
  # send invitations, change and cancellation notices, and out-of-office
  # notices.
  _j-amzn-ai-install-mcp-server-claude amazon-meetings-mcp \
    && _j-ai-configure-mcp-server-claude amazon-meetings-mcp \
      deny=create_meeting \
      deny=update_meeting \
      deny=cancel_meeting \
      deny=create_out_of_office_meeting || _status=1

  # https://ai-registry.amazon.dev/mcp-registry/server/andes-mcp
  echo_info "andes-mcp..."
  _j-amzn-ai-install-mcp-server-claude andes-mcp || _status=1

  # https://ai-registry.amazon.dev/mcp-registry/server/aws-mcp
  echo_info "aws-mcp..."
  _j-amzn-ai-install-mcp-server-claude aws-mcp || _status=1

  # https://ai-registry.amazon.dev/mcp-registry/server/chorus-mcp
  echo_info "chorus-mcp..."
  _j-amzn-ai-install-mcp-server-claude chorus-mcp || _status=1

  # https://ai-registry.amazon.dev/mcp-registry/server/coe-mcp
  echo_info "coe-mcp..."
  _j-amzn-ai-install-mcp-server-claude coe-mcp || _status=1

  # https://ai-registry.amazon.dev/mcp-registry/server/enterprise-asana-mcp
  echo_info "enterprise-asana-mcp..."
  _j-amzn-ai-install-mcp-server-claude enterprise-asana-mcp || _status=1

  # https://ai-registry.amazon.dev/mcp-registry/server/grasp-mcp
  echo_info "grasp-mcp..."
  # Claude may read mail and calendars, and save drafts, but not send anything
  # to other people: the denied tools send emails, invitations, cancellation
  # notices and replies to invitations.
  _j-amzn-ai-install-mcp-server-claude grasp-mcp \
    && _j-ai-configure-mcp-server-claude grasp-mcp \
      deny=send_email \
      deny=create_calendar_event \
      deny=cancel_calendar_event \
      deny=respond_to_event || _status=1
  # A default environment, once: `grasp-mcp serve` exits with "no target
  # specified and no default environment set" until it has one, and `config
  # initialize` fails with "environment 'prod' already exists" on a rerun.
  if cmd_exists grasp-mcp; then
    if grasp-mcp config env list 2>/dev/null | grep -q '^prod '; then
      echo_info "grasp-mcp: the prod environment is already set."
    else
      # Also makes prod the default environment.
      run grasp-mcp config initialize --environments prod || _status=1
    fi
  fi

  # https://ai-registry.amazon.dev/mcp-registry/server/loaf_mcp
  echo_info "loaf_mcp..."
  _j-amzn-ai-install-mcp-server-claude loaf_mcp || _status=1

  # https://ai-registry.amazon.dev/mcp-registry/server/orr-mcp
  echo_info "orr-mcp..."
  _j-amzn-ai-install-mcp-server-claude orr-mcp || _status=1

  # https://ai-registry.amazon.dev/mcp-registry/server/rome-remote-mcp
  echo_info "rome-remote-mcp..."
  _j-amzn-ai-install-mcp-server-claude rome-remote-mcp || _status=1

  # https://ai-registry.amazon.dev/mcp-registry/server/sage-plus-service-mcp
  echo_info "sage-plus-service-mcp..."
  _j-amzn-ai-install-mcp-server-claude sage-plus-service-mcp || _status=1

  # https://ai-registry.amazon.dev/mcp-registry/server/security-issues-mcp
  echo_info "security-issues-mcp..."
  _j-amzn-ai-install-mcp-server-claude security-issues-mcp || _status=1

  # https://ai-registry.amazon.dev/mcp-registry/server/spec-studio-mcp
  echo_info "spec-studio-mcp..."
  _j-amzn-ai-install-mcp-server-claude spec-studio-mcp || _status=1

  ##########
  # MCP Registry other
  ##########

  # https://ai-registry.amazon.dev/mcp-registry/server/slack-mcp
  echo_info "slack-mcp..."
  # `WRITE_MODE=safe` instead of its default, `direct`, which carries out sends,
  # edits and deletes in Slack directly.
  _j-amzn-ai-install-mcp-server-claude slack-mcp \
    && _j-ai-configure-mcp-server-claude slack-mcp WRITE_MODE=safe || _status=1

  # https://ai-registry.amazon.dev/mcp-registry/server/arcc-mcp
  echo_info "arcc-mcp..."
  _j-amzn-ai-install-mcp-server-claude arcc-mcp || _status=1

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
