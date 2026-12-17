#!/bin/sh
# Optional local apiKeyHelper for Claude Code. Setup does not configure it.
# Read the OpenRouter key from the macOS Keychain, not from settings.json.
# Store or rotate the key without putting it on a command line:
#   security add-generic-password -U -a "$USER" -s claude-code-openrouter -w
# (-w without a value prompts for it.)
exec /usr/bin/security find-generic-password -s claude-code-openrouter -w
