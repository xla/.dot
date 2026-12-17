#!/bin/sh
# apiKeyHelper for Claude Code: print the OpenRouter key from the macOS
# Keychain, so settings.json (tracked in this repository) holds no credential.
# Store or rotate the key without putting it on a command line:
#   security add-generic-password -U -a "$USER" -s claude-code-openrouter -w
# (-w without a value prompts for it.)
exec /usr/bin/security find-generic-password -s claude-code-openrouter -w
