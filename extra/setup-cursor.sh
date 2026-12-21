#!/bin/bash
# Setup script to copy Smalltalk development plugin files to .cursor/ directory
# This makes the plugin available in Cursor IDE
#
# OBSOLETE: Cursor has been integrated into Grok Build, which needs no setup script.
# Kept for existing installations. See doc/setup-other-agents.md.
#
# Usage:
#   ./extra/setup-cursor.sh [target-directory]
#   ./extra/setup-cursor.sh -y [target-directory]  # Non-interactive mode
#   ./extra/setup-cursor.sh --sis-port-env         # Reference $SIS_PORT at runtime via ${env:SIS_PORT}
#   ./extra/setup-cursor.sh --user                 # Install to $HOME (user scope)
#
# If target-directory is not specified, uses the repository root.

set -e

# Parse arguments
FORCE_YES=false
TARGET_DIR=""
SIS_PORT_ENV=false
USER_SCOPE=false

while [[ $# -gt 0 ]]; do
    case $1 in
        -y|--yes)
            FORCE_YES=true
            shift
            ;;
        --sis-port-env)
            SIS_PORT_ENV=true
            shift
            ;;
        --user)
            USER_SCOPE=true
            shift
            ;;
        *)
            TARGET_DIR="$1"
            shift
            ;;
    esac
done

# Get the script directory and project root
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"

# Determine target directory
if [ "$USER_SCOPE" = true ]; then
    TARGET_DIR="$HOME"
elif [ -z "$TARGET_DIR" ]; then
    TARGET_DIR="$PROJECT_ROOT"
fi

# Convert to absolute path
TARGET_DIR="$(cd "$TARGET_DIR" && pwd)"
CURSOR_DIR="$TARGET_DIR/.cursor"

echo "Note: Cursor setup is obsolete. Use Grok Build instead (see doc/setup-other-agents.md)."
echo "Setting up Smalltalk development plugin for Cursor..."
echo "Plugin repository: $PROJECT_ROOT"
echo "Target directory: $TARGET_DIR"
echo "Cursor directory: $CURSOR_DIR"
echo ""

mkdir -p "$CURSOR_DIR/commands" "$CURSOR_DIR/skills"

# Returns 0 (proceed) or 1 (skip) based on FORCE_YES or user input
confirm_overwrite() {
    local name="$1"
    if [ "$FORCE_YES" = true ]; then
        echo "Overwriting existing $name (non-interactive mode)..."
        return 0
    fi
    echo "⚠️  Warning: $name already exists"
    read -p "Overwrite? (y/N): " -n 1 -r
    echo
    [[ $REPLY =~ ^[Yy]$ ]] || { echo "Skipping $name..."; return 1; }
}

copy_file() {
    local src="$1" dst="$2" name="$3"
    if [ ! -f "$src" ]; then
        echo "⚠️  Warning: $src not found, skipping $name..."
        return
    fi
    if [ -f "$dst" ]; then
        confirm_overwrite "$name" || return
    fi
    echo "  Copying $name..."
    cp "$src" "$dst"
}

copy_directory() {
    local src="$1" dst="$2" name="$3"
    if [ ! -d "$src" ]; then
        echo "⚠️  Warning: Source directory $src does not exist, skipping $name..."
        return
    fi
    if [ -d "$dst" ]; then
        confirm_overwrite "$name" || return
        rm -rf "$dst"
    fi
    echo "  Copying $name..."
    cp -r "$src" "$dst"
}

# Copy skills: st-* go to commands/ as SKILL.md, others go to skills/ as directories
echo "Copying skills..."
for skill_dir in "$PROJECT_ROOT/skills"/*/; do
    [ -d "$skill_dir" ] || continue
    skill_name=$(basename "$skill_dir")
    if [[ "$skill_name" == st-* ]]; then
        copy_file "$skill_dir/SKILL.md" "$CURSOR_DIR/commands/$skill_name.md" "$skill_name.md"
    else
        copy_directory "$skill_dir" "$CURSOR_DIR/skills/$skill_name" "$skill_name"
    fi
done

# Cursor does not expand ${SIS_PORT:-8086} in MCP config; write the port as a literal value,
# or as ${env:SIS_PORT} (no default value) with --sis-port-env
resolve_mcp_json() {
    local value
    if [ "$SIS_PORT_ENV" = true ]; then
        value='${env:SIS_PORT}'
    else
        value="${SIS_PORT:-8086}"
        if ! [[ "$value" =~ ^[0-9]+$ ]]; then
            echo "❌ Error: SIS_PORT must be a number (got: $value)" >&2
            exit 1
        fi
    fi
    sed -E 's/\$\{SIS_PORT(:-[^}]*)?\}/'"$value"'/g' "$1" > "$2"
}

# Copy .mcp.json
echo ""
if [ ! -f "$PROJECT_ROOT/.mcp.json" ]; then
    echo "⚠️  Warning: .mcp.json not found in plugin repository, skipping..."
elif [ -f "$CURSOR_DIR/mcp.json" ] && ! confirm_overwrite "mcp.json"; then
    echo "Note: You may need to manually merge MCP server configurations."
else
    echo "  Copying mcp.json..."
    resolve_mcp_json "$PROJECT_ROOT/.mcp.json" "$CURSOR_DIR/mcp.json"
fi

echo ""
echo "✅ Setup complete!"
echo ""
echo "The following have been copied to .cursor/:"
echo "  - commands/ (custom slash commands)"
echo "  - skills/ (AI skills)"
echo "  - mcp.json (MCP server configuration)"
echo ""
echo "Cursor may require restart to recognize the new configuration."
