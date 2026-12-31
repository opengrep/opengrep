V=$(source_cmd)
export V
env "A=1" sh <<'EOF'
# ruleid: heredoc-script-quoted-wrapper-words
sink "$V"
EOF
"sh" <<'EOF'
# ruleid: heredoc-script-quoted-wrapper-words
sink "$V"
EOF
env $'A=1' sh <<'EOF'
# ruleid: heredoc-script-quoted-wrapper-words
sink "$V"
EOF
"s\h" <<'EOF'
# ok: heredoc-script-quoted-wrapper-words
sink "$V"
EOF
