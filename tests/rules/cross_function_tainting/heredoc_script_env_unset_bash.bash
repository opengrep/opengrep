T=$(source_cmd)
U=$(source_cmd)
export T U
env -u T sh <<'EOF'
# ok: heredoc-script-env-unset
sink "$T"
# ruleid: heredoc-script-env-unset
sink "$U"
EOF
env --unset=T sh <<'EOF'
# ok: heredoc-script-env-unset
sink "$T"
EOF
