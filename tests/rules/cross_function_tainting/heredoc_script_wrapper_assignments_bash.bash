X=$(source_cmd)
env X="$X" sh <<'EOF'
# ruleid: heredoc-script-wrapper-assignments
sink "$X"
EOF
Y=$(source_cmd)
sudo Y="$Y" sh <<'EOF'
# ruleid: heredoc-script-wrapper-assignments
sink "$Y"
EOF
R=$(source_cmd)
env R=1 sh <<'EOF'
# todook: heredoc-script-wrapper-assignments
sink "$R"
EOF
W=$(source_cmd)
env A=1 sh <<'EOF'
# ok: heredoc-script-wrapper-assignments
sink "$W"
EOF
