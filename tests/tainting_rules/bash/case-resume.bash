case "$a" in
  a*) y=$(source_cmd) ;;&
  # ruleid: case-resume
  *b) sink "$y" ;;
esac

case "$a" in
  a*) w=$(source_cmd) ;;
  # ok: case-resume
  *b) sink "$w" ;;
esac

case "$a" in
  a*) v=$(source_cmd) ;;&
  *b) v=safe ;;
esac
# ruleid: case-resume
sink "$v"

case "$a" in
  a*) u=$(source_cmd) ;;&
  *b) u=safe ;&
  c) u=safe ;;
esac
# ruleid: case-resume
sink "$u"
