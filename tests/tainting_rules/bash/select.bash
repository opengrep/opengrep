select x in $(source_cmd); do
  # ruleid: select
  eval "$x"
  break
done

select y in a b; do
  # ok: select
  eval "$y"
  break
done
