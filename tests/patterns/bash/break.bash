for i in 1 2; do
  for j in 1 2; do
    # MATCH:
    break 2
    break
    echo break 2
    continue 2
  done
done
