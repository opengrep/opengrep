# MATCH:
select a in x y; do
  echo "$a"
done

for b in x y; do
  echo "$b"
done
