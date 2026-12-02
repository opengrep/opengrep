# MATCH:
until docker pull "$IMAGE"; do
  sleep 1
done

while docker pull "$IMAGE"; do
  sleep 1
done
