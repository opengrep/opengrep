# MATCH:
echo $'\x41\101\u00e9\cA\z\t'
# MATCH:
echo $'AA\u00e9\x01\\z\x09'
echo $'AA\u00e9\x02\\z\x09'
