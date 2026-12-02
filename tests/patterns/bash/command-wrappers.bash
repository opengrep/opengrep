# MATCH:
rm -rf /
# MATCH:
sudo rm -rf /
# MATCH:
sudo -u root -E rm -rf /
# MATCH:
env A=1 -i rm -rf /
# MATCH:
nohup nice -n 5 rm -rf /
# MATCH:
timeout -s KILL 5 rm -rf /
# MATCH:
exec rm -rf /
command -v rm -rf /
echo rm -rf /
sudo rm -rf /tmp
