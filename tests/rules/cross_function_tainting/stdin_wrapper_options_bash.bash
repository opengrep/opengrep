# ok: stdin-wrapper-options
source_cmd | sudo -iu root rm -f /tmp/f

# ok: stdin-wrapper-options
source_cmd | sudo --user root rm -f /tmp/f

# ok: stdin-wrapper-options
source_cmd | sudo --user=root rm -f /tmp/f

# ok: stdin-wrapper-options
source_cmd | sudo --us root rm -f /tmp/f

# ruleid: stdin-wrapper-options
source_cmd | sudo -iu root mysql db

# ruleid: stdin-wrapper-options
source_cmd | sudo --user root mysql db

# ok: stdin-wrapper-options
source_cmd | env -uS rm -f /tmp/f

# ok: stdin-wrapper-options
source_cmd | env -C/S rm -f /tmp/f

# ok: stdin-wrapper-options
source_cmd | env -- A=1 rm -f /tmp/f
