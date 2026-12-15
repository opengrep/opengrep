# ok: stdin-wrapper-path
source_cmd | /usr/bin/env rm -f /tmp/f

# ruleid: stdin-wrapper-path
source_cmd | /usr/bin/env mysql db

# ok: stdin-wrapper-path
source_cmd | /usr/bin/nice -n 5 rm -f /tmp/f

# ruleid: stdin-wrapper-path
source_cmd | /usr/bin/nice -n 5 mysql db

# ok: stdin-wrapper-path
source_cmd | /usr/bin/time -o /tmp/t rm -f /tmp/f

# ruleid: stdin-wrapper-path
source_cmd | /usr/bin/time -o /tmp/t mysql db
