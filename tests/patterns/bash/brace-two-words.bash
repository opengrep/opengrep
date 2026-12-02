# MATCH:
rm -rf /{a,b}
# MATCH:
rm -rf /a /b
# MATCH:
rm -rf {/a,/b}
rm -rf /{b,a}
rm -rf /{a,b,c}
rm -rf /a
