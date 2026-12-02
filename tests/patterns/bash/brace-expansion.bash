# MATCH:
rm -rf /{a,b}
# MATCH:
rm -rf /{a,{y,x}}
# MATCH:
rm -rf /a /b
# MATCH:
rm -rf /a
# MATCH:
rm -rf /{a,b,c,d,e,f,g,h,i,j,k,l,m,n,o,p}
rm -rf /{b,a}
rm -rf "/{a,b}"
rm -rf /{a}
rm -rf /{b,c}
rm -rf /{a,b}c
rm -rf /{x,{y,a}}
