# MATCH:
cp {a,b,c,d,e,f,g,h,i,j,k,l,m,n,o,p} /dest
# MATCH:
cp /src/{1..100000000000000} /dest
# MATCH:
cp x{a,b}/{1..100000000000000} /dest
cp {a,b} /other
cp /dest {a,b}
