FROM debian
# MATCH:
RUN find -not \( -name 'x' \) -exec ldd '{}' ';' \
	| awk '{ if (x) }'
RUN find -not \( -name y \) -exec ldd {} ';'
