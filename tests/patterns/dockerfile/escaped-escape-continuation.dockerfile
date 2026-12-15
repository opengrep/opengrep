FROM python
RUN git clone https://x/repo.git \\ 
# MATCH:
    && pip install -r r.txt
RUN cat <<EOF \\
pip install -r r.txt
EOF
