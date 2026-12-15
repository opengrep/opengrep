# An unescaped quote closes the string, so the rest isn't valid JSON: the
# instruction has the shell form, whose shell quote is not closed.
FROM alpine
ENTRYPOINT ["a"b"]
