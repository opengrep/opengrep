require_relative "bar"

b = Bar.new
b.send(:m, source())
b.send(:n, source())
