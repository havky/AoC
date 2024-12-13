#!/usr/bin/env -S awk -f

BEGIN {
	FS="[=+,]"
}

function det(a, b) {
	return a[0] * b[1] - a[1] * b[0]
}

function solve(a, b, c) {
	x[0] = det(c, b)/det(a, b)
	x[1] = det(a, c)/det(a, b)
	if (int(x[0]) == x[0] && x[0] >= 0 && int(x[1]) == x[1] && x[1] >= 0) {
		return 3 * x[0] + x[1]
	} else {
		return 0
	}
}

/Button A/ {
	a[0] = $2
	a[1] = $4
}

/Button B/ {
	b[0] = $2
	b[1] = $4
}

/Prize/ {
	c[0] = $2
	c[1] = $4
	sum[0] += solve(a, b, c)
	c[0] += 10000000000000
	c[1] += 10000000000000
	sum[1] += solve(a, b, c)
}

END {
	print sum[0]
	print sum[1]
}
