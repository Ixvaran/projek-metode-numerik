import { strict as assert } from 'node:assert'
import {
  X,
  Y,
  official,
  p,
  terms,
  diff,
  derivative,
  names,
} from '../src/math.ts'
const close = (a, b) => assert.ok(Math.abs(a - b) < 1e-10, `${a} ≠ ${b}`)
function check(y, x, value, first, second) {
  for (const i of names.keys())
    close(
      terms(i, x, y).reduce((a, b) => a + b),
      value,
    )
  for (const [d, result] of [value, first, second].entries()) {
    close(p(x, y, d), result)
    if (d)
      for (const back of [true, false]) close(derivative(back, x, y, d), result)
  }
}
assert.equal(official.length, 2)
for (const row of official) check(Y, ...row)
for (const t of [...X, 0.7, 2, 0.5, 1.3, 2.2]) {
  check(
    X.map((x) => x ** 4 - 3 * x),
    t,
    t ** 4 - 3 * t,
    4 * t ** 3 - 3,
    12 * t * t,
  )
}
close(diff(Y)[0][4], 0.1962)
close(diff(Y, true)[0][4], 0.1308)
close(derivative(true, 2, Y, 2, 3), 6.65024)
close(derivative(false, 0.5, Y, 1, 2), 1.71292)
close(terms(1, 0.5, Y)[1], -10.28224)
