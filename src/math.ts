import rows from './results.json' with { type: 'json' }

export const X = [0.1, 0.6, 1.1, 1.6, 2.1]
export const Y = [1.1052, 1.8221, 3.0042, 4.953, 8.1662]
export const names = [
  'Newton Maju',
  'Newton Mundur',
  'Newton Umum',
  'Lagrange',
  'Gauss Maju',
  'Gauss Mundur',
  'Stirling',
]
export const official: number[][] = rows
const h = 0.5

/** Triangular table, indexed by the first node and order of each difference. */
export function diff(y: number[], divided = false): number[][] {
  const table = y.map((value) => [value])
  for (let k = 1; k < y.length; k++) {
    for (let i = 0; i < y.length - k; i++) {
      const delta = table[i + 1][k - 1] - table[i][k - 1]
      table[i].push(divided ? delta / (X[i + k] - X[i]) : delta)
    }
  }
  return table
}

/** Lagrange basis and derivatives by the product rule. */
export function basis(i: number, t: number, d = 0): number {
  let value = 1,
    first = 0,
    second = 0
  for (let j = 0; j < X.length; j++) {
    if (j === i) continue
    const dx = X[i] - X[j]
    const factor = (t - X[j]) / dx
    second = second * factor + (2 * first) / dx
    first = first * factor + value / dx
    value *= factor
  }
  return [value, first, second][d]
}

export function p(t: number, y: number[], d = 0): number {
  return y.reduce((v, yi, i) => v + yi * basis(i, t, d), 0)
}

/** Contributions, not running sums. Index order matches names and hitung.R. */
export function terms(i: number, t: number, y: number[]): number[] {
  if (i === 3) return y.map((yi, j) => yi * basis(j, t))
  const table = diff(y, i === 2)
  if (i < 3) {
    const back = i === 1
    const s = (t - X[back ? 4 : 0]) / h
    let factor = 1
    return X.map((x, k) => {
      const value = factor * table[back ? 4 - k : 0][k]
      factor *= i === 2 ? t - x : (back ? s + k : s - k) / (k + 1)
      return value
    })
  }
  const s = (t - X[2]) / h
  const cubic = (s * (s * s - 1)) / 6
  const odd = (k: number, j: number) => {
    if (i === 6) return (table[j][k] + table[j - 1][k]) / 2
    return table[i === 4 ? j : j - 1][k]
  }
  const shift = i === 4 ? -1 : i === 5 ? 1 : 0
  return [
    y[2],
    s * odd(1, 2),
    (s * (s + shift) * table[1][2]) / 2,
    cubic * odd(3, 1),
    (cubic * (s + 2 * shift) * table[0][4]) / 4,
  ]
}

/** Newton derivatives. order specifies the last retained difference. */
export function derivative(
  back: boolean,
  t: number,
  y: number[],
  d: number,
  order = 4,
): number {
  const table = diff(y)
  const s = (t - X[back ? 4 : 0]) / h
  const sign = back ? 1 : -1
  const weights =
    d === 1
      ? [
          0,
          1,
          s + sign / 2,
          (3 * s * s + sign * 6 * s + 2) / 6,
          (4 * s ** 3 + sign * 18 * s * s + 22 * s + sign * 6) / 24,
        ]
      : [0, 0, 1, s + sign, (6 * s * s + sign * 18 * s + 11) / 12]
  let sum = 0
  for (let k = d; k <= order; k++)
    sum += weights[k] * table[back ? 4 - k : 0][k]
  return sum / h ** d
}
