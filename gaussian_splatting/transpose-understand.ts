// prettier-ignore
type Matrix = [
  [number, number],
  [number, number],
];

const Matrix = {
  ident(): Matrix {
    return [
      [1, 0],
      [0, 1],
    ];
  },
  equal(a: Matrix, b: Matrix, eps = 1e-10): boolean {
    return a.every((row, i) =>
      row.every((x, j) => Math.abs(x - b[i][j]) < eps),
    );
  },
};

// M * R
function rotate(matrix: Matrix, theta: number): Matrix {
  const c = Math.cos(theta);
  const s = Math.sin(theta);
  return multiply(matrix, [
    [c, s],
    [-s, c],
  ]);
}

function transpose(matrix: Matrix) {
  const out: Matrix = [
    [matrix[0][0], matrix[1][0]],
    [matrix[0][1], matrix[1][1]],
  ];
  return out;
}

const multiply = (a: Matrix, b: Matrix): Matrix => [
  [
    a[0][0] * b[0][0] + a[0][1] * b[1][0],
    a[0][0] * b[0][1] + a[0][1] * b[1][1],
  ],
  [
    a[1][0] * b[0][0] + a[1][1] * b[1][0],
    a[1][0] * b[0][1] + a[1][1] * b[1][1],
  ],
];

{
  // case 1, rotation completely cancelled.
  const rotated = rotate(Matrix.ident(), Math.PI);
  const transposed = transpose(rotated);
  const backToIdent = multiply(transposed, rotated);

  if (!Matrix.equal(backToIdent, Matrix.ident())) {
    throw new Error("Not equal");
  }
}

{
  // case 2, rotation completely ancelled but keeps shearing
  const shearing: Matrix = [
    [1, 3],
    [0, 1],
  ];
  const transformed = multiply(rotate(Matrix.ident(), Math.PI), shearing);
  const transposed = transpose(transformed);
  const rotationUndone = multiply(transposed, transformed);
  const transposedShearing = multiply(transpose(shearing), shearing);

  /**
    multiply(transpose(shearing), shearing);
    multiply(transposed, transformed);

    Produces the same output. As if rotation never existed!

    +------------------------------------------------------+------------------------------+
    | You want                                             | Use                          |
    +------------------------------------------------------+------------------------------+
    | To measure the stretch and shear, ignoring rotation  | A^T * A                      |
    | To check that something is a pure rotation           | A^T * A = I, and det(A) = +1 |
    | To undo a known rotation                             | R^T * A                      |
    | To undo everything                                   | A^-1 * A                     |
    +------------------------------------------------------+------------------------------+
  */
  if (!Matrix.equal(rotationUndone, transposedShearing)) {
    throw new Error("Not equal");
  }
}
