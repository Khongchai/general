# Gaussian Splatting from Scratch

A course in 25 episodes. It starts with what Gaussian splatting is, assuming no background. Then it covers the math it needs, starting from basic derivatives and trigonometry. Then you use existing tools on real scenes. Finally you build a renderer and a trainer in TypeScript, math library included, with no dependencies.

By the end you will have:

- a renderer that draws real trained scenes (`.ply` files from other tools) from any camera position,
- a trainer that learns a 3D scene from a set of images and renders viewpoints it never saw,
- a `.ply` export that opens in the same viewers the real tools use.

Everything runs on the CPU at small image sizes (64 to 320 pixels across). Real implementations do the same steps on a GPU at full resolution. Episode 25 maps your code onto theirs.

## How to use this course

The course has four parts:

```text
+-------------------+----------+-----------------------------------------------------------+
| Part              | Episodes | What you do                                               |
+===================+==========+===========================================================+
| 1. The idea       | 1–2      | Read. No math, no code.                                   |
+-------------------+----------+-----------------------------------------------------------+
| 2. The math       | 3–12     | Work through short exercises on paper. Answers are folded |
|                   |          | under each episode.                                       |
+-------------------+----------+-----------------------------------------------------------+
| 3. Existing tools | 13–15    | View and edit real scenes, optionally make your own, then |
|                   |          | read a scene file with your own code.                     |
+-------------------+----------+-----------------------------------------------------------+
| 4. Build it       | 16–25    | Write the renderer and trainer, one module at a time.     |
+-------------------+----------+-----------------------------------------------------------+
```

Each episode has:

- **Goal**: what you'll have at the end.
- **Concepts**: the ideas, explained.
- **Exercises** (math part) or **Build** and **Checkpoint** (code parts). Checkpoints are test files you copy in and run.
- **Questions**: things to think about. Bring answers back and we can go through them.
- **Reference solution**: folded, for when you're stuck or want to compare.

The math episodes are written for someone who knows basic derivatives and some trigonometry. Every new tool (vectors, matrices, partial derivatives, the chain rule with many variables) is introduced before it's used.

## Setup for the code parts

You need Node 24 or later, which runs `.ts` files directly. Episodes 15 to 25 live in one folder:

```
gaussian_splatting/
  package.json          { "type": "module" }
  math.ts               episode 16
  image.ts              episode 17 (given)
  raster.ts             episodes 17, 18
  optim.ts              episodes 18, 19
  fit2d.ts              episodes 18, 19, 20
  gaussians.ts          episode 15
  ply.ts                episodes 15, 24
  camera.ts             episode 21
  render3d.ts           episodes 21, 22, 23
  scene.ts              episode 22 (given)
  train3d.ts            episodes 22, 23, 24
  gs_15.ts ... gs_24.ts checkpoint tests
```

Run a checkpoint with `node gs_16.ts`. TypeScript rules for running directly in Node: use `import type` for types only, no `enum`, no `namespace`, no parameter properties in constructors.

Images are written as PNG so you can open them in any viewer or in your editor.

---

# Part 1: The idea

## Episode 1: What a Gaussian splat scene is

**Goal**: know what the technique produces, what it's used for, and the words people use for it.

### The problem it solves

You walk around an object, a room or a street and take photos or a video. Later you want to look at the place on a screen from any position: walk through it, turn around, get closer. You also want it to look like a photo, not like a video game.

The hard part is the positions where you didn't take a photo. Producing a correct image for a new camera position, using only the photos you took, is called **novel view synthesis**. "Novel view" means a camera position that isn't one of the photos.

### What existed before

- **Photos and video**: you only get the positions where you held the camera.
- **3D models made by artists** (meshes of triangles with images painted on them, as in games): you can look from anywhere, but making them look like a photograph takes a lot of skilled work. Hair, fur, leaves, glass and shiny metal are especially hard.
- **Photogrammetry**: software builds a triangle mesh automatically from photos. It works well for solid, matte surfaces. Fuzzy, thin, transparent or shiny things come out lumpy or with holes.
- **NeRF** (Neural Radiance Fields, 2020): a neural network learns a function "at this point in space, seen from this direction, what color is there and how solid is it". It looks like a photo from new positions. But drawing one image asks the network hundreds of questions per pixel, so the first versions needed seconds or minutes per image, and training took hours to days.
- **3D Gaussian Splatting** (Kerbl, Kopanas, Leimkühler, Drettakis, "3D Gaussian Splatting for Real-Time Radiance Field Rendering", SIGGRAPH 2023): looks as good as NeRF, draws over 100 images per second at 1080p on a gaming GPU, and trains in tens of minutes. That combination is why it spread quickly.

### What the scene actually is

A Gaussian splat scene is a list of fuzzy, partly transparent, colored blobs placed in 3D space. A typical scene has between a few hundred thousand and a few million of them. Each blob stores:

```text
+----------+---------+---------------------------------------------------------------------+
| Property | Numbers | Meaning                                                             |
+==========+=========+=====================================================================+
| position | 3       | where its center is (x, y, z)                                       |
+----------+---------+---------------------------------------------------------------------+
| scale    | 3       | how far it extends along each of its three axes                     |
+----------+---------+---------------------------------------------------------------------+
| rotation | 4       | which way those axes point                                          |
+----------+---------+---------------------------------------------------------------------+
| opacity  | 1       | how solid it is at its center, from fully transparent to fully      |
|          |         | solid                                                               |
+----------+---------+---------------------------------------------------------------------+
| color    | 3 to 48 | its color, which can change with the direction you look from        |
+----------+---------+---------------------------------------------------------------------+
```

Scale plus rotation makes each blob an **ellipsoid**: a stretched sphere. It can be round, flat like a coin, or long like a needle. The blob is solid at the center and fades out toward its edges, following the bell curve. That bell curve is the **Gaussian function**, which is where the name comes from.

There are no surfaces, no triangles and no neural network. The list of blobs is the whole scene. A scene file is usually 50 to 500 MB, because each blob takes around 248 bytes and there are many of them.

### How an image is made

To draw the scene from a camera:

1. **Project** each blob onto the image. A 3D ellipsoid seen from a camera covers an elliptical patch of the image, solid in the middle and fading out. That flattened patch is a **splat**, as in paint splatted onto glass.
2. **Sort** the splats by distance from the camera.
3. **Blend** them, nearest first. Each splat covers part of what's behind it, according to its opacity.

GPUs are very good at drawing millions of small, soft, transparent shapes, so this is fast. That is the main reason it renders so much faster than NeRF.

### How the blobs get there

Nobody places the blobs by hand. They are learned from the photos:

1. Software works out where each photo was taken from (episode 2).
2. Start with rough blobs.
3. Draw the scene from the exact position of one of the photos.
4. Compare the drawing with the photo, pixel by pixel.
5. Nudge every blob's position, shape, color and opacity slightly in the direction that makes the drawing closer to the photo.
6. Repeat thousands of times, cycling through the photos. Along the way, add blobs where detail is missing and remove blobs that don't contribute.

Step 5 uses derivatives: for each number in each blob, how much would the difference to the photo change if that number changed a little? The math part of this course builds up to computing exactly that.

### What people use it for

- Capturing real places: property tours, museums, heritage sites, crime scene documentation, construction progress.
- Visual effects and virtual production: a captured location as a backdrop.
- Product views in online shops.
- Games, VR and AR: captured environments.
- The web: viewers run in browsers with WebGL or WebGPU, so a captured scene can be embedded in a page.

### What it's not good at

- **Editing**: there are no surfaces or objects, only blobs. Changing the lighting, moving a chair or adding physics is hard.
- **File size**: hundreds of MB before compression. Compressed formats (`.spz`, `.sog`) are around 10 times smaller.
- **Views far from the photos**: behind the object, under the table, or far away, where no photo saw the scene, you get blur, holes or stray blobs floating in the air (called **floaters**).

### The plan for this course

Part 2 teaches the math for each step above: positions and cameras (vectors, matrices, rotations, projection), the blob shape (Gaussians), blending, view-dependent color, and learning (derivatives and gradient descent). Part 3 has you look at real scenes and optionally make your own. Part 4 builds it all.

### Questions

1. A scene of a shiny car is captured. Why would a blob on the car's hood need a color that changes with the viewing direction?
2. Why do the splats have to be sorted by distance before blending?
3. Where in a captured scene would you expect it to look worst, and why?

<details>
<summary>Answers</summary>

1. A reflection moves when you move: from one side the hood reflects the sky, from another the ground. The scene has no real reflections, only blobs, so a blob on the hood must show sky-blue from some directions and darker colors from others.
2. Because a blob's share of the pixel depends on what's in front of it. A blob stores its opacity: the fraction it takes of the light that is *still left* when its turn comes, not a fixed share of the final color. Take a red and a blue blob, both 50% opaque, over a white background:

   ```text
   +---------------+----------------+------------+---------------------+----------------------+
   |               | Front blob     | Light left | Back blob           | Light left for the   |
   |               |                |            |                     | background           |
   +===============+================+============+=====================+======================+
   | Red in front  | red takes 50%  | 50%        | blue takes half of  | 25%                  |
   |               |                |            | that: 25%           |                      |
   +---------------+----------------+------------+---------------------+----------------------+
   | Blue in front | blue takes 50% | 50%        | red takes half of   | 25%                  |
   |               |                |            | that: 25%           |                      |
   +---------------+----------------+------------+---------------------+----------------------+
   ```

   The blobs are the same, but red's share is 50% in one case and 25% in the other. Once the shares are known, adding them up in any order gives the same color. Sorting is what gets the shares right: the program handles one blob at a time and tracks the light left at each pixel, so a blob handled too early takes light that a nearer blob should have taken.
3. Places few photos saw: behind objects, the sky, the floor right under the camera, far away. Training only checks the scene against the photos, so anything no photo constrained can be wrong without increasing the training error. Plain surfaces with no texture (white walls) are also hard, because the software that finds camera positions matches visible features between photos.

</details>

---

## Episode 2: From photos to a splat file

**Goal**: know each step between "I have photos" and "I have a scene file", and the words for each.

### The pipeline

```
photos ──► camera positions + sparse points ──► initial blobs ──► training loop ──► .ply file ──► viewer
            (Structure from Motion)                                 (30,000 steps)
```

**1. Capture.** 50 to 300 photos, or a video, moving around the subject. Neighboring photos should overlap a lot (each part of the scene visible in several photos). Things that move, change lighting, reflect like mirrors or are transparent all cause problems.

**2. Structure from Motion (SfM).** A program, usually **COLMAP**, finds distinctive small patches (corners, texture) in every photo and matches them across photos. From those matches it solves for:

- where each photo was taken from and which way the camera pointed (the **camera pose**, also called **extrinsics**),
- the lens: focal length and image center (the **intrinsics**),
- a 3D position for each matched patch. These form a **sparse point cloud**: tens of thousands of colored points on the visible surfaces.

"Structure" is the 3D points, "motion" is the camera moving between photos. Gaussian splatting needs the poses (to know where to render from during training) and uses the points as a starting point.

**3. Initialize.** One blob per SfM point: position at the point, color from the point, round, sized by the distance to its nearest neighbors, opacity 0.1.

**4. Train.** Repeat about 30,000 times:

- pick a photo,
- render the blobs from that photo's pose,
- measure the difference to the photo: the **loss**, one number,
- compute how the loss changes with every blob number: the **gradient**,
- move every number a small step to reduce the loss: **gradient descent**, done with an optimizer called **Adam**.

Every 100 steps, **densify**: where the gradient says blobs keep wanting to move, there is detail missing, so copy small blobs (**clone**) or cut large ones in two (**split**). Remove blobs that became nearly transparent (**prune**). Every 3,000 steps, set all opacities low (**opacity reset**) so useless blobs fade out and get pruned.

On a GPU this takes 10 to 40 minutes for a typical scene and ends with one to several million blobs.

**5. Export.** The blobs are saved as a `.ply` file: a short text header listing the properties, then the numbers in binary. Compressed alternatives are `.splat`, `.spz` and `.sog`.

**6. View.** A viewer sorts and draws the splats in real time, in a desktop app or a browser.

### Measuring quality

Training scores how close a render is to a photo. You'll see these terms:

- **MSE** (mean squared error): the average over all pixels and color channels of (rendered − photo)², with colors from 0 to 1. 0 is identical.
- **PSNR** (peak signal-to-noise ratio): 10 · log₁₀(1 / MSE), in decibels. Higher is better. Around 20 dB looks rough, 25–30 dB looks good, above 30 dB differences are hard to see. Every +10 dB is a 10 times smaller MSE.
- **L1**: the average absolute difference. The paper's loss is 0.8 · L1 + 0.2 · (1 − SSIM). **SSIM** compares local patterns (edges, texture) instead of single pixels. This course uses MSE because its derivative is simplest.

To check a trained scene honestly, you hold back some photos from training (**held-out** or **test views**) and measure PSNR on those. Scoring on the training photos rewards memorizing them.

### Questions

1. Why does training need the camera pose of every photo?
2. For a scene made by a computer (no real photos), you could start from random blobs instead of SfM points. Why is starting from SfM points better for real photos?
3. A blob keeps getting pushed back and forth during training, never settling. What might that say about the scene there, and why does densification look at exactly this?

<details>
<summary>Answers</summary>

1. The comparison only makes sense if the render shows the scene from the same position, direction and lens as the photo. If the pose is wrong, the render and photo disagree even when the blobs are perfect, and training would distort the scene to fit.
2. SfM points already sit on real surfaces with roughly the right colors, so training starts close to the answer. Real scenes are also large and open (sky, distant buildings). Random blobs in a huge volume waste most of their number in empty space and take far longer to find the surfaces.
3. One blob is trying to explain something it can't, for example two different colors or a fine edge. Moving left helps some photos and hurts others. That shows up as large position gradients, and densification uses large position gradients as the sign that one blob should become two.

</details>

---

# Part 2: The math

Each episode ends with exercises. Do them on paper; a calculator is fine. Answers are folded at the end of each episode. Part 4 turns these exercises into tests.

## Episode 3: Vectors

**Goal**: add, measure and compare positions and directions in 3D.

### Concepts

A **vector** is a list of numbers. In 3D it has three: `(x, y, z)`. We use vectors for two different things:

- a **point**: a position, like a blob's center `(1, 2, 0.5)`,
- a **direction** or **offset**: how to get from one point to another.

**Adding and subtracting** go number by number: `(1, 2, 3) + (10, 20, 30) = (11, 22, 33)`. The offset from point A to point B is `B − A`. Adding that offset to A gets you to B.

**Scaling** multiplies every number: `2 · (1, 2, 3) = (2, 4, 6)`. Same direction, twice as long.

**Length** comes from Pythagoras, used twice. First walk x and y on the floor, which covers a diagonal. Then go up by z, at a right angle to that diagonal:

```text
floor:   diagonal² = x² + y²
up:      length²   = diagonal² + z² = x² + y² + z²

|v| = √(x² + y² + z²)
```

**Normalizing** divides a vector by its length. The result has length 1 and is called a **unit vector**. It's a pure direction. The direction from a camera to a blob is `normalize(blob − camera)`.

**Dot product**: multiply matching numbers and add them up.

```text
a · b = aₓbₓ + a_yb_y + a_zb_z
```

A vector dotted with itself is its length squared: `a · a = aₓ² + a_y² + a_z² = |a|²`.

To see what it has to do with angles, compute the length of `a − b` in two ways.

With the dot product, multiplying out as with ordinary numbers:

```text
|a − b|² = (a − b) · (a − b) = |a|² + |b|² − 2 (a · b)
```

With a drawing: turn the page so `a` lies along the x axis, and call the angle between them θ. Then `a = (|a|, 0)` and `b = (|b| cos θ, |b| sin θ)`, and Pythagoras gives:

```text
|a − b|² = (|a| − |b| cos θ)² + (|b| sin θ)²
         = |a|² − 2 |a| |b| cos θ + |b|² (cos² θ + sin² θ)
         = |a|² + |b|² − 2 |a| |b| cos θ          because cos² θ + sin² θ = 1
```

Both are the same length, so the last terms must match:

```text
a · b = |a| |b| cos θ
```

What follows from that:

- If both are unit vectors, the lengths are 1 and only `a · b = cos θ` is left. That's the *cosine* of the angle, not the angle itself. To get the angle, undo the cosine: `θ = acos(a · b)`. For example, two identical directions give `a · b = 1`, and `acos(1) = 0°`.
- If only `u` is a unit vector, `a · u = |a| cos θ`. In the right triangle with `a` as its long side, that's the side lying along `u`: how far `a` reaches along `u`.
- Lengths are never negative, so the sign comes from `cos θ`: positive means less than 90° apart, 0 means perpendicular, negative means more than 90° apart.

**Cross product**: we want a vector `n` perpendicular to both `a` and `b`. Perpendicular means the dot product is 0, so that's two equations:

```text
aₓ nₓ + a_y n_y + a_z n_z = 0
bₓ nₓ + b_y n_y + b_z n_z = 0
```

Remove nₓ: multiply the first by bₓ, the second by aₓ, and subtract.

```text
(a_y bₓ − aₓ b_y) n_y + (a_z bₓ − aₓ b_z) n_z = 0
```

This holds if we pick `n_y = a_z bₓ − aₓ b_z` and `n_z = aₓ b_y − a_y bₓ`, because then the two parts cancel. Removing n_y in the same way gives `nₓ = a_y b_z − a_z b_y`. Together:

```text
a × b = (a_y b_z − a_z b_y,  a_z bₓ − aₓ b_z,  aₓ b_y − a_y bₓ)
```

Any multiple of this is perpendicular too. This one has length `|a| |b| sin θ`. Squaring and adding its three numbers, and rearranging, gives

```text
|a × b|² = |a|² |b|² − (a · b)²
         = |a|² |b|² − |a|² |b|² cos² θ
         = |a|² |b|² sin² θ
```

So the cross product of two parallel vectors has length 0: there's no single direction perpendicular to both.

Two directions are perpendicular to `a` and `b`, one opposite to the other. Trying `(1,0,0) × (0,1,0)` in the formula gives `(0,0,1)`, which is the one the right-hand rule picks: point your right hand's fingers along `a`, curl them toward `b`, and the thumb points along `a × b`. Swapping a and b flips every sign in the formula, so `b × a = −(a × b)`. We use the cross product to build a camera's axes from its viewing direction.

### Where this shows up

```text
+--------------------------------------------+---------------------------------------------+
| Where                                      | Operation                                   |
+============================================+=============================================+
| A blob's center is a point                 | none, it's just stored                      |
+--------------------------------------------+---------------------------------------------+
| The direction from the camera to a blob,   | subtract, then normalize                    |
| which picks its color (episode 10)         |                                             |
+--------------------------------------------+---------------------------------------------+
| Building the camera's right, down and      | cross product: given two directions, it     |
| forward axes, three perpendicular unit     | returns one perpendicular to both           |
| vectors (episode 6)                        |                                             |
+--------------------------------------------+---------------------------------------------+
| Finding how far right, down and forward of | dot product: take the offset from the       |
| the camera a blob is (episode 6)           | camera to the blob, and dot it with each    |
|                                            | axis                                        |
+--------------------------------------------+---------------------------------------------+
```

### Exercises

1. Length of `(2, 3, 6)`.
2. Normalize `(0, 3, 4)`.
3. Angle between `(1, 0, 0)` and `(1, 1, 0)`.
4. `(0, 1, 0) × (0, 0, 1)` and `(0, 0, 1) × (0, 1, 0)`.
5. A camera at `(0, 0, 5)` looks at the origin. What is the unit vector of its viewing direction?
6. How far does `(3, 4, 0)` reach along `(1, 0, 0)`? Along `normalize(1, 1, 0)`?

<details>
<summary>Answers</summary>

1. `√(4 + 9 + 36) = √49 = 7`.
2. Length 5, so `(0, 0.6, 0.8)`.
3. `cos θ = 1 / (1 · √2)`, so θ = 45°.
4. `(1·1 − 0·0, 0·0 − 0·1, 0·0 − 1·0) = (1, 0, 0)`, and the reverse order gives `(−1, 0, 0)`.
5. `origin − camera = (0, 0, −5)`, normalized `(0, 0, −1)`.
6. `3`. And `(3 + 4) / √2 ≈ 4.95`.

</details>

---

## Episode 4: Matrices

**Goal**: use a matrix as a transformation, combine transformations, and undo them.

### Concepts

A **matrix** is a grid of numbers. We mostly need 3×3 and 2×2. Write the entry in row r, column c as `M[r][c]`.

**Matrix times vector**: each output number is one row of the matrix dotted with the vector.

```
| 1 2 |   | 5 |   | 1·5 + 2·6 |   | 17 |
| 3 4 | · | 6 | = | 3·5 + 4·6 | = | 39 |
```

**A matrix is a transformation.** See what it does to the two axes:

```text
| 1 2 |   | 1 |   | 1·1 + 2·0 |   | 1 |
| 3 4 | · | 0 | = | 3·1 + 4·0 | = | 3 |     the first column

| 1 2 |   | 0 |   | 1·0 + 2·1 |   | 2 |
| 3 4 | · | 1 | = | 3·0 + 4·1 | = | 4 |     the second column
```

So the columns tell you where the axes go. Every other vector is a mix of the two axes, and it becomes the same mix of the columns: `(5, 6)` is 5 of the first axis and 6 of the second, so it lands on `5·(1, 3) + 6·(2, 4) = (17, 39)`, as above. A **scale matrix** has numbers only on the diagonal: `diag(2, 3)` stretches x by 2 and y by 3.

**Matrix times matrix** means doing one transformation after the other. We want a single matrix, written `A B`, that does B first and then A: `(A B) v = A (B v)`.

Its columns are where the axes end up. B sends the first axis to B's first column, and then A moves that, so the first column of `A B` is A times B's first column. The same goes for the other columns. And A times a vector is each row of A dotted with that vector, so:

```text
entry [r][c] of A B  =  row r of A  ·  column c of B
```

Order matters: in general `A B ≠ B A`. Scaling then rotating is different from rotating then scaling.

**Identity** `I` has 1s on the diagonal and 0 elsewhere. It changes nothing.

**Transpose** `Mᵀ` swaps rows and columns: `Mᵀ[r][c] = M[c][r]`. Each row becomes a column:

```text
M = | 1  2  3 |        Mᵀ = | 1  4 |
    | 4  5  6 |             | 2  5 |
                            | 3  6 |
```

`M[0][2] = 3` moved to `Mᵀ[2][0] = 3`, and the 2×3 matrix became 3×2.

**Transposing a product.** What is `(A B)ᵀ`, in terms of `Aᵀ` and `Bᵀ`? Follow one number:

```text
A = | 1  2 |    B = | 5  6 |    A B = | 19  22 |    (A B)ᵀ = | 19  43 |
    | 3  4 |        | 7  8 |          | 43  50 |             | 22  50 |
```

1. The 22 is the top row of A dotted with the right column of B: `(1, 2) · (6, 8) = 6 + 16`.
2. In `(A B)ᵀ` it sits at the bottom left. So whichever product gives `(A B)ᵀ`, its left matrix needs one of those two lists as its bottom row, and its right matrix needs the other as its left column.
3. `(6, 8)` was a column of B, so it's a row of `Bᵀ`, the bottom one. `(1, 2)` was a row of A, so it's a column of `Aᵀ`, the left one.

```text
Bᵀ = | 5  7 |                     Aᵀ = | 1  3 |
     | 6  8 |  ← bottom row            | 2  4 |
                                         ↑ left column
```

So `Bᵀ` goes on the left and `Aᵀ` on the right. The same happens to every other number, which gives the rule:

```text
(A B)ᵀ = Bᵀ Aᵀ

Bᵀ Aᵀ  = | 5  7 | | 1  3 |  =  | 19  43 |    same as (A B)ᵀ
         | 6  8 | | 2  4 |     | 22  50 |

Aᵀ Bᵀ  = | 1  3 | | 5  7 |  =  | 23  31 |    different
         | 2  4 | | 6  8 |     | 34  46 |
```

**Symmetric**: `M = Mᵀ`. The numbers match across the diagonal from top left to bottom right:

```text
symmetric          not symmetric
| 4  1 |           | 4  1 |
| 1  9 |           | 7  9 |
```

The matrices that describe blob shapes (covariances, episode 7) are symmetric. Their off-diagonal numbers say how much two axes vary together, and "x with y" is the same as "y with x".

**A matrix times its own transpose.** A column of `Aᵀ` is a row of A, so every entry of `A Aᵀ` is a row of A dotted with a row of A:

```text
A = | 1  2 |  ← row 1       A Aᵀ = | row1·row1   row1·row2 |  =  |  5  11 |
    | 3  4 |  ← row 2              | row2·row1   row2·row2 |     | 11  25 |
```

The two mirrored entries are the same dot product in the other order, so they're equal. That makes `A Aᵀ` symmetric for any A.

The transpose rule says the same. Transpose it, and see whether it changes:

```text
(A Aᵀ)ᵀ = (Aᵀ)ᵀ Aᵀ       the product rule, with Aᵀ in the place of B
        = A Aᵀ           transposing twice changes nothing
```

It came back unchanged, which is what symmetric means.

**2×2 determinant**: by what factor does a matrix scale areas? Take `[[a, b], [c, d]]` and the unit square, which has area 1. Its edges land on the columns `(a, c)` and `(b, d)`, so it becomes a parallelogram. Draw a box of width `a + b` and height `c + d` around it. The parts of the box outside the parallelogram are two triangles with sides a and c, two triangles with sides b and d, and two b by c rectangles:

```text
box                (a + b)(c + d) = ac + ad + bc + bd
triangles a, c     2 · ½ac = ac
triangles b, d     2 · ½bd = bd
rectangles         2bc

what's left        ac + ad + bc + bd − ac − bd − 2bc = ad − bc
```

So `det = a d − b c`. The drawing assumes positive numbers, but the formula works for all. A negative result means the shape was also mirrored. `det = 0` means the matrix squashes the plane flat onto a line (or a point), which can't be undone.

**2×2 inverse**: the matrix that undoes it, `M⁻¹ M = I`. Undoing means: given the output `(p, q)`, find the input `(x, y)`.

```text
a x + b y = p
c x + d y = q
```

To get x, multiply the first line by d, the second by b, and subtract, which removes y. To get y, multiply the second by a, the first by c, and subtract:

```text
(ad − bc) x =  d p − b q
(ad − bc) y = −c p + a q
```

Divide both by `ad − bc` and read off the numbers in front of p and q:

```
| a b |⁻¹       1     |  d  −b |
| c d |    = ───────── | −c   a |
              a d − b c
```

The division is by the determinant, so a matrix with `det = 0` has no inverse.

### Exercises

1. `[[1, 2], [3, 4]] · (2, −1)`.
2. With `A = [[1, 2], [0, 1]]` and `B = [[1, 0], [3, 1]]`, compute `A B` and `B A`.
3. Determinant and inverse of `[[4, 1], [2, 3]]`. Check by multiplying.
4. Where does `diag(2, 3)` send the unit square? What's its area afterward, and what's the determinant?
5. Verify `(A B)ᵀ = Bᵀ Aᵀ` for the matrices in exercise 2.

<details>
<summary>Answers</summary>

1. `(1·2 + 2·(−1), 3·2 + 4·(−1)) = (0, 2)`.
2. `A B = [[1·1 + 2·3, 1·0 + 2·1], [0·1 + 1·3, 0·0 + 1·1]] = [[7, 2], [3, 1]]`. `B A = [[1, 2], [3, 7]]`. Different.
3. `det = 12 − 2 = 10`. Inverse `= [[0.3, −0.1], [−0.2, 0.4]]`. Product: `[[4·0.3 + 1·(−0.2), 4·(−0.1) + 1·0.4], ...] = [[1, 0], [0, 1]]`.
4. To the rectangle with corners `(0,0), (2,0), (0,3), (2,3)`. Area 6, determinant `2·3 − 0 = 6`.
5. `(A B)ᵀ = [[7, 3], [2, 1]]`. `Bᵀ = [[1, 3], [0, 1]]`, `Aᵀ = [[1, 0], [2, 1]]`, `Bᵀ Aᵀ = [[1 + 6, 3], [2, 1]] = [[7, 3], [2, 1]]`.

</details>

---

## Episode 5: Rotations

**Goal**: rotate in 2D with trigonometry, in 3D with matrices, and store a 3D rotation in a way a learning algorithm can't break.

### 2D rotation

Rotating `(1, 0)` by angle θ counterclockwise gives `(cos θ, sin θ)`: that's the definition of cos and sin on the unit circle. The vector `(0, 1)` starts 90° further along, so it lands 90° further along too. Turning any `(x, y)` by 90° gives `(−y, x)`, so that's `(−sin θ, cos θ)`. The columns of a matrix are where the axes land:

```
R(θ) = | cos θ  −sin θ |
       | sin θ   cos θ |
```

A rotation doesn't change lengths or angles. The axes start with length 1 and perpendicular, so the columns have length 1 and are perpendicular too.

That tells us what `Rᵀ R` is. The rows of `Rᵀ` are the columns of R, so each entry is a column of R dotted with a column of R:

```text
Rᵀ R = | col1·col1   col1·col2 |  =  | 1  0 |  =  I
       | col2·col1   col2·col2 |     | 0  1 |
```

A unit vector dotted with itself is 1, and perpendicular vectors give 0. The inverse is whatever gives `I` when multiplied with R, so **the inverse of a rotation is its transpose**. For 2D, that means rotating back by θ is `R(−θ) = R(θ)ᵀ`.

And `det = cos θ · cos θ − (−sin θ) · sin θ = cos² θ + sin² θ = 1`: areas don't change.

### 3D rotation

Rotation around the z axis is the 2D rotation applied to x and y, leaving z alone:

```
| cos θ  −sin θ  0 |
| sin θ   cos θ  0 |
|   0       0    1 |
```

Any 3D rotation also keeps lengths and angles. So the argument above holds for it too: perpendicular unit columns, `Rᵀ R = I`, and `det = 1` (in 3D, the factor for volumes).

### Why scenes store quaternions

During training, every number gets nudged a little at every step. If a blob's rotation were stored as 9 matrix numbers, the nudged matrix would stop being a rotation: the columns would no longer be perpendicular, and the blob would get skewed.

A **quaternion** stores a rotation as 4 numbers `(w, x, y, z)`. For a rotation by angle θ around a unit axis `a`:

```
q = (cos(θ/2), sin(θ/2)·aₓ, sin(θ/2)·a_y, sin(θ/2)·a_z)
```

Its length is 1, because `a` has length 1:

```text
cos²(θ/2) + sin²(θ/2) · (aₓ² + a_y² + a_z²) = cos²(θ/2) + sin²(θ/2) = 1
```

It works in the other direction too. Take any 4 numbers of length 1. Then w is between −1 and 1, so there's an angle with `cos(θ/2) = w`. The length left over for `(x, y, z)` is `√(1 − w²) = sin(θ/2)`, and its direction is the axis. So **any 4 numbers, divided by their length, are a valid rotation** (except all zeros). Training can nudge them freely, and the renderer normalizes before use. The `.ply` file stores them unnormalized, `w` first (`rot_0` is w).

From a unit quaternion to a rotation matrix:

```
| 1 − 2(y² + z²)   2(xy − wz)       2(xz + wy)     |
| 2(xy + wz)       1 − 2(x² + z²)   2(yz − wx)     |
| 2(xz − wy)       2(yz + wx)       1 − 2(x² + y²) |
```

Two things you can read off this matrix. With `(1, 0, 0, 0)` every x, y, z term vanishes and `I` is left: no rotation. And every term multiplies two of the four numbers, so flipping all four signs changes nothing: `q` and `−q` give the same rotation.

<details>
<summary>Optional: where this matrix comes from</summary>

You can skip this. Nothing later depends on it, and you'll check the matrix numerically in episode 16.

**Step 1: rotate any vector `v` around a unit axis `a` by θ.** Split v into two parts. The part along the axis is `(a · v) a`, and it doesn't move. The rest, `v − (a · v) a`, is perpendicular to the axis and turns in a flat circle. A 2D rotation needs a second direction in that circle, at 90° to the first and equally long. That's `a × v`. So:

```text
v' = (a · v) a + cos θ · (v − (a · v) a) + sin θ · (a × v)
   = cos θ · v + sin θ · (a × v) + (1 − cos θ)(a · v) a
```

This is Rodrigues' formula.

**Step 2: put in the quaternion.** Write `w = cos(θ/2)` and `n = (x, y, z) = sin(θ/2) · a`. Use `sin θ = 2 sin(θ/2) cos(θ/2)` and `cos θ = 1 − 2 sin²(θ/2)`:

```text
v' = (1 − 2(x² + y² + z²)) v + 2w (n × v) + 2 (n · v) n
```

**Step 3: read off the columns.** The first column is where `(1, 0, 0)` goes. There, `n × v = (0, z, −y)` and `n · v = x`:

```text
first:   1 − 2(x² + y² + z²) + 2x² = 1 − 2(y² + z²)
second:  2wz + 2xy                 = 2(xy + wz)
third:   −2wy + 2xz                = 2(xz − wy)
```

`(0, 1, 0)` and `(0, 0, 1)` give the other two columns.

This takes the half angle `θ/2` as given. It comes from how quaternions are multiplied, which this course doesn't cover.

</details>

### Exercises

1. Rotate `(1, 0)` by 90° and by 30°.
2. Check `Rᵀ R = I` for θ = 30° (cos 30° ≈ 0.866, sin 30° = 0.5).
3. Write the quaternion for 90° around the z axis. Put it into the matrix formula. Where does `(1, 0, 0)` go?
4. Which rotation is `(2, 0, 0, 0)`? And `(0, 0, 0, 1)`?

<details>
<summary>Answers</summary>

1. `(0, 1)` and `(0.866, 0.5)`.
2. `Rᵀ R` top-left: `cos² + sin² = 1`; top-right: `cos·(−sin) + sin·cos = 0`. Same for the rest.
3. `q = (cos 45°, 0, 0, sin 45°) ≈ (0.7071, 0, 0, 0.7071)`. With `w = z = 0.7071`: `R[0][0] = 1 − 2·0.5 = 0`, `R[0][1] = −2·0.5 = −1`, `R[1][0] = 1`, `R[1][1] = 0`, `R[2][2] = 1`, everything else 0. `(1, 0, 0)` goes to `(0, 1, 0)`.
4. Normalized it's `(1, 0, 0, 0)`: no rotation. `(0, 0, 0, 1)` is `cos(θ/2) = 0`, so θ = 180°, around the z axis.

</details>

---

## Episode 6: Cameras

**Goal**: turn a 3D point into a pixel position, for a camera anywhere in the scene.

### Two coordinate systems

**World coordinates** are where the scene lives. **Camera coordinates** are measured from the camera: Gaussian splatting uses the same convention as COLMAP and OpenCV:

- origin at the camera,
- **+z points forward**, where the camera looks,
- **+x points right** in the image,
- **+y points down** in the image.

### From world to camera

A camera pose is a rotation `R` and a translation `t`:

```
point_from_camera = R · point_in_world + t
```

Both names are the same physical point, such as a blob's center. `point_in_world` is its position in world coordinates. `point_from_camera` is how far right, down and ahead of the camera it is. The camera's own position is called `eye`, and it's hidden inside `t`.

The same equation, in a form that's easier to read:

```
point_from_camera = R · (point_in_world − eye)
```

First subtract the eye, which gives the arrow from the camera to the point in world directions. Then `R` re-measures that arrow along the camera's own directions. Multiplying it out gives `R · point_in_world − R · eye`, so `t = −R · eye`. The code uses the `+ t` form because `t` is the same for every point and only has to be worked out once.

The rows of `R` are the camera's right, down and forward axes written in world coordinates. Multiplying by R takes the dot product with each, which gives "how far right", "how far down", "how far forward".

Camera files usually store one `R` and `t` per photo, worked out from the photos before training starts. They often don't store the eye. To find where a camera was, start from `t = −R · eye` and solve for `eye`:

```
t       = −R · eye
Rᵀ · t  = −Rᵀ · R · eye       multiply both sides by Rᵀ, on the left
Rᵀ · t  = −eye                Rᵀ · R = I, because R is a rotation
eye     = −Rᵀ · t             flip the sign on both sides
```

### One formula, two uses

There are four things to keep apart:

1. **`eye`**: where the camera is.
2. **`R`**: which way the camera is turned.
3. **`point_from_camera = R · (point_in_world − eye)`**: where a point is, measured from that camera. This works for any `R`, whether or not the camera is aimed at anything.
4. **Aiming**: choosing `R` so that one particular point, the target, comes out as `(0, 0, distance)`.

So `point_from_camera` is not the result of aiming. It's a measurement, and you can take it before or after you aim. Put a camera at `eye = (3, 0, 4)` and measure the point `(0, 0, 0)`. Both times, `point_in_world − eye` is `(−3, 0, −4)`.

Before aiming, say the camera faces along −z:

```
right   = (1, 0, 0)       x = right   · (−3, 0, −4) = −3
down    = (0, −1, 0)      y = down    · (−3, 0, −4) = 0
forward = (0, 0, −1)      z = forward · (−3, 0, −4) = 4

point_from_camera = (−3, 0, 4)       3 to the left, 4 ahead
```

Now turn the camera toward the point. The next section shows how to find these three rows:

```
right   = (0.8, 0, −0.6)      x = right   · (−3, 0, −4) = −2.4 + 2.4 = 0
down    = (0, −1, 0)          y = down    · (−3, 0, −4) = 0
forward = (−0.6, 0, −0.8)     z = forward · (−3, 0, −4) = 1.8 + 3.2 = 5

point_from_camera = (0, 0, 5)        straight ahead, 5 away
```

The point and the eye didn't move. Only `R` changed, so the measurement changed. The formula is the same, but it's used in two directions:

```text
+------------------+--------------------------------------------------------+-------------------+
| Use              | You have                                               | You work out      |
+==================+========================================================+===================+
| Measuring        | eye, R, any point                                      | point_from_camera |
+------------------+--------------------------------------------------------+-------------------+
| Aiming (look-at) | eye, target, and the result you want: (0, 0, distance) | R                 |
+------------------+--------------------------------------------------------+-------------------+
```

A camera has only one `R`, its current rotation. Aiming works out new rows and overwrites it. Measuring only reads it, and doesn't care how it was set: by look-at, from a camera file, or by hand.

> **Aiming happens once per camera, and the target is the only point in the scene it uses. After that, `R` is fixed and you measure every point in the scene with it. Only points straight ahead of the camera get x = 0 and y = 0.**

### Aiming a camera: look-at

To aim a camera at a point (**look-at**), start from the result we want. The target should be 0 to the right, 0 down, and some distance straight ahead:

```
R · (target − eye) = (0, 0, distance)
```

So we are looking for the `R` that makes the target's x and y zero, with z positive so the target is in front of the camera. x is `right · (target − eye)` and y is `down · (target − eye)`. A dot product is zero when the two arrows are perpendicular, so right and down both have to be perpendicular to the arrow from the eye to the target.

Many arrows are perpendicular to `target − eye`, one for each way you could roll the camera. To pick one, look-at takes a third input besides `eye` and `target`: **`up`**, a vector that says which direction is up in the world. You choose it, usually `(0, 1, 0)`, and use the same one for every camera in the scene. It's a direction, not a position, so it doesn't depend on where the camera is.

`up` is not the camera's own up. When the camera looks down at something, its own up tilts with it, but `up` stays `(0, 1, 0)`. It's only used to find `right`.

Now we can build the three rows of `R`:

1. **forward** has to point from the camera to the target. That arrow is `target − eye`, and normalizing makes it a unit vector.
2. **right** has to be at 90° to forward. It should also be level, so the picture isn't tilted, which means at 90° to the world's `up`. The cross product gives a vector perpendicular to both. Its length is less than 1 unless forward and up are perpendicular, so normalize it.
3. **down** has to be at 90° to both of those: another cross product. Forward and right are perpendicular unit vectors, so its length is already 1.

```
up      = (0, 1, 0)                  chosen by you: the world's up
forward = normalize(target − eye)
right   = normalize(forward × up)
down    = forward × right
R rows  = right, down, forward
t       = −R · eye
```

This puts the target in the center of the picture. With the earlier camera, `eye = (3, 0, 4)`, `target = (0, 0, 0)` and `up = (0, 1, 0)`, the recipe gives the three rows used above:

```
target − eye = (−3, 0, −4)                              length 5
forward      = (−3, 0, −4) / 5                        = (−0.6, 0, −0.8)
right        = normalize((−0.6, 0, −0.8) × (0, 1, 0)) = (0.8, 0, −0.6)
down         = (−0.6, 0, −0.8) × (0.8, 0, −0.6)       = (0, −1, 0)

target_from_camera = R · (target − eye)               = (0, 0, 5)
```

The target is still at `(0, 0, 0)` in the world. `(0, 0, 5)` is where it is measured from the camera: 0 right, 0 down, 5 ahead. z is the distance from the eye to the target. Other points generally get an x or y that isn't zero, and the next section turns those into a position in the picture.

x = 0 and y = 0 don't settle everything: you could roll the camera sideways and the target would stay in the center. Making `right` level, using `up`, picks the one roll where the picture is upright.

Two things can go wrong with `up`:

- **The render comes out upside down.** Scenes from different tools use different up directions, so flip `up`.
- **The camera looks straight up or straight down.** Then `forward` and `up` lie along the same line, their cross product is `(0, 0, 0)`, and there is no `right` to normalize. Pick a different `up` for that camera, such as `(0, 0, 1)`.

### From camera to pixels: the pinhole model

Draw the camera from the side. The camera is at the left, the image plane is at distance f, and a point is at distance z and height y. The line from the camera to the point crosses the image plane at height h:

```text
                                * point
                         .      |
                   .            | y
            * h                 |
camera------+-------------------+
     |--f---|
     |------------ z -----------|
```

The small triangle (sides f and h) and the big one (sides z and y) have the same angles, so their sides have the same ratio:

```text
h / f = y / z        so  h = f · y / z
```

Dividing by z is why farther things look smaller. The same drawing from above gives `f · x / z` for the horizontal direction. These are measured from the image center, and pixels are counted from the top left corner, so add the center's position `(c_x, c_y)`:

```
u = f_x · x / z + c_x
v = f_y · y / z + c_y
```

- `c_x`, `c_y` is the **principal point**, usually the image center.
- `f_x`, `f_y` are the **focal length in pixels**. To get it from the vertical field of view (the angle from the top edge of the image to the bottom edge), look at the top edge in the same drawing. It's `height / 2` from the center, and the line to it makes an angle of half the field of view. In that right triangle:

```text
tan(fov_y / 2) = (height / 2) / f_y        so  f_y = (height / 2) / tan(fov_y / 2)
```

These four numbers are the **intrinsics**. `R` and `t` are the **extrinsics**. A point with `z ≤ 0` is behind the camera. Renderers skip anything closer than a small distance (0.2 in the original code).

Graphics libraries often combine all of this into one 4×4 matrix using **homogeneous coordinates** (adding a fourth number, 1, to each point). This course keeps the steps separate.

### Exercises

1. A camera at `(0, 0, 5)` looks at the origin with `up = (0, 1, 0)`. Compute forward, right, down, `R` and `t`.
2. With that camera, image 64×48, vertical field of view 60°: compute `f_y`. Where does the origin land? Where does `(0, 1, 0)`, and is that above or below the center in the image?
3. A point at camera coordinates `(0, 2.887, 5)` with the same camera: which pixel row?
4. Two identical balls, one at distance 2 and one at distance 4. How do their sizes in the image compare?

<details>
<summary>Answers</summary>

1. forward `(0, 0, −1)`. right `= (0,0,−1) × (0,1,0) = (0·0 − (−1)·1, (−1)·0 − 0·0, 0·1 − 0·0) = (1, 0, 0)`. down `= (0,0,−1) × (1,0,0) = (0, −1, 0)`. `R` rows: `(1,0,0), (0,−1,0), (0,0,−1)`. `t = −R·(0,0,5) = −(0, 0, −5) = (0, 0, 5)`.
2. `f_y = 24 / tan 30° ≈ 41.57`. The origin: `point_from_camera = (0, 0, 5)`, lands at `(32, 24)`, the center. `(0, 1, 0)`: `point_from_camera = (0, −1, 0) + (0, 0, 5) = (0, −1, 5)`, `v = 41.57 · (−0.2) + 24 ≈ 15.7`: above the center, as world "up" should be.
3. `v = 41.57 · 2.887 / 5 + 24 ≈ 48`: the bottom edge. `2.887 = 5 · tan 30°`, exactly half the field of view.
4. The nearer one is twice as big (in width and height), since size divides by z.

</details>

### More exercises: measuring

Exercises 5 to 19 are about keeping `eye`, `R`, `t`, `up` and `point_from_camera` apart. Use paper, and try each group before opening its answers. Say the result in words too, such as "5 left, 10 ahead".

5. On a flat sheet of paper, a camera has `eye = (2, 1)`, `right = (0.6, −0.8)` and `forward = (0.8, 0.6)`. Measure the point `(7, 11)` with `R · (point_in_world − eye)`. Then compute `t`, and measure the point again with `R · point_in_world + t`.
6. Same camera, the other way around. Which world point measures `(0, 5)`? Which one measures `(3, −1)`, and can the camera see it?
7. A camera file gives `t = (2, 1, 6)` and an `R` with rows `(0, 0, −1)`, `(0, −1, 0)`, `(−1, 0, 0)`. Which world direction does the camera face? Where is the eye? And where does the world's origin `(0, 0, 0)` measure? The last one needs no calculation.

<details>
<summary>Answers 5 to 7</summary>

5. `point_in_world − eye = (5, 10)`. Right: `0.6·5 − 0.8·10 = −5`. Forward: `0.8·5 + 0.6·10 = 10`. So `(−5, 10)`: 5 left, 10 ahead. `R · eye = (0.6·2 − 0.8·1, 0.8·2 + 0.6·1) = (0.4, 2.2)`, so `t = (−0.4, −2.2)`. Again: `R · (7, 11) = (−4.6, 12.2)`, and adding `t` gives `(−5, 10)`.
6. Start at the eye and walk along the camera's own axes. `(0, 5)` is `eye + 5 · forward = (2, 1) + (4, 3) = (6, 4)`. `(3, −1)` is `eye + 3 · right − 1 · forward = (2, 1) + (1.8, −2.4) − (0.8, 0.6) = (3, −2)`. The camera can't see that one: −1 ahead means it's behind the camera.
7. Forward is the third row, `(−1, 0, 0)`, so it faces along −x. `eye = −Rᵀ · t`, and the columns of `Rᵀ` are the rows of `R`: `eye = −(2·(0, 0, −1) + 1·(0, −1, 0) + 6·(−1, 0, 0)) = (6, 1, 2)`. The origin measures `R · (0, 0, 0) + t = t = (2, 1, 6)`. That is what `t` means: where the world's origin is, measured from the camera.

</details>

### More exercises: aiming

Use `up = (0, 1, 0)` unless the exercise says otherwise.

8. A camera at `(1, 2, 2)` is aimed at `(3, 5, 8)`. Where does the target measure? Don't compute `R`.
9. A camera at `(−4, 1, 3)` is aimed at `(0, 1, 0)`. Compute forward, right, down and `t`. Measure the target to check yourself, then measure the point `(3, 3, 4)`.
10. A camera at `(0, 4, 3)` looks down at the origin. Compute forward, right and down. What is the length of `forward × up` before you normalize it? What is the camera's own up, and how is it different from `up`?
11. Take the camera from exercise 10, but use the world's down, `(0, −1, 0)`, as the second row of `R`. Where does the target measure now? What went wrong?
12. Take the camera from exercise 9. Move the eye to `(−4, 1, 8)` without aiming again. Which of these change: `eye`, `R`, `t`, where the target measures? Compute the ones that do. Then aim again. Where does the target measure now?
13. A camera at `(0, 6, 0)` looks at the origin. Show what goes wrong with `up = (0, 1, 0)`. Then use `up = (0, 0, 1)` and compute the three axes. Which world direction is at the top of the picture?

<details>
<summary>Answers 8 to 13</summary>

8. `(0, 0, 7)`. An aimed camera always measures its target at `(0, 0, distance)`, and `target − eye = (2, 3, 6)` has length `√(4 + 9 + 36) = 7`.
9. `target − eye = (4, 0, −3)`, length 5, so forward `= (0.8, 0, −0.6)`. `forward × up = (0.6, 0, 0.8)`, already length 1, so that is right. Down `= forward × right = (0, −1, 0)`. `R · eye = (0, −1, −5)`, so `t = (0, 1, 5)`. The target: `R · (0, 1, 0) + t = (0, −1, 0) + (0, 1, 5) = (0, 0, 5)`. The point: `(3, 3, 4) − eye = (7, 2, 1)`, which gives `(4.2 + 0.8, −2, 5.6 − 0.6) = (5, −2, 5)`: 5 right, 2 up, 5 ahead.
10. `target − eye = (0, −4, −3)`, so forward `= (0, −0.8, −0.6)`. `forward × up = (0.6, 0, 0)`, length 0.6, so right `= (1, 0, 0)`. Down `= forward × right = (0, −0.6, 0.8)`. The camera's own up is `−down = (0, 0.6, −0.8)`: it tilts with the camera, while `up` stays `(0, 1, 0)`.
11. x and z stay 0 and 5, but y `= (0, −1, 0) · (0, −4, −3) = 4`. The target measures `(0, 4, 5)`, not `(0, 0, 5)`. The world's down isn't perpendicular to forward when the camera is tilted, so y doesn't come out as zero. That's why down is computed from forward and right.
12. Everything except `R` changes. `R · eye = (−2.4 + 6.4, −1, −3.2 − 4.8) = (4, −1, −8)`, so `t = (−4, 1, 8)`. `target − eye = (4, 0, −8)` measures `(2.4 − 6.4, 0, 3.2 + 4.8) = (−4, 0, 8)`: 4 left, 8 ahead. After aiming again, `R` is overwritten and the target measures `(0, 0, √80) ≈ (0, 0, 8.94)`.
13. Forward `= (0, −1, 0)`, and `forward × (0, 1, 0) = (0, 0, 0)`: there is nothing to normalize. With `up = (0, 0, 1)`: right `= (−1, 0, 0)` and down `= forward × right = (0, 0, −1)`. The top of the picture is `−down = (0, 0, 1)`, the `up` you chose.

</details>

### More exercises: true or false, and find the bug

14. True or false? Give a reason for each.
    - a. `point_from_camera` only means something after look-at has run.
    - b. Two cameras with the same `R` always measure a point at the same place.
    - c. After aiming, every point in front of the camera has x = 0 and y = 0.
    - d. `up` is one of the rows of `R`.
    - e. If you move the eye and keep `R`, then `t` changes.
    - f. 200 photos of one scene give 200 pairs of `R` and `t`, and 200 sets of 3D points.
15. Someone writes `right = normalize(cross(up, forward))` and leaves the rest of look-at as it was. Does the target still land in the center? What does the picture look like?
16. Someone writes `t = −eye`, forgetting `R`. With the camera from exercise 9, where does the target measure? For which `R` would this bug go unnoticed?

<details>
<summary>Answers 14 to 16</summary>

14. Reasons:
    - a. False. It's a measurement, and it works for any `R`.
    - b. False. They face the same way, but the eyes can be in different places, and `point_in_world − eye` depends on the eye.
    - c. False. Only points straight ahead do, on the line through the eye and the target.
    - d. False. `up` is an input that helps find right. The rows are right, down and forward.
    - e. True. `t = −R · eye`, so a new eye gives a new `t`.
    - f. False. There are 200 pairs of `R` and `t`, but one set of points, shared by all the photos.
15. Swapping the two sides of a cross product flips the result, so right becomes left. Down `= forward × right` then flips as well and becomes up. The target still lands in the center, because both are still perpendicular to forward. The picture is turned by 180°: upside down, with left and right swapped too. So a centered target doesn't prove that the camera is correct.
16. `R · (0, 1, 0) + (4, −1, −3) = (0, −1, 0) + (4, −1, −3) = (4, −2, −3)`, which is behind the camera. It should be `(0, 0, 5)`. With `R` equal to the identity matrix, `−R · eye` is `−eye`, so the bug doesn't show. Test a camera with a rotated one.

</details>

### More exercises: all the way to a pixel

17. The image plane is at `f = 2` and reaches from −1.5 to 1.5. A point has y = 3 and z = 6. Find h. Then find it again with f doubled, and with z doubled instead. In which of the three cases is the point inside the picture?
18. The camera from exercise 9 makes a 640×480 image with `f_x = f_y = 100`. At which pixel does the target land? And the point `(3, 3, 4)`?
19. Close the book. Starting from only `R · (target − eye) = (0, 0, distance)`, write down look-at on paper, with a reason for every line. Then write it as a TypeScript function that returns `R` and `t`, and run it on the camera from exercise 10.

<details>
<summary>Answers 17 to 19</summary>

17. `h = f · y / z = 2 · 3 / 6 = 1`: inside. With f = 4, `h = 2`: outside, because zooming in pushed it past the edge. With z = 12, `h = 0.5`: inside, and closer to the center.
18. The center of the image is `(320, 240)`, and the target measures `(0, 0, 5)`, so it lands exactly there. The point measures `(5, −2, 5)`: `u = 100 · 5 / 5 + 320 = 420` and `v = 100 · (−2) / 5 + 240 = 200`. That is right of the center and above it.
19. The reasons to have on paper: z must be the full distance, so forward is `target − eye`, normalized. x and y must be zero, so right and down are perpendicular to forward. Many directions are, so `up` picks the level one: right `= normalize(forward × up)`. Down `= forward × right` is perpendicular to both. `t = −R · eye`, from multiplying out `R · (point_in_world − eye)`. For exercise 10, `R` has the rows `(1, 0, 0)`, `(0, −0.6, 0.8)`, `(0, −0.8, −0.6)`, and `t = (0, 0, 5)`.

</details>

---

## Episode 7: The Gaussian function

**Goal**: describe a soft elliptical blob with a formula, and find how far it extends.

### 1D

We want a function that is 1 at the center, falls off the same way on both sides, and fades to 0 without a sharp edge. `x²` is the same on both sides and grows outward, and `exp(−something)` is 1 at 0 and fades toward 0 as the something grows. Put together that's `exp(−x²)`. To control the width, divide x by a size σ, and by convention add a factor ½:

```
g(x) = exp(−½ (x/σ)²) = exp(−x² / (2σ²))
```

**σ** (sigma) is called the standard deviation. At different distances:

```text
+----+------------------+
| x  | g(x)             |
+====+==================+
| 0  | 1                |
| σ  | e^(−1/2) ≈ 0.61  |
| 2σ | e^(−2) ≈ 0.14    |
| 3σ | e^(−4.5) ≈ 0.011 |
+----+------------------+
```

Beyond 3σ it's about 1% and renderers ignore it. **σ²** is the **variance**. Centered at μ: `exp(−(x − μ)² / (2σ²))`.

Statistics books divide by `σ√(2π)` so the area under the curve is 1. Splatting doesn't: the peak is 1 and gets multiplied by the blob's opacity.

### 2D, round and stretched

Write `(dx, dy)` for the offset from the center.

Round: use the distance from the center in place of x. By Pythagoras its square is `dx² + dy²`, so `exp(−(dx² + dy²) / (2σ²))`.

Stretched along the axes: give each axis its own σ: `exp(−½ (dx²/σₓ² + dy²/σ_y²))`. Points with the same value form ellipses, wider in the direction with the bigger σ.

Rotated by θ: rotate the offset back into the blob's own axes first, then use the stretched formula.

### The matrix form

The rotated case can be written with one matrix. Call the offset `d = (dx, dy)`. Rotating it back is multiplying by the inverse of `R = R(θ)`, which is `Rᵀ`. So in the blob's own axes the offset is `e = Rᵀ d`, and the stretched formula needs `eₓ²/σₓ² + e_y²/σ_y²`. As a matrix product, with `D = diag(1/σₓ², 1/σ_y²)`:

```text
eₓ²/σₓ² + e_y²/σ_y² = eᵀ D e
                    = (Rᵀ d)ᵀ D (Rᵀ d)
                    = dᵀ (R D Rᵀ) d            because (Rᵀ d)ᵀ = dᵀ R
```

(`eᵀ` is e written as a row, so `eᵀ D e` is e dotted with `D e`.)

So everything about the blob's shape is in the matrix `R D Rᵀ`. The 3DGS code calls it the **conic**. Its inverse is called the **covariance matrix**, Σ:

```text
conic = Σ⁻¹ = R · diag(1/σₓ², 1/σ_y²) · Rᵀ
        Σ   = R · diag(σₓ², σ_y²) · Rᵀ
```

To check that these undo each other, multiply them. In the middle `Rᵀ R = I` disappears, the two diagonal matrices cancel, and `R Rᵀ = I` is left. Both are symmetric.

With that, round, stretched and rotated blobs are all one formula:

```
g(d) = exp(−½ · dᵀ Σ⁻¹ d)
```

**Written out in numbers.** Call the conic's entries `[[A, B], [B, C]]`. Then

```text
dᵀ · conic · d = dx (A dx + B dy) + dy (B dx + C dy)
               = A dx² + 2B dx dy + C dy²
```

Multiply by −½ to get the exponent ("power" in the code):

```
power = −½ (A dx² + C dy²) − B dx dy
```

To get A, B and C, multiply out `R D Rᵀ` with `u = 1/σₓ²`, `v = 1/σ_y²`, `c = cos θ`, `s = sin θ`:

```text
R D Rᵀ = | c  −s | | u  0 | |  c  s |  =  | u c  −v s | |  c  s |
         | s   c | | 0  v | | −s  c |     | u s   v c | | −s  c |
```

```
A = u c² + v s²
B = (u − v) s c
C = u s² + v c²
```

Episode 19 takes derivatives of these.

### Going backward: how big is a given Σ?

The projection step (episode 8) produces a Σ directly, not σₓ, σ_y and θ. To size the splat we need its longest axis, which means finding σₓ² and σ_y² from the entries of Σ.

Look at what `Σ = R · diag(σₓ², σ_y²) · Rᵀ` does to the blob's own x axis, which is the first column of R. `Rᵀ` turns it back to `(1, 0)`, the diagonal matrix multiplies it by σₓ², and R turns it forward again. So Σ only stretches it, by σₓ²:

```text
Σ · axis = λ · axis        with λ = σₓ²
```

The other axis does the same with σ_y². A factor λ like this is called an **eigenvalue** of the matrix, and the direction an **eigenvector**. So the variances we want are the eigenvalues of Σ.

To find them for `Σ = [[a, b], [b, c]]`, move everything to one side: `(Σ − λ I) · axis = 0`. The matrix `Σ − λ I` sends a nonzero vector to 0, so it squashes the plane flat, and its determinant is 0:

```text
(a − λ)(c − λ) − b² = 0
λ² − (a + c) λ + (ac − b²) = 0
λ² − 2 mid λ + det = 0               with mid = (a + c) / 2,  det = ac − b²
```

The quadratic formula gives both:

```
λ = mid ± √(mid² − det)
```

The longest axis has σ = √λ_max, so the splat's radius is about `3 √λ_max`.

Not every symmetric matrix is a valid covariance: both eigenvalues are variances, so they must be positive. From the formula, the two eigenvalues multiply to `det` and add up to `a + c`. They have the same sign when `det > 0`, and that sign is positive when `a + c > 0`. If `det > 0` then `ac > b² ≥ 0`, so a and c have the same sign and checking a is enough: `a > 0` and `det > 0`.

### Exercises

1. A splat has opacity 0.8 and σ = 2 pixels. How opaque is it 4 pixels from its center?
2. σₓ = 3, σ_y = 1, θ = 0. Write Σ and the conic. Same with θ = 90°.
3. Eigenvalues of `Σ = [[5, 2], [2, 2]]`. Lengths of the axes (σ)? Radius at 3σ?
4. Can `[[1, 2], [2, 1]]` be a covariance?

<details>
<summary>Answers</summary>

1. 4 px is 2σ: `0.8 · e^(−2) ≈ 0.11`.
2. θ = 0: `Σ = diag(9, 1)`, conic `diag(1/9, 1)`. θ = 90°: the axes swap, `Σ = diag(1, 9)`, conic `diag(1, 1/9)`. Check with the formulas: `c = 0, s = 1`, so `A = v = 1`, `B = 0`, `C = u = 1/9`.
3. `mid = 3.5`, `det = 10 − 4 = 6`, `√(12.25 − 6) = 2.5`, so `λ = 6` and `1`. Axes `√6 ≈ 2.45` and 1. Radius ≈ 7.35 pixels.
4. `det = 1 − 4 = −3 < 0`: one eigenvalue is negative. No.

</details>

---

## Episode 8: 3D Gaussians and how they look on screen

**Goal**: build a 3D blob's covariance from its scale and rotation, and compute the 2D covariance of its splat on screen.

### The 3D covariance

Same as in 2D, with three axes: `Σ = R · diag(s₁², s₂², s₃²) · Rᵀ`, with R from the quaternion.

Write `S = diag(s₁, s₂, s₃)`. Multiplying a diagonal matrix by itself squares its numbers, and a diagonal matrix is its own transpose, so the middle part is `S Sᵀ`:

```
Σ = R S Sᵀ Rᵀ
```

Now group it in two halves. By the transpose rule, `Sᵀ Rᵀ = (R S)ᵀ`. So with `M = R S`:

```text
Σ = (R S)(R S)ᵀ = M Mᵀ
```

M has a meaning of its own: it turns a round blob of size 1 into this one, by stretching with S and then rotating with R. So the covariance of a round blob transformed by M is `M Mᵀ`.

Why store scale and rotation instead of the 6 independent numbers of Σ? Because any scale and rotation give a valid Σ, whatever training does to them. Scales are stored as logarithms and passed through `exp`, so they stay positive too.

### Transforming a Gaussian

Move every point by a matrix, `p' = A p`. What is the new covariance?

The blob was a round one transformed by M. Now it's transformed by M and then by A, which is the single matrix `A M`. So:

```text
Σ' = (A M)(A M)ᵀ
   = A M Mᵀ Aᵀ           transpose rule
   = A Σ Aᵀ              because M Mᵀ = Σ
```

```
Σ' = A Σ Aᵀ
```

In 1D this says: multiplying every x by a multiplies the spread σ by a, so the variance by a².

World to camera is `point_from_camera = W p + t` (W is the camera's R). The shift t moves the blob without changing its shape, so `Σ_cam = W Σ Wᵀ`.

### Projection isn't a matrix, so approximate it with one

Perspective divides by z, which no matrix does. A Gaussian pushed through it isn't exactly a Gaussian anymore. EWA splatting (Zwicker, Pfister, van Baar, Gross, "EWA Volume Splatting", 2001) solves this by replacing the projection, near the blob's center, with its best linear approximation. In 1D that's the tangent line: near x₀, `f(x) ≈ f(x₀) + f′(x₀) · (x − x₀)`. In several dimensions it's the **Jacobian**.

**Partial derivatives.** For a function of several variables, the partial derivative with respect to one of them treats the others as constants. For `u(x, y, z) = f_x · x / z`:

- `∂u/∂x = f_x / z` (z is a constant, so this is `k·x` with `k = f_x / z`, and its derivative is k),
- `∂u/∂y = 0`,
- `∂u/∂z = −f_x · x / z²` (x is a constant, and `d(1/z)/dz = −1/z²`).

**The Jacobian** collects all the partial derivatives of the outputs `(u, v)` with respect to the inputs `(x, y, z)`, one row per output:

```
J = | f_x/z    0      −f_x·x/z² |
    |   0    f_y/z    −f_y·y/z² |
```

It means: move a tiny bit `(dx, dy, dz)` away from the blob's center, and the pixel moves by about `J · (dx, dy, dz)`.

Putting it together: an offset from the blob's center is first multiplied by W (world to camera), then by J (camera to pixels). That's the single matrix `J W`, so use the rule above with `A = J W`:

```text
Σ_2D = (J W) Σ (J W)ᵀ
```

```
Σ_2D = J W Σ Wᵀ Jᵀ
```

J is 2×3, so the result is 2×2. The code uses a 3×3 J with a zero third row and keeps the top-left 2×2 of the result, which is the same thing.

Two more steps from the original code:

- **Low-pass filter**: add 0.3 to both diagonal entries of Σ_2D. A splat smaller than a pixel could fall between pixel centers and flicker or vanish; this keeps every splat at least about half a pixel wide.
- The splat's **center** is the blob's center projected as a point (episode 6).

### Worked example

A round blob, `Σ = s² I`, straight ahead at depth z (camera coordinates x = y = 0). Since `W Wᵀ = I`, `W Σ Wᵀ = s² I`. With x = y = 0, J has `f/z` on the diagonal and zeros in the third column. So `Σ_2D = (f s / z)² I`: a round splat with σ = `f s / z` pixels, the same as projecting a length s at distance z with the pinhole formula.

### Exercises

1. Compute J at camera coordinates `(1, 0, 4)` with `f_x = f_y = 100`.
2. A blob with scales `(0.5, 0.1, 0.1)`, not rotated, straight ahead at depth 5, camera looking along the blob's z axis (W = I), f = 100. What are σ along x and y on screen, before and after the low-pass filter?
3. What happens to the splat's size if the blob moves twice as far away?
4. Why can't the code project the 3D covariance by projecting a few points on the ellipsoid's surface and fitting an ellipse? (Think about cost and about what training needs.)

<details>
<summary>Answers</summary>

1. `[[25, 0, −6.25], [0, 25, 0]]`: `100/4 = 25`, `−100·1/16 = −6.25`, `−100·0/16 = 0`.
2. `Σ = diag(0.25, 0.01, 0.01)`. J at (0, 0, 5): `diag(20, 20)` on the first two columns. `Σ_2D = diag(400 · 0.25, 400 · 0.01) = diag(100, 4)`: σ = 10 and 2 pixels. After adding 0.3: `diag(100.3, 4.3)`, σ ≈ 10.01 and 2.07.
3. J halves, Σ_2D becomes a quarter, σ halves: half as wide on screen.
4. It would be slower (several points per blob, millions of blobs, every frame), and it gives no clean formula to take derivatives of. Training needs the derivative of the splat's shape with respect to the blob's scale, rotation and position, and `J W Σ Wᵀ Jᵀ` is a short chain of matrix products with simple derivatives (episode 12).

</details>

---

## Episode 9: Blending

**Goal**: combine overlapping transparent splats into one pixel color.

### Concepts

At pixel p, a splat contributes with

```
α = opacity · g(p − center)
```

The original code caps α at 0.99, so nothing is completely solid (this keeps later divisions safe), and skips any α below 1/255, which can't change an 8-bit pixel.

Sort the splats by depth (the z of their center in camera coordinates) and walk them nearest first. A splat with opacity α covers a fraction α of what's behind it and lets `1 − α` through. Keep a **transmittance** T: the fraction of light from behind that still gets through everything so far. It starts at 1, and each splat multiplies it by its `1 − α`. A splat's color reaches you only through the splats in front of it, so it counts for `α · T`.

```
color = 0, T = 1
for each splat, nearest first:
  color += c · α · T
  T     *= (1 − α)
color += T · background
```

As a formula: `C = Σᵢ cᵢ αᵢ Tᵢ + T_final · background`, with `Tᵢ = (1 − α₁)(1 − α₂)···(1 − αᵢ₋₁)`.

Going front to back means you can stop once T is tiny: the original code stops at T < 0.0001.

This is the same "over" compositing that image editors and CSS opacity use. You can also go back to front with `C = c·α + (1 − α)·C_behind`. For two splats, put the back one's result into the front one:

```text
C = c₁α₁ + (1 − α₁) · (c₂α₂ + (1 − α₂) · background)
  = c₁α₁ + (1 − α₁) c₂α₂ + (1 − α₁)(1 − α₂) · background
```

Those are exactly `α₁T₁`, `α₂T₂` and `T_final` from the formula above, so the result is the same.

Sorting by the center's depth is an approximation: two large splats that cut through each other are always drawn one entirely in front of the other. When the camera moves and their order flips, you can sometimes see a sudden change ("popping").

### Exercises

1. Red `(1, 0, 0)` with α = 0.5 in front of blue `(0, 0, 1)` with α = 0.5, white background. Final color? What fraction of the background shows?
2. Swap them. Final color?
3. Three splats with α = 0.9 each. What is T after each one?
4. Check exercise 1 back to front with `C = c·α + (1 − α)·C_behind`.

<details>
<summary>Answers</summary>

1. Red adds `0.5 · 1 · (1,0,0) = (0.5, 0, 0)`, T = 0.5. Blue adds `(0,0,1) · 0.5 · 0.5 = (0, 0, 0.25)`, T = 0.25. Background adds `(0.25, 0.25, 0.25)`. Total `(0.75, 0.25, 0.5)`. A quarter of the background shows.
2. `(0.25, 0.25, 0.75)`: order matters.
3. 0.1, 0.01, 0.001.
4. Blue over white: `0.5·(0,0,1) + 0.5·(1,1,1) = (0.5, 0.5, 1)`. Red over that: `0.5·(1,0,0) + 0.5·(0.5, 0.5, 1) = (0.75, 0.25, 0.5)`. Same.

</details>

---

## Episode 10: Color that depends on direction

**Goal**: compute a blob's color for a given viewing direction from its stored coefficients.

### Concepts

Shiny and reflective surfaces look different from different angles. Each blob therefore stores color as a function of the viewing direction `d`, the unit vector from the camera to the blob's center.

The function is a sum of fixed **basis functions** of the direction, each multiplied by a stored coefficient, separately for red, green and blue. It's like approximating a function with a polynomial `a + b·x + c·x²`: the shapes are fixed and only the coefficients are learned. The functions used are **spherical harmonics**, ordered by **degree**:

```text
+--------+------------------------------------+-------+----------------------------------+
| Degree | Functions added                    | Total | What they can express            |
+========+====================================+=======+==================================+
| 0      | 1 constant                         | 1     | same color from everywhere       |
| 1      | 3: proportional to x, y, z         | 4     | one side brighter than the other |
| 2      | 5: products like xy, 2z² − x² − y² | 9     | finer variation                  |
| 3      | 7: cubic terms                     | 16    | highlights that change quickly   |
+--------+------------------------------------+-------+----------------------------------+
```

With degree 3 and three colors that's 48 numbers per blob. In the `.ply` file, `f_dc_0..2` are the degree-0 coefficients and `f_rest_0..44` the other 45.

The formula, as in the original code (`(x, y, z)` is `d`):

```
color = 0.5 + C0·sh₀
            − C1·y·sh₁ + C1·z·sh₂ − C1·x·sh₃
            + (degree 2 and 3 terms)
color = max(color, 0)

C0 = 0.28209479177387814
C1 = 0.4886025119029199
```

**Where C0 and C1 come from.** Spherical harmonics are scaled by convention so that the square of each function, summed over the whole unit sphere, is 1. The sphere has area 4π.

```text
Degree 0 is a constant:    C0² · 4π = 1               so  C0 = √(1 / 4π) ≈ 0.2821
Degree 1 is C1 · y:        C1² · (average y²) · 4π = 1
                           C1² · (1/3) · 4π = 1       so  C1 = √(3 / 4π) ≈ 0.4886
```

The average of y² is 1/3 because `x² + y² + z² = 1` everywhere on the sphere and the three axes are equivalent. The minus signs are part of the same convention, and have no effect on what can be learned, since the coefficients can be negative.

The `0.5` means stored zeros give middle gray. With degree 0 only, `c = 0.5 + C0 · sh₀`. Solve for sh₀ to store an RGB color `c`: `sh₀ = (c − 0.5) / C0`. Episode 21 lists the degree 2 and 3 terms.

Training starts with degree 0 and adds a degree every 1000 steps, so the broad color settles before the direction-dependent detail. This course's trainer uses degree 0 only; its viewer handles all four degrees.

### Exercises

1. What `f_dc` values store pure red `(1, 0, 0)` with no higher degrees?
2. With only degree 0, does the color change when you walk around the blob?
3. A blob has red `sh₃ = 0.5` and nothing else besides degree 0 = 0. Its red when viewed along `d = (1, 0, 0)`? Along `(−1, 0, 0)`? Along `(0, 0, 1)`?

<details>
<summary>Answers</summary>

1. `(0.5/C0, −0.5/C0, −0.5/C0) ≈ (1.772, −1.772, −1.772)`.
2. No. Degree 0 doesn't depend on d.
3. `0.5 − C1·1·0.5 ≈ 0.256`; `0.5 + 0.244 ≈ 0.744`; `0.5`. Looking along +x the blob is darker red, along −x brighter.

</details>

---

## Episode 11: Learning with derivatives

**Goal**: understand gradient descent, the chain rule, the activation functions, and why the course uses Adam.

### Loss

Training minimizes one number, the **loss**. This course uses the mean squared error between the render and the photo:

```
L = (1/N) Σ (renderedᵢ − photoᵢ)²     over all N pixel channels
```

How does L change when one pixel channel changes? Only one term of the sum contains `renderedᵢ`, so the others have derivative 0. The derivative of `(r − p)²` with respect to r is `2(r − p)`, and the 1/N stays in front:

```
∂L/∂renderedᵢ = 2 (renderedᵢ − photoᵢ) / N
```

### Gradient descent in 1D

`L′(w)` is the slope. If it's positive, L goes up as w goes up, so w should go down. If it's negative, w should go up. Either way, move w against the sign of the slope, and further when the slope is steeper:

```
w ← w − lr · L′(w)
```

`lr` is the **learning rate**. Example: `L(w) = (w − 3)²`, `L′(w) = 2(w − 3)`. From w = 0 with lr = 0.1: w becomes 0.6, then 1.08, 1.464, ... approaching 3. With lr = 1.1 each step overshoots further than the last and w runs away. Too small is slow; too large diverges.

### Many parameters

With many parameters, the **gradient** is the list of partial derivatives `∂L/∂wₖ`, one per parameter. Each parameter takes its own step.

### The chain rule

Say L depends on y, and y depends on w. Nudge w by a tiny `dw`. Then y changes by `dy = (dy/dw) · dw`, and that changes L by `dL = (dL/dy) · dy`. Put the first into the second and divide by dw:

```
dL/dw = dL/dy · dy/dw
```

Example: `y = w²`, `L = (y − 4)²`. Then `dL/dw = 2(y − 4) · 2w`.

If w affects L through several paths, **add** the contributions. That's everywhere in rendering: one splat changes many pixels, and the derivative of the loss with respect to that splat's color is a sum over all those pixels.

**Backpropagation** is the chain rule applied from the loss backward through every step of the computation, reusing the intermediate values the forward pass computed. Part 4 writes it by hand for each step.

### Activations: keeping parameters valid

The stored ("raw") numbers can be anything. Functions turn them into valid values:

```text
+----------+-----------------------------------+------------------+----------------+
| Property | Activation                        | Range            | Derivative     |
+==========+===================================+==================+================+
| opacity  | σ(w) = 1 / (1 + e^(−w)) (sigmoid) | (0, 1)           | σ(w)(1 − σ(w)) |
| scale    | exp(w)                            | (0, ∞)           | exp(w)         |
| rotation | q / |q|                           | unit quaternions | episode 12     |
+----------+-----------------------------------+------------------+----------------+
```

Why not store opacity directly and clamp it to [0, 1]? When clamped, the derivative is 0, and a blob stuck at the limit can never learn its way back. The sigmoid always has a nonzero slope.

**The sigmoid's derivative.** Write it as `σ = 1 / k` with `k = 1 + e^(−w)`. The derivative of `1/k` is `−1/k²`, and `dk/dw = −e^(−w)`, so by the chain rule:

```text
dσ/dw = e^(−w) / k²
      = (1/k) · (e^(−w) / k)
      = σ · (1 − σ)                 because 1 − 1/k = (k − 1)/k = e^(−w)/k
```

**The sigmoid's inverse** converts an opacity p to its stored form. Solve `p = 1 / (1 + e^(−w))` for w:

```text
1/p         = 1 + e^(−w)
(1 − p) / p = e^(−w)
w           = ln(p / (1 − p))       take the logarithm and flip the sign
```

It's called `logit(p)`. The `.ply` file stores `logit(opacity)` and `ln(scale)`.

### Checking a derivative numerically

A derivative is a slope, so you can measure it: change w a little and see how much L changes. Compare two ways on `L(w) = w³`, where the exact answer is `3w²`:

```text
one-sided:  (L(w + h) − L(w)) / h            = 3w² + 3wh + h²
central:    (L(w + h) − L(w − h)) / (2h)     = 3w² + h²
```

Going the same distance to both sides cancels the `3wh` part. What's left is an error of about h², much smaller when h is tiny. The same cancellation happens for any smooth function, so use the **central difference**:

```
L′(w) ≈ (L(w + h) − L(w − h)) / (2h)        h ≈ 10⁻⁶
```

It's too slow for training (two full renders per parameter), but it's how you check hand-written derivatives. Compare with the **relative error** `|a − b| / (|a| + |b|)`. Below 10⁻⁵ means they agree.

### Adam

The gradient for a position might be 1000 times larger than the gradient for a color, so one learning rate can't suit both. **Adam** keeps two running averages for every parameter, updated from its gradient g at every step:

```
m = 0.9·m + 0.1·g            average gradient
v = 0.999·v + 0.001·g²       average squared gradient
```

`√v` is the gradient's typical size, whatever its sign. So `m / √v` is about ±1 when the gradient keeps pointing the same way, and smaller when it flips around, because then the positive and negative gradients cancel in m but not in v. Stepping by `lr · m / √v` moves each parameter by roughly `lr` per step in its own units, whatever the size of its gradient. That makes learning rates readable: "positions move about 0.2 pixels per step".

One correction is needed. Both averages start at 0, so they're too small at first. With a constant gradient g, m is `0.1·g` after one step, `0.19·g` after two, and `(1 − 0.9ᵗ)·g` after t. Dividing by `1 − 0.9ᵗ` gives g back. The same goes for v with 0.999. The full step, with a tiny ε so it never divides by 0:

```
m̂ = m / (1 − 0.9ᵗ)         v̂ = v / (1 − 0.999ᵗ)       t = step count
w ← w − lr · m̂ / (√v̂ + ε)
```

### Exercises

1. Run three steps of gradient descent on `L(w) = (w − 3)²` from w = 0 with lr = 0.4.
2. `L = (σ(w) − 0.9)²`. Find `dL/dw` at w = 0.
3. Derivative of `exp(−w²/2)`.
4. For `L(w) = w³` at w = 2 with h = 0.01, compute the central difference and compare with `L′(2) = 12`.
5. A blob's stored opacity is −10. What is its opacity? Roughly how big is the derivative of opacity with respect to the stored value, and what does that mean for learning?

<details>
<summary>Answers</summary>

1. `L′(0) = −6`, w = 2.4. `L′ = −1.2`, w = 2.88. `L′ = −0.24`, w = 2.976.
2. `σ(0) = 0.5`, `dL/dσ = 2(0.5 − 0.9) = −0.8`, `dσ/dw = 0.25`, so `−0.2`.
3. `−w · exp(−w²/2)` (chain rule: outer exp, inner `−w²/2` with derivative `−w`).
4. `(2.01³ − 1.99³) / 0.02 = (8.120601 − 7.880599) / 0.02 = 12.0001`. Error ≈ h² = 10⁻⁴.
5. `σ(−10) ≈ 0.0000454`. Derivative `σ(1 − σ) ≈ 0.0000454`. The gradient is tiny, so plain gradient descent would barely move it. Adam rescales by the gradient's size, so it still moves, but such blobs are usually pruned instead.

</details>

---

## Episode 12: Derivatives through the renderer

**Goal**: derive the derivatives Part 4 needs: through blending, through the splat's shape, and through matrices. You don't need to memorize the results; the numerical check from episode 11 tells you whether your code is right.

### Through blending

`C = Σᵢ cᵢ αᵢ Tᵢ + T_final · bg`, with `Tᵢ` the product of `(1 − αⱼ)` for the splats in front of i.

- **With respect to color**: cᵢ appears in one term only, `cᵢ αᵢ Tᵢ`, multiplied by `αᵢ Tᵢ`. So `∂C/∂cᵢ = αᵢ Tᵢ`.
- **With respect to αᵢ**: αᵢ appears in its own term, `cᵢ αᵢ Tᵢ`, and as a factor `(1 − αᵢ)` in the T of every splat behind it and in `T_final`. Call `Sᵢ` the sum of all terms after i, background included. Each contains `(1 − αᵢ)` once, so its derivative with respect to αᵢ is `−Sᵢ / (1 − αᵢ)`. Together:

```
∂C/∂αᵢ = cᵢ Tᵢ − Sᵢ / (1 − αᵢ)
```

To compute `Sᵢ` and `Tᵢ` cheaply, walk the splats **back to front**, starting from the forward pass's final T:

```
S = T_final · bg,  T = T_final
for each splat, farthest first:
  Tᵢ = T / (1 − αᵢ)          (undo this splat's factor)
  use cᵢ, αᵢ, Tᵢ, S
  S += cᵢ αᵢ Tᵢ
  T  = Tᵢ
```

The 0.99 cap on α is what keeps `1 − αᵢ` away from 0.

### Through the splat shape

`α = o · G`, `G = exp(power)`, `power = −½(A dx² + C dy²) − B dx dy`, with `dx = pₓ − mₓ` the pixel minus the splat center.

α is o times G, so its derivative with respect to o is the other factor, G. The derivative of `exp` is itself, so G's derivative with respect to power is G. And A, B and C each appear once in power, so their derivatives are whatever they're multiplied by:

```
∂α/∂o = G                 ∂α/∂power = o · G
∂power/∂A = −½ dx²        ∂power/∂B = −dx dy        ∂power/∂C = −½ dy²
```

The center mₓ appears inside dx. Moving the center right by 1 makes dx smaller by 1, so `∂dx/∂mₓ = −1`. With the chain rule:

```text
∂power/∂mₓ = (−½ · 2A dx − B dy) · (−1) = A dx + B dy
```

and the same for m_y:

```
∂power/∂mₓ = A dx + B dy  ∂power/∂m_y = B dx + C dy
```

If the 0.99 cap was active, α doesn't depend on o or G there, so those derivatives are 0.

Every one of these is per pixel. A splat's total gradient sums them over all the pixels it touches.

### Gradients with respect to a matrix

For the 3D case, the chain goes through matrix products. The derivative of L with respect to a matrix X, written `∂L/∂X`, is a matrix of the same shape with `∂L/∂X[r][c]` in each entry. Three rules cover everything.

They all start from the same fact. Nudge the entries of Y by small amounts `dY`, and L changes by each entry's derivative times its nudge, added up over all entries:

```text
dL = sum over all entries of  ∂L/∂Y[r][c] · dY[r][c]
```

**Rule 1: product with a fixed matrix.** Take `Y = A X` with A fixed. Where does `X[0][0]` appear? In the 2×2 case, in two entries of Y:

```text
Y[0][0] = A[0][0] X[0][0] + A[0][1] X[1][0]
Y[1][0] = A[1][0] X[0][0] + A[1][1] X[1][0]
```

Add the two paths:

```text
∂L/∂X[0][0] = A[0][0] · ∂L/∂Y[0][0] + A[1][0] · ∂L/∂Y[1][0]
```

That's the first column of A dotted with the first column of `∂L/∂Y`. Columns of A are rows of `Aᵀ`, so it's entry `[0][0]` of `Aᵀ · ∂L/∂Y`. Every other entry works the same way. For `Y = X B` the same steps give B's transpose on the right:

```
Y = A X   gives   ∂L/∂X = Aᵀ · ∂L/∂Y
Y = X B   gives   ∂L/∂X = ∂L/∂Y · Bᵀ
```

**Rule 2: sandwich products.** Take `Y = T Σ Tᵀ`, with Σ symmetric and `G = ∂L/∂Y` symmetric.

For Σ, use rule 1 twice. `Y = T · (Σ Tᵀ)` gives `Tᵀ G` for the part in brackets, and then `Σ · Tᵀ` gives `(Tᵀ G) · T`.

For T, it appears twice, so add two paths. Treat the second T as fixed: `Y = T · (Σ Tᵀ)`, and rule 1 gives `G · (Σ Tᵀ)ᵀ = G T Σ`. Nudging the other T changes Y by the transpose of that first change. G is symmetric, so it gives the same weight to mirrored entries, and the second path contributes the same amount again:

```
Y = T Σ Tᵀ   gives   ∂L/∂T = 2 G T Σ   and   ∂L/∂Σ = Tᵀ G T
Y = M Mᵀ     gives   ∂L/∂M = 2 G M                (the same, with Σ = I)
```

**Rule 3: inverse.** Take `K = Σ⁻¹`, so `K Σ = I`. Nudge Σ by dΣ and K changes by dK, but the product must stay `I`, so its change is 0:

```text
dK · Σ + K · dΣ = 0
dK · Σ = −K · dΣ
dK     = −K · dΣ · K          multiply by K = Σ⁻¹ on the right
```

So dK is dΣ with fixed matrices on both sides. Rule 1 for each side puts their transposes around `∂L/∂K`, and K is symmetric, so `Kᵀ = K`:

```
K = Σ⁻¹   gives   ∂L/∂Σ = −K · (∂L/∂K) · K
```

The 1×1 version is `d(1/s)/ds = −1/s²`.

**One detail about B.** The conic's B appears in two entries of the matrix `[[A, B], [B, C]]`. Nudge B by dB and both entries change by dB, so the sum above counts their derivatives twice. To add up to `∂L/∂B · dB`, the two off-diagonal entries of the matrix gradient are each `∂L/∂B / 2`.

### The full 3D chain

Writing `T = J W`:

```
conic ──(rule 3)──► Σ_2D ──(rule 2)──► T and Σ
T ──(rule 1, W fixed)──► J ──(partial derivatives of J's entries)──► camera position
Σ = M Mᵀ ──(rule 2)──► M = R S ──► scales s and rotation R ──► quaternion
camera position ──(also via the splat center u, v)──► world position: ∂L/∂point_in_world = Rᵀ ∂L/∂point_from_camera
```

The last step is rule 1: `point_from_camera = R · point_in_world + t` is a product with the fixed matrix R, and adding t changes no derivatives.

The pieces outside the three rules:

- J's entries depend on the camera-space position `(x, y, z)`: `J₀₀ = f_x/z`, `J₀₂ = −f_x x/z²`, `J₁₁ = f_y/z`, `J₁₂ = −f_y y/z²`. Partial derivatives: `∂J₀₂/∂x = −f_x/z²`, `∂J₀₂/∂z = 2 f_x x/z³`, `∂J₀₀/∂z = −f_x/z²`, and the same pattern for the y entries.
- `M[i][j] = R[i][j] · s_j`, so `∂L/∂s_j = Σᵢ ∂L/∂M[i][j] · R[i][j]` and `∂L/∂R[i][j] = ∂L/∂M[i][j] · s_j`.
- Each R entry is a simple polynomial in `w, x, y, z`. For example `R₀₀ = 1 − 2(y² + z²)`, so `∂R₀₀/∂y = −4y`.
- Normalization `q̂ = q / |q|`. Nudge q by dq. The part of dq along q̂, which is `q̂ (q̂ · dq)`, only changes q's length, and normalizing removes that. The rest turns q, and dividing by `|q|` shrinks it: `dq̂ = (dq − q̂ (q̂ · dq)) / |q|`. With g the gradient with respect to q̂, L changes by `g · dq̂ = (g · dq − (g · q̂)(q̂ · dq)) / |q|`. Collect what multiplies dq:

```
∂L/∂q = (g − q̂ (q̂ · g)) / |q|
```


### Exercises

1. Two splats over a white background: red α₁ = 0.5 in front, blue α₂ = 0.5 behind. Compute `∂C_red/∂α₁` with the formula, then check numerically by recomputing C with α₁ = 0.51.
2. For 1×1 matrices, show that rule 2's `Y = T Σ T` gives `∂L/∂T = 2 G T Σ`.
3. Find `∂R₀₁/∂w`, `∂R₀₁/∂x`, `∂R₀₁/∂y`, `∂R₀₁/∂z` for `R₀₁ = 2(xy − wz)`.

<details>
<summary>Answers</summary>

1. Red channel: `c₁ = 1`, `T₁ = 1`. `S₁` = everything after: blue's red is 0, so its term is 0; background `T_final · 1 = 0.25`. `∂C_red/∂α₁ = 1·1 − 0.25/0.5 = 0.5`. Numerically: α₁ = 0.51 gives red `0.51 + 0.49·0.5·0 + 0.49·0.5·1 = 0.755` versus `0.75` at 0.5: slope `0.005/0.01 = 0.5`.
2. `Y = T² Σ`, so `dY/dT = 2 T Σ` and `∂L/∂T = G · 2 T Σ`.
3. `−2z`, `2y`, `2x`, `−2w`.

</details>

---

# Part 3: Existing tools

## Episode 13: Look at real splats

**Goal**: open trained scenes in a viewer, see individual splats, and connect what's in the file to the math.

### Get a scene

Small scenes with full color data (SH degree 3), from the sample files the SuperSplat documentation uses:

```text
+----------------+---------+-------------------------+
| File           | Size    | Splats                  |
+================+=========+=========================+
| toy-cat.ply    | 5.8 MB  | 23,261                  |
| headphones.ply | 5.1 MB  | 20,561                  |
| skull.ply      | 23.5 MB | 94,936                  |
| biker.ply      | 8.6 MB  | 152,789 (degree 0 only) |
+----------------+---------+-------------------------+
```

Downloads:

- toy-cat.ply: <https://raw.githubusercontent.com/willeastcott/assets/main/toy-cat.ply>
- headphones.ply: <https://raw.githubusercontent.com/willeastcott/assets/main/headphones.ply>
- skull.ply: <https://raw.githubusercontent.com/willeastcott/assets/main/skull.ply>
- biker.ply: <https://raw.githubusercontent.com/willeastcott/assets/main/biker.ply>

A full-size scene, straight from the original research code: the bonsai from the paper, [point_cloud.ply after 7000 steps](https://huggingface.co/datasets/dylanebert/3dgs/resolve/main/bonsai/point_cloud/iteration_7000/point_cloud.ply), 287 MB, 1.16 million splats. The same folder on Hugging Face also has the `cameras.json` with the training camera poses.

```
curl -LO https://raw.githubusercontent.com/willeastcott/assets/main/toy-cat.ply
```

Use `toy-cat.ply` for the code episodes; the expected outputs in this course are for it.

### Open it in SuperSplat

[SuperSplat](https://superspl.at/editor) is PlayCanvas's open-source editor. It runs in the browser with nothing to install. Drag the `.ply` file onto the page.

Things to try:

1. **Orbit and zoom in close** until the surface breaks up into separate ellipses. Find flat ones on the surfaces and long thin ones along edges.
2. **Show splat centers or rings.** SuperSplat can draw each splat's center as a dot or its outline as a ring. Turn that on and look at how densely they are packed in detailed areas versus flat areas.
3. **Look where the photos didn't.** Under the cat, or behind the object in larger scenes. Expect blur and stray splats.
4. **Select and delete floaters.** Use a selection tool (rectangle, brush, lasso or sphere), then delete. Deleting can be undone.
5. **Open the Splat Data panel.** It shows the distribution of values per property (opacity, scale and so on) and lets you select by value. Look at the opacity distribution.
6. **Export** to `.ply`, and also to a compressed format, then compare file sizes.

Alternative viewer: the [Brush web demo](https://arthurbrussee.github.io/brush-demo) (Chrome or Edge 134 or later).

### Look at the file

The header is plain text:

```
head -c 1600 toy-cat.ply | strings | head -70
```

You'll see `element vertex 23261` and 62 `property float` lines. Map them to the math:

```text
+--------------+-------+----------------------------+----------------------------+---------+
| Properties   | Count | Meaning                    | Stored as                  | Episode |
+==============+=======+============================+============================+=========+
| x y z        | 3     | center                     | as is                      | 3       |
+--------------+-------+----------------------------+----------------------------+---------+
| nx ny nz     | 3     | unused, written as 0       | —                          | —       |
+--------------+-------+----------------------------+----------------------------+---------+
| f_dc_0..2    | 3     | degree-0 color, R G B      | spherical harmonic         | 10      |
|              |       |                            | coefficient                |         |
+--------------+-------+----------------------------+----------------------------+---------+
| f_rest_0..44 | 45    | degrees 1 to 3: first all  | coefficients               | 10      |
|              |       | 15 red coefficients, then  |                            |         |
|              |       | 15 green, then 15 blue     |                            |         |
+--------------+-------+----------------------------+----------------------------+---------+
| opacity      | 1     | opacity                    | logit (apply sigmoid)      | 11      |
+--------------+-------+----------------------------+----------------------------+---------+
| scale_0..2   | 3     | sizes along the blob's     | natural log (apply exp)    | 8, 11   |
|              |       | axes                       |                            |         |
+--------------+-------+----------------------------+----------------------------+---------+
| rot_0..3     | 4     | rotation, w x y z          | quaternion, not normalized | 5       |
+--------------+-------+----------------------------+----------------------------+---------+
```

After the header comes the binary body: for each splat, 62 floats of 4 bytes each, little-endian, in header order.

### Questions

1. How many bytes per splat does `toy-cat.ply` use? Does `23261 ×` that match the file size?
2. Compressed formats are often 10 times smaller. Which of the 62 numbers do you think compress well, and why?
3. What does the opacity distribution look like? Why might training produce that shape?
4. Where are the thin, needle-like splats? Why would training make splats that shape there?

<details>
<summary>Answers</summary>

1. 62 × 4 = 248 bytes. 23,261 × 248 = 5,768,728 bytes, plus about 1.5 KB of header: 5,770,258 bytes.
2. The normals (always 0) can be dropped. The 45 higher-degree color coefficients are mostly small and can be stored with few bits. Positions can be stored relative to a grid with 16 bits. Colors and opacity need only 8 bits each. Real compressors also sort splats so that neighbors in the file are neighbors in space.
3. Usually many splats near 1 (solid surface splats) and a group near 0 that pruning hasn't removed yet. Training pushes opacity toward either fully contributing or not contributing.
4. Along edges and thin structures (whiskers, the edge of an ear). A thin splat covers a sharp edge without bleeding color onto both sides.

</details>

---

## Episode 14: Make your own scene

**Goal**: turn your own photos or video into a splat file, and know what each tool in the pipeline does.

This episode is optional; Part 4 doesn't need its output. You can also do it later.

### Route A: a phone app (easiest)

**Scaniverse** (iOS and Android, free) captures and trains on the phone and exports `.ply`. Walk slowly around an object in good, even light, keeping it in view the whole time. Export the result as PLY and open it in SuperSplat.

Polycam also makes splats, but exporting them needs a paid plan; choose "Splat PLY", since plain "PLY" is a point cloud.

### Route B: your own photos on a Mac

**1. Capture.** 60–150 photos walking around a textured object. Move a step between shots so neighbors overlap heavily. Avoid mirrors, glass, moving things and changing light. Or film a video and extract frames (needs `brew install ffmpeg`):

```
mkdir -p scene/images
ffmpeg -i walkaround.mov -vf fps=2 scene/images/frame_%04d.jpg
```

Shrink large photos to save time. `sips` comes with macOS and **overwrites files in place**, so run it on copies:

```
sips -Z 1600 scene/images/*.jpg
```

**2. Camera poses with COLMAP.**

```
brew install colmap
colmap automatic_reconstructor --workspace_path scene --image_path scene/images --quality medium
```

If it fails with a GPU error, add `--FeatureExtraction.use_gpu 0 --FeatureMatching.use_gpu 0`. On a Mac only the sparse reconstruction runs, which is all splatting needs. The result is in `scene/sparse/0/`: `cameras.bin` (intrinsics), `images.bin` (one pose per photo), `points3D.bin` (the sparse point cloud), and in COLMAP 4 also `rigs.bin` and `frames.bin`. Faster on big photo sets: add `--mapper GLOBAL`.

To read the poses as text (useful later in this course):

```
mkdir -p scene/sparse_txt
colmap model_converter --input_path scene/sparse/0 --output_path scene/sparse_txt --output_type TXT
```

Each image's line in `images.txt` is `IMAGE_ID QW QX QY QZ TX TY TZ CAMERA_ID NAME`: a world-to-camera rotation as a quaternion and the translation t. That is exactly the `point_from_camera = R point_in_world + t` of episode 6, in the same axis convention.

If you'd rather skip capturing, the original paper's input data (`tandt_db.zip`, 650 MB) contains COLMAP folders for four scenes: [download](https://repo-sam.inria.fr/fungraph/3d-gaussian-splatting/datasets/input/tandt_db.zip).

**3. Train with Brush.** [Brush](https://github.com/ArthurBrussee/brush) trains on Apple Silicon through WebGPU. From the [releases page](https://github.com/ArthurBrussee/brush/releases), download `brush-app-aarch64-apple-darwin.tar.xz` and unpack it. macOS will probably refuse to run a downloaded binary; clear the quarantine flag first:

```
tar xf brush-app-aarch64-apple-darwin.tar.xz
xattr -d com.apple.quarantine brush_app
./brush_app
```

Open the `scene` folder in the app. It reads COLMAP folders directly. It shows the scene while it trains and can export `.ply`. `./brush_app --help` lists the command-line options, including the export settings.

Alternative: [OpenSplat](https://github.com/pierotofy/OpenSplat), which uses Metal on Macs. It has no prebuilt binaries; its README has the build steps (`brew install cmake opencv pytorch`, then cmake). Then `./opensplat path/to/scene -n 2000` writes `splat.ply`.

**4. Look at the result** in SuperSplat, and delete the floaters.

### What to watch while it trains

- The splat count grows during the first part of training (densification) and then levels off.
- The loss drops quickly at first and then slowly.
- Early on the scene looks blurry; detail appears as splats get split.

### Questions

1. Why does SfM fail on a shiny or glass object, or a plain white wall?
2. Why do neighboring photos need to overlap?
3. Your scene looks sharp from where you walked and blurry from above. Why?

<details>
<summary>Answers</summary>

1. SfM matches the same small patch across photos. A reflection moves with the viewer, so the "same" patch is at a different place in each photo; glass shows what's behind it; a white wall has no distinctive patches at all.
2. A pose can only be solved from patches the photo shares with others. Without overlap a photo has nothing to match, and the chain of photos breaks into separate pieces.
3. Training only compares against your photos. From above, nothing checked the scene, so the blobs are only constrained by how they look from the side.

</details>

---

## Episode 15: Read a `.ply` file yourself

**Goal**: set up the project and write a reader that loads a trained scene into memory and prints statistics about it.

### Concepts

**PLY** files start with a text header and end with binary data:

```
ply
format binary_little_endian 1.0
element vertex 23261
property float x
property float y
...
end_header
<binary: 23261 rows of 62 float32 values>
```

The header ends at the first `end_header\n`. Each row has one 4-byte float per property, in the order listed. Node's `Buffer.readFloatLE(offset)` reads one.

**Our in-memory layout.** All splats go into one `Float64Array`, 14 numbers per splat, in their stored (not activated) form:

```text
+--------+-------+-----------------------------+
| Offset | Count | Content                     |
+========+=======+=============================+
| 0      | 3     | center                      |
| 3      | 3     | log scale                   |
| 6      | 4     | quaternion w x y z          |
| 10     | 3     | degree-0 color coefficients |
| 13     | 1     | opacity logit               |
+--------+-------+-----------------------------+
```

One flat typed array is faster than an object per splat, and later the optimizer treats all parameters as one long list. Higher-degree color coefficients go into a second array, `shRest`, ordered `[splat][coefficient][channel]`. The file orders them per channel (all red first), so the reader has to reorder them.

### Build

Create the folder with a `package.json` containing `{ "type": "module" }`.

`gaussians.ts`: the layout constants, `Gaussians`, `restCount(degree)`, `emptyGaussians(count, degree)`, and `row(g, i)`, which returns a `subarray` view of splat i's 14 numbers (writes to it change `g.params`).

`ply.ts`:

```ts
function readPlyHeader(file: Buffer): { count: number; properties: string[]; bodyStart: number }
function readPly(path: string): Gaussians
function summarize(g: Gaussians): PlySummary
```

- `readPlyHeader` throws on anything other than `binary_little_endian` with `float` properties.
- `readPly` works out the color degree from the number of `f_rest_` properties: 0, 9, 24 or 45 mean degree 0, 1, 2 or 3.
- `summarize` reports: count, degree, the median center along each axis, the size (the largest spread across axes, where spread is the distance between the 10th and 90th percentile), the median opacity (after sigmoid), and the median largest scale (after exp). Medians and percentiles ignore the few far-away floaters that would distort an average or a min/max.

### Checkpoint

`gs_15.ts`:

```ts
import assert from 'node:assert/strict'
import test from 'node:test'
import { mkdtempSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { readPly, readPlyHeader, summarize } from './ply.ts'
import { row, MEAN, SCALE, QUAT, SH, OPACITY } from './gaussians.ts'

function makePly(properties: string[], rows: number[][]): Buffer {
  const header = ['ply', 'format binary_little_endian 1.0', `element vertex ${rows.length}`,
    ...properties.map((p) => `property float ${p}`), 'end_header', ''].join('\n')
  const body = Buffer.alloc(rows.length * properties.length * 4)
  rows.flat().forEach((v, i) => body.writeFloatLE(v, i * 4))
  return Buffer.concat([Buffer.from(header, 'ascii'), body])
}

const names = ['x', 'y', 'z', 'nx', 'ny', 'nz', 'f_dc_0', 'f_dc_1', 'f_dc_2', 'opacity',
  'scale_0', 'scale_1', 'scale_2', 'rot_0', 'rot_1', 'rot_2', 'rot_3']
const rows = [
  [1, 2, 3, 0, 0, 0, 0.5, -0.5, 0, 0, Math.log(0.1), Math.log(0.2), Math.log(0.3), 1, 0, 0, 0],
  [-1, 0, 4, 0, 0, 0, 0, 0, 0, 2, Math.log(0.5), Math.log(0.5), Math.log(0.5), 2, 0, 0, 0],
]

test('the header lists the vertex count and property names in order', () => {
  const header = readPlyHeader(makePly(names, rows))
  assert.equal(header.count, 2)
  assert.deepEqual(header.properties, names)
})

test('values land in the right slots, still in stored form', () => {
  const path = join(mkdtempSync(join(tmpdir(), 'gs-')), 'two.ply')
  writeFileSync(path, makePly(names, rows))
  const g = readPly(path)
  assert.equal(g.count, 2)
  assert.equal(g.shDegree, 0)
  const r = row(g, 1)
  assert.deepEqual([r[MEAN], r[MEAN + 1], r[MEAN + 2]], [-1, 0, 4])
  assert.equal(r[OPACITY], 2)
  assert.equal(r[QUAT], 2)
  assert.ok(Math.abs(Math.exp(r[SCALE]) - 0.5) < 1e-6)
  assert.ok(Math.abs(row(g, 0)[SH] - 0.5) < 1e-6)
})

test('f_rest is stored channel by channel', () => {
  const rest = Array.from({ length: 9 }, (_, k) => `f_rest_${k}`)
  const withRest = [...names.slice(0, 9), ...rest, ...names.slice(9)]
  const values = [...rows[0].slice(0, 9), 10, 11, 12, 20, 21, 22, 30, 31, 32, ...rows[0].slice(9)]
  const path = join(mkdtempSync(join(tmpdir(), 'gs-')), 'rest.ply')
  writeFileSync(path, makePly(withRest, [values]))
  const g = readPly(path)
  assert.equal(g.shDegree, 1)
  assert.deepEqual(Array.from(g.shRest), [10, 20, 30, 11, 21, 31, 12, 22, 32])
})

test('summary applies the activations', () => {
  const path = join(mkdtempSync(join(tmpdir(), 'gs-')), 'two.ply')
  writeFileSync(path, makePly(names, rows))
  const s = summarize(readPly(path))
  assert.equal(s.count, 2)
  assert.ok(s.medianOpacity > 0.5 && s.medianOpacity < 1)
  assert.ok(Math.abs(s.medianLargestScale - 0.5) < 1e-6)
})
```

`gs_15_stats.ts`:

```ts
import { readPly, summarize } from './ply.ts'
const path = process.argv[2]
if (!path) throw new Error('usage: node gs_15_stats.ts file.ply')
console.log(summarize(readPly(path)))
```

Run `node gs_15.ts`, then `node gs_15_stats.ts toy-cat.ply`:

```
{
  count: 23261,
  shDegree: 3,
  center: [ 0.0117..., -0.9996..., -0.0954... ],
  size: 1.409...,
  medianOpacity: 0.7088...,
  medianLargestScale: 0.01726...
}
```

### Questions

1. The median largest scale is about 0.017 and the scene is about 1.4 across. What does that ratio say about how big a typical splat is?
2. Why store opacity as a logit and scale as a log in the file, instead of the values themselves?
3. Run the stats on another file. Which properties differ most?

<details>
<summary>Answers</summary>

1. A typical splat is about 1% of the scene's width along its longest axis, so detail comes from many small splats.
2. The file stores exactly what training optimizes, so training can resume from a file without converting. The activations also mean any stored number is valid.
3. Depends on the file. Scenes with a lot of fine detail have smaller median scales; scenes with large flat areas have bigger ones.

</details>

<details>
<summary>Reference solution</summary>

`gaussians.ts`:

```ts
export const STRIDE = 14
export const MEAN = 0
export const SCALE = 3
export const QUAT = 6
export const SH = 10
export const OPACITY = 13

export type Gaussians = {
  count: number
  params: Float64Array
  shDegree: number
  shRest: Float64Array
}

export function restCount(degree: number): number {
  return (degree + 1) * (degree + 1) - 1
}

export function emptyGaussians(count: number, shDegree = 0): Gaussians {
  return {
    count,
    params: new Float64Array(count * STRIDE),
    shDegree,
    shRest: new Float64Array(count * restCount(shDegree) * 3),
  }
}

export function row(g: Gaussians, i: number): Float64Array {
  return g.params.subarray(i * STRIDE, (i + 1) * STRIDE)
}
```

`ply.ts` (the reader and summary; `writePly` comes in episode 24):

```ts
import { readFileSync, writeFileSync } from 'node:fs'
import { emptyGaussians, MEAN, OPACITY, QUAT, restCount, row, SCALE, SH, type Gaussians } from './gaussians.ts'
```

```ts
export type PlyHeader = { count: number; properties: string[]; bodyStart: number }

export function readPlyHeader(file: Buffer): PlyHeader {
  const end = file.indexOf('end_header\n')
  if (end < 0) throw new Error('no end_header')
  const lines = file.toString('ascii', 0, end).split('\n')
  if (lines[0].trim() !== 'ply') throw new Error('not a ply file')
  if (!lines.some((l) => l.startsWith('format binary_little_endian'))) throw new Error('only binary_little_endian is supported')
  let count = 0
  const properties: string[] = []
  let inVertex = false
  for (const line of lines) {
    const parts = line.trim().split(/\s+/)
    if (parts[0] === 'element') {
      inVertex = parts[1] === 'vertex'
      if (inVertex) count = Number(parts[2])
    }
    if (parts[0] === 'property' && inVertex) {
      if (parts[1] !== 'float') throw new Error(`unsupported property type ${parts[1]} for ${parts[2]}`)
      properties.push(parts[2])
    }
  }
  return { count, properties, bodyStart: end + 'end_header\n'.length }
}

export function readPly(path: string): Gaussians {
  const file = readFileSync(path)
  const { count, properties, bodyStart } = readPlyHeader(file)
  const at = new Map(properties.map((name, i) => [name, i]))
  const rest = properties.filter((p) => p.startsWith('f_rest_')).length
  const degree = [0, 9, 24, 45].indexOf(rest)
  if (degree < 0) throw new Error(`unexpected number of f_rest properties: ${rest}`)
  const g = emptyGaussians(count, degree)
  const perChannel = restCount(degree)
  const names = ['x', 'y', 'z', 'scale_0', 'scale_1', 'scale_2', 'rot_0', 'rot_1', 'rot_2', 'rot_3', 'f_dc_0', 'f_dc_1', 'f_dc_2', 'opacity']
  const columns = names.map((name) => {
    const index = at.get(name)
    if (index === undefined) throw new Error(`missing property ${name}`)
    return index
  })
  const stride = properties.length * 4
  for (let i = 0; i < count; i++) {
    const base = bodyStart + i * stride
    const r = row(g, i)
    columns.forEach((column, k) => {
      r[k] = file.readFloatLE(base + column * 4)
    })
    for (let c = 0; c < 3; c++) {
      for (let k = 0; k < perChannel; k++) {
        const column = at.get(`f_rest_${c * perChannel + k}`)!
        g.shRest[(i * perChannel + k) * 3 + c] = file.readFloatLE(base + column * 4)
      }
    }
  }
  return g
}

export type PlySummary = {
  count: number
  shDegree: number
  center: [number, number, number]
  size: number
  medianOpacity: number
  medianLargestScale: number
}

function median(values: number[]): number {
  const sorted = [...values].sort((a, b) => a - b)
  return sorted[Math.floor(sorted.length / 2)]
}

function spread(values: number[]): number {
  const sorted = [...values].sort((a, b) => a - b)
  return sorted[Math.floor(sorted.length * 0.9)] - sorted[Math.floor(sorted.length * 0.1)]
}

export function summarize(g: Gaussians): PlySummary {
  const rows = Array.from({ length: g.count }, (_, i) => row(g, i))
  const axis = (k: number) => rows.map((r) => r[MEAN + k])
  return {
    count: g.count,
    shDegree: g.shDegree,
    center: [median(axis(0)), median(axis(1)), median(axis(2))],
    size: Math.max(spread(axis(0)), spread(axis(1)), spread(axis(2))),
    medianOpacity: median(rows.map((r) => 1 / (1 + Math.exp(-r[OPACITY])))),
    medianLargestScale: median(rows.map((r) => Math.exp(Math.max(r[SCALE], r[SCALE + 1], r[SCALE + 2])))),
  }
}
```

</details>

---

# Part 4: Build it

## Episode 16: The math library

**Goal**: `math.ts` with the vector, matrix, rotation and covariance functions from Part 2, tested against the exercises.

### Build

Types, as plain tuples (simple to read and print; fast enough at our sizes):

```ts
type Vec2 = [number, number]
type Vec3 = [number, number, number]
type Mat2 = [number, number, number, number]                                  // row-major: a b / c d
type Mat3 = [number, number, number, number, number, number, number, number, number]  // row-major
type Quat = [number, number, number, number]                                  // w x y z
```

Row-major means entry `[r][c]` is at index `r * 3 + c`.

Functions:

```ts
add, sub, scale, dot, cross, length, normalize        // episode 3
identity3, diag3, mul3, transpose3, mulVec3            // episode 4
det2, inverse2, mul2, eigenvalues2                     // episodes 4, 7 (eigenvalues2 returns [larger, smaller])
rotation2(theta), quatToMat3(q), axisAngleToQuat(axis, angle)   // episode 5 (quatToMat3 normalizes q first)
covariance3(scale: Vec3, q: Quat): Mat3                // episode 8: R S Sᵀ Rᵀ
```

In `eigenvalues2`, clamp `mid² − det` at 0 before the square root: rounding can make it slightly negative for round splats.

### Checkpoint

`gs_16.ts`:

```ts
import assert from 'node:assert/strict'
import test from 'node:test'
import {
  axisAngleToQuat, covariance3, cross, det2, dot, eigenvalues2, inverse2, length, mul2, mul3, mulVec3,
  normalize, quatToMat3, rotation2, transpose3, type Mat3, type Vec3,
} from './math.ts'

const close = (a: number[], b: number[], eps = 1e-9) => {
  assert.equal(a.length, b.length)
  a.forEach((v, i) => assert.ok(Math.abs(v - b[i]) < eps, `index ${i}: ${v} vs ${b[i]}`))
}

test('dot, cross and length', () => {
  assert.equal(dot([1, 2, 3], [4, 5, 6]), 32)
  close(cross([1, 0, 0], [0, 1, 0]), [0, 0, 1])
  assert.equal(length([3, 4, 12]), 13)
  close(normalize([0, 3, 4]), [0, 0.6, 0.8])
})

test('matrix product is not commutative, and transpose reverses order', () => {
  const a: Mat3 = [1, 2, 0, 0, 1, 0, 0, 0, 1]
  const b: Mat3 = [1, 0, 0, 3, 1, 0, 0, 0, 1]
  assert.notDeepEqual(mul3(a, b), mul3(b, a))
  close(transpose3(mul3(a, b)), mul3(transpose3(b), transpose3(a)))
})

test('2D rotation and 2x2 inverse', () => {
  const r = rotation2(Math.PI / 2)
  close([r[0] * 1 + r[1] * 0, r[2] * 1 + r[3] * 0], [0, 1])
  const m = [4, 1, 2, 3] as [number, number, number, number]
  assert.equal(det2(m), 10)
  close(mul2(m, inverse2(m)), [1, 0, 0, 1])
})

test('eigenvalues of a symmetric 2x2 matrix', () => {
  close(eigenvalues2([5, 0, 0, 2]), [5, 2])
  close(eigenvalues2([2, 1, 1, 2]), [3, 1])
})

test('quaternion rotations', () => {
  const q = axisAngleToQuat([0, 0, 1], Math.PI / 2)
  close(mulVec3(quatToMat3(q), [1, 0, 0]), [0, 1, 0])
  const r = quatToMat3([0.3, -0.2, 0.9, 0.4])
  close(mul3(r, transpose3(r)), [1, 0, 0, 0, 1, 0, 0, 0, 1])
})

test('covariance from scale and rotation', () => {
  close(covariance3([2, 1, 0.5], [1, 0, 0, 0]), [4, 0, 0, 0, 1, 0, 0, 0, 0.25])
  const sigma = covariance3([2, 1, 0.5], axisAngleToQuat([0, 0, 1], Math.PI / 2))
  close(sigma, [1, 0, 0, 0, 4, 0, 0, 0, 0.25])
  const tilted = covariance3([3, 1, 1], axisAngleToQuat([1, 1, 0] as Vec3, 0.7))
  close(tilted, transpose3(tilted))
})
```

### Questions

1. `covariance3([2, 1, 0.5], rotation of 90° around z)` gives `diag(1, 4, 0.25)`. Explain without computing.
2. Why does the test check `R Rᵀ = I` for the quaternion `(0.3, −0.2, 0.9, 0.4)`, which doesn't have length 1?

<details>
<summary>Answers</summary>

1. The blob's long axis (scale 2, variance 4) starts along x. Rotating 90° around z turns x into y, so the variance of 4 moves to y and the variance of 1 moves to x.
2. To test that `quatToMat3` normalizes. The matrix formula from episode 5 assumes length 1. Without normalizing, the columns would not all have length 1, and `R Rᵀ` would not be the identity.

</details>

<details>
<summary>Reference solution</summary>

```ts
export type Vec2 = [number, number]
export type Vec3 = [number, number, number]
export type Mat2 = [number, number, number, number]
export type Mat3 = [number, number, number, number, number, number, number, number, number]
export type Quat = [number, number, number, number]

export function add(a: Vec3, b: Vec3): Vec3 {
  return [a[0] + b[0], a[1] + b[1], a[2] + b[2]]
}

export function sub(a: Vec3, b: Vec3): Vec3 {
  return [a[0] - b[0], a[1] - b[1], a[2] - b[2]]
}

export function scale(a: Vec3, s: number): Vec3 {
  return [a[0] * s, a[1] * s, a[2] * s]
}

export function dot(a: Vec3, b: Vec3): number {
  return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]
}

export function cross(a: Vec3, b: Vec3): Vec3 {
  return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]]
}

export function length(a: Vec3): number {
  return Math.sqrt(dot(a, a))
}

export function normalize(a: Vec3): Vec3 {
  return scale(a, 1 / length(a))
}

export function identity3(): Mat3 {
  return [1, 0, 0, 0, 1, 0, 0, 0, 1]
}

export function diag3(v: Vec3): Mat3 {
  return [v[0], 0, 0, 0, v[1], 0, 0, 0, v[2]]
}

export function mul3(a: Mat3, b: Mat3): Mat3 {
  const out = new Array(9).fill(0) as Mat3
  for (let r = 0; r < 3; r++) {
    for (let c = 0; c < 3; c++) {
      out[r * 3 + c] = a[r * 3] * b[c] + a[r * 3 + 1] * b[3 + c] + a[r * 3 + 2] * b[6 + c]
    }
  }
  return out
}

export function transpose3(m: Mat3): Mat3 {
  return [m[0], m[3], m[6], m[1], m[4], m[7], m[2], m[5], m[8]]
}

export function mulVec3(m: Mat3, v: Vec3): Vec3 {
  return [
    m[0] * v[0] + m[1] * v[1] + m[2] * v[2],
    m[3] * v[0] + m[4] * v[1] + m[5] * v[2],
    m[6] * v[0] + m[7] * v[1] + m[8] * v[2],
  ]
}

export function det2(m: Mat2): number {
  return m[0] * m[3] - m[1] * m[2]
}

export function inverse2(m: Mat2): Mat2 {
  const d = det2(m)
  return [m[3] / d, -m[1] / d, -m[2] / d, m[0] / d]
}

export function mul2(a: Mat2, b: Mat2): Mat2 {
  return [
    a[0] * b[0] + a[1] * b[2],
    a[0] * b[1] + a[1] * b[3],
    a[2] * b[0] + a[3] * b[2],
    a[2] * b[1] + a[3] * b[3],
  ]
}

export function eigenvalues2(m: Mat2): Vec2 {
  const mid = (m[0] + m[3]) / 2
  const root = Math.sqrt(Math.max(0, mid * mid - det2(m)))
  return [mid + root, mid - root]
}

export function rotation2(theta: number): Mat2 {
  const c = Math.cos(theta)
  const s = Math.sin(theta)
  return [c, -s, s, c]
}

export function quatToMat3(q: Quat): Mat3 {
  const n = Math.hypot(q[0], q[1], q[2], q[3])
  const w = q[0] / n
  const x = q[1] / n
  const y = q[2] / n
  const z = q[3] / n
  return [
    1 - 2 * (y * y + z * z), 2 * (x * y - w * z), 2 * (x * z + w * y),
    2 * (x * y + w * z), 1 - 2 * (x * x + z * z), 2 * (y * z - w * x),
    2 * (x * z - w * y), 2 * (y * z + w * x), 1 - 2 * (x * x + y * y),
  ]
}

export function axisAngleToQuat(axis: Vec3, angle: number): Quat {
  const a = normalize(axis)
  const s = Math.sin(angle / 2)
  return [Math.cos(angle / 2), a[0] * s, a[1] * s, a[2] * s]
}

export function covariance3(s: Vec3, q: Quat): Mat3 {
  const m = mul3(quatToMat3(q), diag3(s))
  return mul3(m, transpose3(m))
}
```

</details>

---

## Episode 17: Drawing splats in 2D

**Goal**: a rasterizer that draws a list of 2D splats into an image: bounding boxes, depth sorting, front-to-back blending.

### Concepts

The rasterizer takes splats that already live on the image:

```ts
type Splat = {
  mean: Vec2       // center, in pixels
  conic: Vec3      // A, B, C: the inverse covariance (episode 7)
  radius: number   // pixels; 0 means "skip this splat"
  color: Vec3
  opacity: number
  depth: number    // for sorting; smaller is nearer
}
```

Both the 2D image fitting (episodes 18–20) and the 3D renderer (episode 21) produce these, so this one function draws everything.

**Pixel centers** are at `(x + 0.5, y + 0.5)`.

**Loop order.** The original code loops over pixels, and for each pixel over the splats that cover it. On a CPU it's simpler to loop over splats in depth order, and for each splat over the pixels in its bounding box (`center ± radius`, clipped to the image). Per-pixel state (`T`) lives in an array. The result is the same.

For each pixel the splat touches, using the constants from episode 9:

1. Skip if the pixel's `T < 0.0001` (it's finished).
2. Compute `power`. Skip if `power > 0` (only possible with an invalid conic).
3. `α = min(0.99, opacity · exp(power))`. Skip if `α < 1/255`.
4. `color += c · α · T`, `T *= 1 − α`.

Finally add `T · background` to every pixel.

The forward pass also returns what the backward pass (episode 18) needs: the final T per pixel, the sorted order, and `last[p]`: the position in the sorted order of the last splat that contributed to pixel p.

### Build

`image.ts` is given (PNG reading and writing is not the topic). Colors are `Float64Array` RGB values from 0 to 1. It reads 8-bit PNGs without interlacing, which is what `sips` writes.

```ts
import { readFileSync, writeFileSync } from 'node:fs'
import { crc32, deflateSync, inflateSync } from 'node:zlib'

export type Image = { width: number; height: number; data: Float64Array }

export function createImage(width: number, height: number, fill: [number, number, number] = [0, 0, 0]): Image {
  const data = new Float64Array(width * height * 3)
  for (let i = 0; i < width * height; i++) data.set(fill, i * 3)
  return { width, height, data }
}

function chunk(type: string, body: Buffer): Buffer {
  const head = Buffer.alloc(8)
  head.writeUInt32BE(body.length, 0)
  head.write(type, 4, 'ascii')
  const crc = Buffer.alloc(4)
  crc.writeUInt32BE(crc32(Buffer.concat([head.subarray(4), body])), 0)
  return Buffer.concat([head, body, crc])
}

export function writePng(path: string, image: Image): void {
  const { width, height, data } = image
  const ihdr = Buffer.alloc(13)
  ihdr.writeUInt32BE(width, 0)
  ihdr.writeUInt32BE(height, 4)
  ihdr[8] = 8
  ihdr[9] = 2
  const raw = Buffer.alloc((width * 3 + 1) * height)
  for (let y = 0; y < height; y++) {
    for (let x = 0; x < width * 3; x++) {
      const v = data[y * width * 3 + x]
      raw[y * (width * 3 + 1) + 1 + x] = Math.round(Math.min(1, Math.max(0, v)) * 255)
    }
  }
  const signature = Buffer.from([137, 80, 78, 71, 13, 10, 26, 10])
  writeFileSync(path, Buffer.concat([
    signature,
    chunk('IHDR', ihdr),
    chunk('IDAT', deflateSync(raw)),
    chunk('IEND', Buffer.alloc(0)),
  ]))
}

function paeth(a: number, b: number, c: number): number {
  const p = a + b - c
  const pa = Math.abs(p - a)
  const pb = Math.abs(p - b)
  const pc = Math.abs(p - c)
  if (pa <= pb && pa <= pc) return a
  return pb <= pc ? b : c
}

export function readPng(path: string): Image {
  const file = readFileSync(path)
  let offset = 8
  let width = 0
  let height = 0
  let channels = 0
  const idat: Buffer[] = []
  while (offset < file.length) {
    const len = file.readUInt32BE(offset)
    const type = file.toString('ascii', offset + 4, offset + 8)
    const body = file.subarray(offset + 8, offset + 8 + len)
    if (type === 'IHDR') {
      width = body.readUInt32BE(0)
      height = body.readUInt32BE(4)
      const bitDepth = body[8]
      const colorType = body[9]
      const interlace = body[12]
      const byType: Record<number, number> = { 0: 1, 2: 3, 4: 2, 6: 4 }
      channels = byType[colorType] ?? 0
      if (bitDepth !== 8 || channels === 0 || interlace !== 0) {
        throw new Error(`unsupported PNG: bit depth ${bitDepth}, color type ${colorType}, interlace ${interlace}`)
      }
    }
    if (type === 'IDAT') idat.push(body)
    offset += 12 + len
  }
  const raw = inflateSync(Buffer.concat(idat))
  const stride = width * channels
  const pixels = Buffer.alloc(stride * height)
  for (let y = 0; y < height; y++) {
    const filter = raw[y * (stride + 1)]
    for (let x = 0; x < stride; x++) {
      const value = raw[y * (stride + 1) + 1 + x]
      const a = x >= channels ? pixels[y * stride + x - channels] : 0
      const b = y > 0 ? pixels[(y - 1) * stride + x] : 0
      const c = x >= channels && y > 0 ? pixels[(y - 1) * stride + x - channels] : 0
      const predictor = [0, a, b, Math.floor((a + b) / 2), paeth(a, b, c)][filter]
      pixels[y * stride + x] = (value + predictor) & 255
    }
  }
  const image = createImage(width, height)
  for (let i = 0; i < width * height; i++) {
    for (let k = 0; k < 3; k++) {
      const source = channels < 3 ? pixels[i * channels] : pixels[i * channels + k]
      image.data[i * 3 + k] = source / 255
    }
  }
  return image
}
```

`raster.ts`:

```ts
function rasterize(splats: Splat[], width: number, height: number, background: Vec3): Raster
type Raster = { image: Image; finalT: Float64Array; last: Int32Array; order: number[] }
```

Sort indices, not the splats themselves: episode 18 needs to map back to each splat's position in the input array.

### Checkpoint

`gs_17.ts`:

```ts
import assert from 'node:assert/strict'
import test from 'node:test'
import { writePng } from './image.ts'
import { rasterize, type Splat } from './raster.ts'

const white: [number, number, number] = [1, 1, 1]

function circle(x: number, y: number, sigma: number, color: [number, number, number], opacity: number, depth: number): Splat {
  return { mean: [x, y], conic: [1 / sigma ** 2, 0, 1 / sigma ** 2], radius: 3 * sigma, color, opacity, depth }
}

const pixel = (data: Float64Array, width: number, x: number, y: number) =>
  Array.from(data.subarray((y * width + x) * 3, (y * width + x) * 3 + 3))

test('the pixel under a splat center blends its color over the background', () => {
  const { image } = rasterize([circle(4.5, 4.5, 2, [1, 0, 0], 0.5, 1)], 9, 9, white)
  const [r, g, b] = pixel(image.data, 9, 4, 4)
  assert.ok(Math.abs(r - 1) < 1e-9)
  assert.ok(Math.abs(g - 0.5) < 1e-9)
  assert.ok(Math.abs(b - 0.5) < 1e-9)
})

test('opacity falls off with distance from the center', () => {
  const { image } = rasterize([circle(4.5, 4.5, 2, [0, 0, 0], 0.9, 1)], 9, 9, white)
  const center = pixel(image.data, 9, 4, 4)[0]
  const off = pixel(image.data, 9, 6, 4)[0]
  assert.ok(Math.abs(center - 0.1) < 1e-9)
  assert.ok(Math.abs(off - (1 - 0.9 * Math.exp(-0.5))) < 1e-9)
  const far = rasterize([circle(4.5, 4.5, 2, [0, 0, 0], 0.9, 1)], 20, 20, white).image
  assert.deepEqual(pixel(far.data, 20, 15, 4), [1, 1, 1])
})

test('depth decides what is in front, not array order', () => {
  const red = circle(4.5, 4.5, 2, [1, 0, 0], 0.99, 1)
  const blue = circle(4.5, 4.5, 2, [0, 0, 1], 0.99, 2)
  const a = rasterize([red, blue], 9, 9, white).image
  const b = rasterize([blue, red], 9, 9, white).image
  assert.deepEqual(a.data, b.data)
  assert.ok(pixel(a.data, 9, 4, 4)[0] > 0.98)
})

test('an elongated splat is wider along its long axis', () => {
  const s: Splat = { mean: [16, 16], conic: [1 / 36, 0, 1 / 4], radius: 18, color: [0, 0, 0], opacity: 0.9, depth: 1 }
  const { image } = rasterize([s], 32, 32, white)
  assert.ok(pixel(image.data, 32, 21, 15)[0] < pixel(image.data, 32, 15, 21)[0])
})

test('draw a picture', () => {
  const splats = [
    circle(20, 24, 8, [0.9, 0.2, 0.2], 0.9, 1),
    circle(34, 26, 8, [0.2, 0.8, 0.3], 0.7, 2),
    circle(27, 38, 8, [0.2, 0.3, 0.9], 0.5, 0.5),
    { mean: [32, 12], conic: [1 / 400, 0.004, 1 / 9], radius: 60, color: [0.95, 0.8, 0.2], opacity: 0.8, depth: 3 } as Splat,
  ]
  writePng('gs_17.png', rasterize(splats, 64, 64, white).image)
})
```

Open `gs_17.png`.

### Questions

1. The first test expects green and blue to be exactly 0.5 at the center pixel. Why exactly 0.5?
2. Why does the test "depth decides what is in front" use opacity 0.99?
3. The yellow splat in the picture has conic `[1/400, 0.004, 1/9]`. Which way is it tilted, and how could you check?

<details>
<summary>Answers</summary>

1. The center pixel's center is exactly at the splat's mean, so `power = 0`, `G = 1`, `α = 0.5`. The splat's green and blue are 0, and the white background shows through with `T = 0.5`.
2. So the front splat almost hides the back one. With low opacities both colors mix and the test would have to compute exact values.
3. B is positive, so the term `− B dx dy` makes `power` more negative where dx and dy have the same sign. Image y points down, so same sign means toward the bottom-right and top-left: the splat fades faster there. It's stretched toward the top-right and bottom-left. To check, look at the image, or compute the direction of the conic's smaller eigenvalue (the covariance's larger one).

</details>

<details>
<summary>Reference solution</summary>

`raster.ts` (forward pass; `SplatGrad` and `rasterizeBackward` come in episode 18):

```ts
import type { Vec2, Vec3 } from './math.ts'
import { createImage, type Image } from './image.ts'
```

```ts
export type Splat = {
  mean: Vec2
  conic: Vec3
  radius: number
  color: Vec3
  opacity: number
  depth: number
}

export type Raster = {
  image: Image
  finalT: Float64Array
  last: Int32Array
  order: number[]
}

export const MIN_ALPHA = 1 / 255

export const MAX_ALPHA = 0.99

export const MIN_T = 1e-4

function bounds(s: Splat, width: number, height: number) {
  return {
    x0: Math.max(0, Math.floor(s.mean[0] - s.radius)),
    x1: Math.min(width - 1, Math.ceil(s.mean[0] + s.radius)),
    y0: Math.max(0, Math.floor(s.mean[1] - s.radius)),
    y1: Math.min(height - 1, Math.ceil(s.mean[1] + s.radius)),
  }
}

function power(s: Splat, dx: number, dy: number): number {
  const [a, b, c] = s.conic
  return -0.5 * (a * dx * dx + c * dy * dy) - b * dx * dy
}

export function rasterize(splats: Splat[], width: number, height: number, background: Vec3): Raster {
  const order = splats
    .map((_, i) => i)
    .filter((i) => splats[i].radius > 0)
    .sort((i, j) => splats[i].depth - splats[j].depth)
  const image = createImage(width, height)
  const T = new Float64Array(width * height).fill(1)
  const last = new Int32Array(width * height).fill(-1)
  for (let rank = 0; rank < order.length; rank++) {
    const s = splats[order[rank]]
    const { x0, x1, y0, y1 } = bounds(s, width, height)
    for (let py = y0; py <= y1; py++) {
      for (let px = x0; px <= x1; px++) {
        const p = py * width + px
        if (T[p] < MIN_T) continue
        const e = power(s, px + 0.5 - s.mean[0], py + 0.5 - s.mean[1])
        if (e > 0) continue
        const alpha = Math.min(MAX_ALPHA, s.opacity * Math.exp(e))
        if (alpha < MIN_ALPHA) continue
        for (let k = 0; k < 3; k++) image.data[p * 3 + k] += s.color[k] * alpha * T[p]
        T[p] *= 1 - alpha
        last[p] = rank
      }
    }
  }
  for (let p = 0; p < width * height; p++) {
    for (let k = 0; k < 3; k++) image.data[p * 3 + k] += T[p] * background[k]
  }
  return { image, finalT: T, last, order }
}
```

</details>

---

## Episode 18: Learning colors

**Goal**: the backward pass through blending, a numerical gradient check, and a first training loop that learns colors and opacities of 2D splats to match a picture.

### Concepts

**The 2D blob.** For fitting an image, each blob has 9 numbers in one `Float64Array` row:

```text
+---------+-----------------------+------------+
| Offset  | Content               | Activation |
+=========+=======================+============+
| 0, 1    | center x, y in pixels | none       |
| 2, 3    | log σₓ, log σ_y       | exp        |
| 4       | angle θ               | none       |
| 5, 6, 7 | red, green, blue      | none       |
| 8       | opacity logit         | sigmoid    |
+---------+-----------------------+------------+
```

plus a fixed random depth per blob (not learned; it only sets the drawing order). `toSplats` turns the rows into `Splat`s using episode 7's formulas for A, B, C, with `radius = 3 · max(σₓ, σ_y)`.

**The backward pass** (`rasterizeBackward`) takes `∂L/∂image` and returns, for every splat, `∂L/∂mean`, `∂L/∂conic` (A, B, C), `∂L/∂color` and `∂L/∂opacity`. It walks the splats back to front as in episode 12. Per-pixel arrays:

- `T`, starting at the forward pass's `finalT`,
- `after` (S in episode 12), starting at `finalT · background`.

For splat at sorted position `rank` and pixel p, skip if `rank > last[p]` (it was skipped in the forward pass because the pixel was finished). Recompute `power` and `α` with the same skip rules. Then:

```
before = T[p] / (1 − α)                          the T this splat saw
∂L/∂color += ∂L/∂C · α · before                  per channel
∂L/∂α     = Σ_channels ∂L/∂C · (c · before − after / (1 − α))
after    += c · α · before
T[p]      = before
if opacity · G > 0.99: stop here (the cap made α constant)
∂L/∂opacity += ∂L/∂α · G
∂L/∂power    = ∂L/∂α · opacity · G
then mean and conic from episode 12's formulas
```

**From splat gradients to blob gradients** (`paramGrads`): in this episode only color and opacity. Color passes straight through. For opacity, multiply by the sigmoid's derivative `o(1 − o)`. Leave the other 5 entries at 0; episode 19 fills them in.

**Gradient check.** `gradientCheck(loss, params, analytic, indices)` changes one parameter by ±h, re-runs the loss, and returns the worst relative error over the given indices. It's slow (two renders per parameter), so use it on small images with few blobs.

**Plain gradient descent**: `params[j] −= lr · grads[j]`. The loss is an average over all pixel channels, so gradients are small and the learning rate is large (200).

### Build

`raster.ts`: add

```ts
type SplatGrad = { mean: Vec2; conic: Vec3; color: Vec3; opacity: number }
function rasterizeBackward(splats: Splat[], raster: Raster, background: Vec3, dImage: Float64Array): SplatGrad[]
```

`optim.ts`:

```ts
sigmoid(x), logit(p)
mulberry32(seed): () => number          // seeded random numbers, so runs are repeatable
gaussianRandom(rng): number             // normal distribution (Box–Muller), needed in episode 20
mseLoss(rendered, target): { loss, grad }
psnr(mse)
gradientCheck(loss, params, analytic, indices, h = 1e-6): number
```

`mulberry32`:

```ts
export function mulberry32(seed: number): () => number {
  return () => {
    seed = (seed + 0x6d2b79f5) | 0
    let t = Math.imul(seed ^ (seed >>> 15), 1 | seed)
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296
  }
}
```

`fit2d.ts`:

```ts
const STRIDE = 9, MX = 0, MY = 1, LSX = 2, LSY = 3, ANGLE = 4, RED = 5, OPACITY = 8
type Blobs = { count: number; params: Float64Array; depth: Float64Array }
initBlobs(count, width, height, rng): Blobs     // random centers, σ = √(area / count) / 2, θ random, gray, opacity 0.5
toSplats(blobs): Splat[]
paramGrads(blobs, splatGrads): Float64Array    // color and opacity only, for now
forwardBackward(blobs, target, background)     // render, loss, backward: { loss, image, splatGrads, grads }
sampleTarget(width, height): Image             // the test picture: sky, sun, hills, a stick
```

`sampleTarget` draws: a vertical gradient from `(0.2, 0.4, 0.9)` at the top to `(1, 0.7, 0.3)` at the bottom; a yellow `(1, 0.85, 0.2)` sun of radius `0.13·width` centered at `(0.68·width, 0.35·height)`; green `(0.15, 0.45, 0.2)` below the line `y = 0.7·height + 4 sin(x/6)`; a brown `(0.35, 0.2, 0.1)` stick where `|x − 0.5y − 0.1·width| < 2` and `y > 0.4·height`.

### Checkpoint

`gs_18.ts`:

```ts
import assert from 'node:assert/strict'
import test from 'node:test'
import { writePng } from './image.ts'
import { gradientCheck, mulberry32, psnr } from './optim.ts'
import { forwardBackward, initBlobs, OPACITY, RED, sampleTarget, STRIDE } from './fit2d.ts'

const white: [number, number, number] = [1, 1, 1]
const colorAndOpacity = (count: number) =>
  Array.from({ length: count }, (_, i) => [RED, RED + 1, RED + 2, OPACITY].map((k) => i * STRIDE + k)).flat()

test('color and opacity gradients match finite differences', () => {
  const rng = mulberry32(7)
  const target = sampleTarget(24, 24)
  const blobs = initBlobs(10, 24, 24, rng)
  for (let i = 0; i < blobs.count; i++) blobs.params[i * STRIDE + RED] = rng()
  const { grads } = forwardBackward(blobs, target, white)
  const loss = () => forwardBackward(blobs, target, white).loss
  assert.ok(gradientCheck(loss, blobs.params, grads, colorAndOpacity(blobs.count)) < 1e-5)
})

test('gradient descent on colors and opacities lowers the loss', () => {
  const target = sampleTarget(48, 48)
  const blobs = initBlobs(144, 48, 48, mulberry32(1))
  const slots = colorAndOpacity(blobs.count)
  const first = forwardBackward(blobs, target, white).loss
  let last = first
  for (let it = 0; it < 300; it++) {
    const { loss, grads, image } = forwardBackward(blobs, target, white)
    for (const j of slots) blobs.params[j] -= 200 * grads[j]
    last = loss
    if (it === 299) writePng('gs_18.png', image)
  }
  console.log('psnr', psnr(first).toFixed(1), '->', psnr(last).toFixed(1))
  assert.ok(last < first / 2)
})
```

Open `gs_18.png`: roughly the right colors in roughly the right areas, but mottled, with pale patches and no sharp edges. The PSNR goes from about 8.6 to about 14.

### Questions

1. Try learning rates 800 and 1200. What happens, and why?
2. The PSNR stops improving around 14 dB. What limits it?
3. Why does `rasterizeBackward` skip a pixel when `rank > last[p]`, instead of recomputing whether the pixel was finished?

<details>
<summary>Answers</summary>

1. 800 ends worse than 200 and 1200 diverges (PSNR around 7.6): steps overshoot, as in episode 11's `lr = 1.1` example.
2. The blobs can't move, grow or rotate. They stay round, all the same size, wherever they started, so edges can't be sharp, the sun can't be round, and areas covered by few blobs stay pale.
3. Once T drops below the threshold it stays below, so the splats that contributed to p are exactly those up to `last[p]`. Recomputing "finished" during the backward walk would need the forward T at each step, which is what we're reconstructing.

</details>

<details>
<summary>Reference solution</summary>

`raster.ts` additions:

```ts
export type SplatGrad = {
  mean: Vec2
  conic: Vec3
  color: Vec3
  opacity: number
}

export function rasterizeBackward(
  splats: Splat[],
  raster: Raster,
  background: Vec3,
  dImage: Float64Array,
): SplatGrad[] {
  const { width, height } = raster.image
  const grads: SplatGrad[] = splats.map(() => ({ mean: [0, 0], conic: [0, 0, 0], color: [0, 0, 0], opacity: 0 }))
  const T = Float64Array.from(raster.finalT)
  const after = new Float64Array(width * height * 3)
  for (let p = 0; p < width * height; p++) {
    for (let k = 0; k < 3; k++) after[p * 3 + k] = T[p] * background[k]
  }
  for (let rank = raster.order.length - 1; rank >= 0; rank--) {
    const i = raster.order[rank]
    const s = splats[i]
    const g = grads[i]
    const { x0, x1, y0, y1 } = bounds(s, width, height)
    for (let py = y0; py <= y1; py++) {
      for (let px = x0; px <= x1; px++) {
        const p = py * width + px
        if (rank > raster.last[p]) continue
        const dx = px + 0.5 - s.mean[0]
        const dy = py + 0.5 - s.mean[1]
        const e = power(s, dx, dy)
        if (e > 0) continue
        const gauss = Math.exp(e)
        const raw = s.opacity * gauss
        const alpha = Math.min(MAX_ALPHA, raw)
        if (alpha < MIN_ALPHA) continue
        const before = T[p] / (1 - alpha)
        let dAlpha = 0
        for (let k = 0; k < 3; k++) {
          const dC = dImage[p * 3 + k]
          g.color[k] += dC * alpha * before
          dAlpha += dC * (s.color[k] * before - after[p * 3 + k] / (1 - alpha))
          after[p * 3 + k] += s.color[k] * alpha * before
        }
        T[p] = before
        if (raw > MAX_ALPHA) continue
        g.opacity += dAlpha * gauss
        const dPower = dAlpha * s.opacity * gauss
        const [a, b, c] = s.conic
        g.mean[0] += dPower * (a * dx + b * dy)
        g.mean[1] += dPower * (b * dx + c * dy)
        g.conic[0] += dPower * -0.5 * dx * dx
        g.conic[1] += dPower * -dx * dy
        g.conic[2] += dPower * -0.5 * dy * dy
      }
    }
  }
  return grads
}
```

`optim.ts` (everything except `Adam`, which comes in episode 19):

```ts
import type { Image } from './image.ts'
```

```ts
export const sigmoid = (x: number) => 1 / (1 + Math.exp(-x))

export const logit = (p: number) => Math.log(p / (1 - p))

export function mulberry32(seed: number): () => number {
  return () => {
    seed = (seed + 0x6d2b79f5) | 0
    let t = Math.imul(seed ^ (seed >>> 15), 1 | seed)
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296
  }
}

export function gaussianRandom(rng: () => number): number {
  return Math.sqrt(-2 * Math.log(1 - rng())) * Math.cos(2 * Math.PI * rng())
}

export function mseLoss(rendered: Image, target: Image): { loss: number; grad: Float64Array } {
  const n = rendered.data.length
  const grad = new Float64Array(n)
  let loss = 0
  for (let i = 0; i < n; i++) {
    const d = rendered.data[i] - target.data[i]
    loss += (d * d) / n
    grad[i] = (2 * d) / n
  }
  return { loss, grad }
}

export function psnr(mse: number): number {
  return 10 * Math.log10(1 / mse)
}

export function gradientCheck(
  loss: () => number,
  params: Float64Array,
  analytic: Float64Array,
  indices: number[],
  h = 1e-6,
): number {
  let worst = 0
  for (const j of indices) {
    const keep = params[j]
    params[j] = keep + h
    const up = loss()
    params[j] = keep - h
    const down = loss()
    params[j] = keep
    const numeric = (up - down) / (2 * h)
    const scale = Math.abs(numeric) + Math.abs(analytic[j])
    if (scale < 1e-9) continue
    worst = Math.max(worst, Math.abs(numeric - analytic[j]) / scale)
  }
  return worst
}
```

`fit2d.ts` (episode 18 version):

```ts
import type { Vec3 } from './math.ts'
import { createImage, type Image } from './image.ts'
import { Adam, gaussianRandom, logit, mseLoss, sigmoid } from './optim.ts'
import { rasterize, rasterizeBackward, type Raster, type Splat, type SplatGrad } from './raster.ts'
```

```ts
export const STRIDE = 9

export const MX = 0

export const MY = 1

export const LSX = 2

export const LSY = 3

export const ANGLE = 4

export const RED = 5

export const OPACITY = 8

export type Blobs = { count: number; params: Float64Array; depth: Float64Array }

export function initBlobs(count: number, width: number, height: number, rng: () => number): Blobs {
  const params = new Float64Array(count * STRIDE)
  const depth = new Float64Array(count)
  const size = Math.sqrt((width * height) / count) / 2
  for (let i = 0; i < count; i++) {
    const row = params.subarray(i * STRIDE, (i + 1) * STRIDE)
    row.set([rng() * width, rng() * height, Math.log(size), Math.log(size), rng() * Math.PI, 0.5, 0.5, 0.5, logit(0.5)])
    depth[i] = rng()
  }
  return { count, params, depth }
}

export function toSplats(blobs: Blobs): Splat[] {
  const splats: Splat[] = []
  for (let i = 0; i < blobs.count; i++) {
    const r = blobs.params.subarray(i * STRIDE, (i + 1) * STRIDE)
    const sx = Math.exp(r[LSX])
    const sy = Math.exp(r[LSY])
    const u = 1 / (sx * sx)
    const v = 1 / (sy * sy)
    const cos = Math.cos(r[ANGLE])
    const sin = Math.sin(r[ANGLE])
    splats.push({
      mean: [r[MX], r[MY]],
      conic: [u * cos * cos + v * sin * sin, (u - v) * sin * cos, u * sin * sin + v * cos * cos],
      radius: 3 * Math.max(sx, sy),
      color: [r[RED], r[RED + 1], r[RED + 2]],
      opacity: sigmoid(r[OPACITY]),
      depth: blobs.depth[i],
    })
  }
  return splats
}
```

```ts
export function paramGrads(blobs: Blobs, splatGrads: SplatGrad[]): Float64Array {
  const out = new Float64Array(blobs.count * STRIDE)
  for (let i = 0; i < blobs.count; i++) {
    const g = splatGrads[i]
    const o = sigmoid(blobs.params[i * STRIDE + OPACITY])
    out[i * STRIDE + RED] = g.color[0]
    out[i * STRIDE + RED + 1] = g.color[1]
    out[i * STRIDE + RED + 2] = g.color[2]
    out[i * STRIDE + OPACITY] = g.opacity * o * (1 - o)
  }
  return out
}
```

```ts
export function forwardBackward(blobs: Blobs, target: Image, background: Vec3) {
  const splats = toSplats(blobs)
  const raster: Raster = rasterize(splats, target.width, target.height, background)
  const { loss, grad } = mseLoss(raster.image, target)
  const splatGrads = rasterizeBackward(splats, raster, background, grad)
  return { loss, image: raster.image, splatGrads, grads: paramGrads(blobs, splatGrads) }
}

export function sampleTarget(width: number, height: number): Image {
  const image = createImage(width, height)
  for (let y = 0; y < height; y++) {
    for (let x = 0; x < width; x++) {
      const t = y / height
      let color: Vec3 = [0.2 + 0.8 * t, 0.4 + 0.3 * t, 0.9 - 0.6 * t]
      if (Math.hypot(x - width * 0.68, y - height * 0.35) < width * 0.13) color = [1, 0.85, 0.2]
      if (y > height * 0.7 + 4 * Math.sin(x / 6)) color = [0.15, 0.45, 0.2]
      if (Math.abs(x - y * 0.5 - width * 0.1) < 2 && y > height * 0.4) color = [0.35, 0.2, 0.1]
      image.data.set(color, (y * width + x) * 3)
    }
  }
  return image
}
```

</details>

---

## Episode 19: Learning shape and position

**Goal**: gradients for every blob parameter, checked numerically, and Adam to train them all together.

### Concepts

**Position.** `∂L/∂mean` from the rasterizer is already the gradient for offsets 0 and 1.

**Shape.** The rasterizer gives `∂L/∂A`, `∂L/∂B`, `∂L/∂C`. Episode 7 wrote A, B, C in terms of `u = 1/σₓ²`, `v = 1/σ_y²` and θ:

```
A = u c² + v s²      B = (u − v) s c      C = u s² + v c²        (c = cos θ, s = sin θ)
```

Chain rule, adding the paths through A, B and C:

```
∂L/∂u = ∂L/∂A · c² + ∂L/∂B · s c + ∂L/∂C · s²
∂L/∂v = ∂L/∂A · s² − ∂L/∂B · s c + ∂L/∂C · c²
```

With `u = exp(−2 · log σₓ)`, `∂u/∂(log σₓ) = −2u`. Same for v.

For θ, differentiate each of A, B, C:

```
∂A/∂θ = −2(u − v) s c
∂B/∂θ = (u − v)(c² − s²)
∂C/∂θ =  2(u − v) s c
```

These use only `d(sin θ)/dθ = cos θ` and `d(cos θ)/dθ = −sin θ`. Multiply each by the matching `∂L/∂A`, `∂L/∂B`, `∂L/∂C` and add.

**Adam** (episode 11). Per-slot learning rates, in each slot's own units per step:

```text
+---------------+---------------+
| Slot          | Learning rate |
+===============+===============+
| center        | 0.2 pixels    |
| log σ         | 0.01          |
| θ             | 0.02 radians  |
| color         | 0.01          |
| opacity logit | 0.05          |
+---------------+---------------+
```

### Build

`fit2d.ts`: complete `paramGrads` and add `LEARNING_RATES = [0.2, 0.2, 0.01, 0.01, 0.02, 0.01, 0.01, 0.01, 0.05]`.

`optim.ts`: add

```ts
class Adam {
  m: Float64Array; v: Float64Array; t: number
  constructor(size: number)
  step(params: Float64Array, grads: Float64Array, lr: number[]): void   // lr[i % lr.length] for parameter i
}
```

`m`, `v` and `t` are public because episode 20 copies them when blobs are added and removed.

### Checkpoint

`gs_19.ts`:

```ts
import assert from 'node:assert/strict'
import test from 'node:test'
import { writePng } from './image.ts'
import { Adam, gradientCheck, mulberry32, psnr } from './optim.ts'
import { forwardBackward, initBlobs, LEARNING_RATES, sampleTarget, STRIDE } from './fit2d.ts'

const white: [number, number, number] = [1, 1, 1]

test('every gradient matches finite differences', () => {
  const rng = mulberry32(7)
  const target = sampleTarget(24, 24)
  const blobs = initBlobs(10, 24, 24, rng)
  for (let i = 0; i < blobs.count; i++) blobs.params[i * STRIDE + 4] = rng() * 3
  const { grads } = forwardBackward(blobs, target, white)
  const loss = () => forwardBackward(blobs, target, white).loss
  const all = Array.from({ length: blobs.params.length }, (_, j) => j)
  assert.ok(gradientCheck(loss, blobs.params, grads, all) < 1e-5)
})

test('Adam fits the picture', () => {
  const target = sampleTarget(64, 64)
  const blobs = initBlobs(150, 64, 64, mulberry32(1))
  const adam = new Adam(blobs.params.length)
  let loss = 1
  for (let it = 1; it <= 1000; it++) {
    const r = forwardBackward(blobs, target, white)
    adam.step(blobs.params, r.grads, LEARNING_RATES)
    loss = r.loss
    if (it === 1000) writePng('gs_19.png', r.image)
  }
  console.log('psnr', psnr(loss).toFixed(1))
  assert.ok(psnr(loss) > 28)
})
```

Open `gs_19.png`. Expect a PSNR around 33 dB. To fit your own picture, shrink it to 64 pixels with `sips -s format png -Z 64 photo.jpg --out small.png`, load it with `readPng('small.png')`, and use it in place of `sampleTarget`.

### Questions

1. Delete the θ entry from `paramGrads` (leave it 0). What does the gradient check say, and what does the fitted picture lose?
2. Why can't plain gradient descent with a single learning rate train positions and colors together well?
3. Blobs that end up with very low opacity: what are they doing?

<details>
<summary>Answers</summary>

1. The check fails on index 4 of each row. The fit gets worse wherever an edge isn't horizontal or vertical (the stick, the hill line), because blobs can stretch only along x or y.
2. Position gradients are much larger than color gradients (a small move changes many pixels a lot). A learning rate small enough for positions barely moves colors; one large enough for colors throws positions around.
3. Nothing useful. They faded out because they were making things worse wherever they were. Episode 20 removes them.

</details>

<details>
<summary>Reference solution</summary>

```ts
export function paramGrads(blobs: Blobs, splatGrads: SplatGrad[]): Float64Array {
  const out = new Float64Array(blobs.count * STRIDE)
  for (let i = 0; i < blobs.count; i++) {
    const r = blobs.params.subarray(i * STRIDE, (i + 1) * STRIDE)
    const g = splatGrads[i]
    const u = Math.exp(-2 * r[LSX])
    const v = Math.exp(-2 * r[LSY])
    const cos = Math.cos(r[ANGLE])
    const sin = Math.sin(r[ANGLE])
    const [dA, dB, dC] = g.conic
    const du = dA * cos * cos + dB * sin * cos + dC * sin * sin
    const dv = dA * sin * sin - dB * sin * cos + dC * cos * cos
    const o = sigmoid(r[OPACITY])
    out.set([
      g.mean[0],
      g.mean[1],
      du * -2 * u,
      dv * -2 * v,
      dA * -2 * (u - v) * sin * cos + dB * (u - v) * (cos * cos - sin * sin) + dC * 2 * (u - v) * sin * cos,
      g.color[0],
      g.color[1],
      g.color[2],
      g.opacity * o * (1 - o),
    ], i * STRIDE)
  }
  return out
}

export const LEARNING_RATES = [0.2, 0.2, 0.01, 0.01, 0.02, 0.01, 0.01, 0.01, 0.05]
```

```ts
export class Adam {
  m: Float64Array
  v: Float64Array
  t = 0
  constructor(size: number) {
    this.m = new Float64Array(size)
    this.v = new Float64Array(size)
  }
  step(params: Float64Array, grads: Float64Array, lr: number[]): void {
    this.t++
    const b1 = 0.9
    const b2 = 0.999
    const c1 = 1 - b1 ** this.t
    const c2 = 1 - b2 ** this.t
    for (let i = 0; i < params.length; i++) {
      this.m[i] = b1 * this.m[i] + (1 - b1) * grads[i]
      this.v[i] = b2 * this.v[i] + (1 - b2) * grads[i] * grads[i]
      params[i] -= (lr[i % lr.length] * (this.m[i] / c1)) / (Math.sqrt(this.v[i] / c2) + 1e-8)
    }
  }
}
```

</details>

---

## Episode 20: Densification

**Goal**: add blobs where the picture needs detail and remove the useless ones, during training.

### Concepts

After each backward pass, record for every blob the length of its center's gradient, `|∂L/∂mean|`, and how many times it was visible (nonzero gradient). Every 100 steps, take the average and act:

```text
+--------------------------------------------+---------------------------------------------+
| Condition                                  | Action                                      |
+============================================+=============================================+
| opacity < 0.02                             | prune: remove it                            |
+--------------------------------------------+---------------------------------------------+
| average gradient > threshold and largest σ | clone: keep it and add an identical copy    |
| < 3 px                                     | with a new random depth                     |
+--------------------------------------------+---------------------------------------------+
| average gradient > threshold and largest σ | split: replace it with 2 blobs, centers     |
| ≥ 3 px                                     | sampled from the blob's own Gaussian, σ     |
|                                            | divided by 1.6                              |
+--------------------------------------------+---------------------------------------------+
| otherwise                                  | keep                                        |
+--------------------------------------------+---------------------------------------------+
```

To sample a point from a blob's Gaussian: draw `zₓ, z_y` from the standard normal distribution (`gaussianRandom`), scale by `σₓ, σ_y`, rotate by θ, add to the center. This is `R · S · z` from episode 8, in 2D.

Why the position gradient: a blob whose center keeps being pulled hard is in an area it can't represent. A small one there needs company (clone); a large one is covering detail it can't show (split).

Rebuild `params`, `depth` and the Adam state together. Kept blobs keep their `m` and `v`; new blobs start at 0. Cap the total (600 here) so a bad threshold can't explode the count. Densify only during the first two thirds of training, so the last steps refine a fixed set.

The threshold `2e−5` is in the loss's units. It depends on the image size, because the loss averages over pixels.

### Build

`fit2d.ts`: add

```ts
type DensifyStats = { gradSum: Float64Array; seen: Float64Array }
newStats(count): DensifyStats
trackStats(stats, splatGrads): void
type DensifyOptions = { gradThreshold: number; sizeThreshold: number; minOpacity: number; maxCount: number }
densify(blobs, adam, stats, options, rng): { blobs: Blobs; adam: Adam }
```

### Checkpoint

`gs_20.ts`:

```ts
import assert from 'node:assert/strict'
import test from 'node:test'
import { writePng } from './image.ts'
import { Adam, mulberry32, psnr } from './optim.ts'
import { densify, forwardBackward, initBlobs, LEARNING_RATES, newStats, sampleTarget, trackStats } from './fit2d.ts'

const white: [number, number, number] = [1, 1, 1]
const options = { gradThreshold: 2e-5, sizeThreshold: 3, minOpacity: 0.02, maxCount: 600 }

function train(withDensify: boolean) {
  const target = sampleTarget(64, 64)
  const rng = mulberry32(2)
  let blobs = initBlobs(60, 64, 64, rng)
  let adam = new Adam(blobs.params.length)
  let stats = newStats(blobs.count)
  let loss = 1
  for (let it = 1; it <= 1500; it++) {
    const r = forwardBackward(blobs, target, white)
    trackStats(stats, r.splatGrads)
    adam.step(blobs.params, r.grads, LEARNING_RATES)
    loss = r.loss
    if (withDensify && it % 100 === 0 && it <= 1000) {
      ;({ blobs, adam } = densify(blobs, adam, stats, options, rng))
      stats = newStats(blobs.count)
    }
    if (it === 1500) writePng(withDensify ? 'gs_20.png' : 'gs_20_plain.png', r.image)
  }
  return { count: blobs.count, psnr: psnr(loss) }
}

test('densification adds splats where the image needs them', () => {
  const plain = train(false)
  const dense = train(true)
  console.log('without', plain, 'with', dense)
  assert.ok(dense.count > plain.count)
  assert.ok(dense.psnr > plain.psnr + 1)
})
```

Compare `gs_20_plain.png` and `gs_20.png`. Expect about 29.7 dB with 60 blobs versus about 36 dB with densification (around 120 blobs).

### Questions

1. Where in the picture did densification add blobs? Write the blobs' centers into an image to check.
2. Why give a clone a new random depth instead of the same depth?
3. What goes wrong if new blobs inherit the parent's Adam `m` and `v`?

<details>
<summary>Answers</summary>

1. More than their share along edges: the sun's outline, the hill line, the stick. In the reference run, about 31% of the final blobs sit within 2 pixels of an edge, which covers only 18% of the picture. Flat areas of sky need few.
2. Depth isn't learned in this 2D setup, so the new depth is the only thing that places the copy differently in the drawing order relative to other blobs. The two copies also end up one in front of the other, which gives them different gradients, so they move apart instead of staying on top of each other.
3. `m` holds the parent's recent gradient direction, so both children would keep moving in the parent's direction for a while, though each now sits somewhere else. `v` would also make their first steps too small.

</details>

<details>
<summary>Reference solution</summary>

```ts
export type DensifyStats = { gradSum: Float64Array; seen: Float64Array }

export function newStats(count: number): DensifyStats {
  return { gradSum: new Float64Array(count), seen: new Float64Array(count) }
}

export function trackStats(stats: DensifyStats, splatGrads: SplatGrad[]): void {
  splatGrads.forEach((g, i) => {
    const norm = Math.hypot(g.mean[0], g.mean[1])
    if (norm > 0) {
      stats.gradSum[i] += norm
      stats.seen[i] += 1
    }
  })
}

export type DensifyOptions = { gradThreshold: number; sizeThreshold: number; minOpacity: number; maxCount: number }

export function densify(
  blobs: Blobs,
  adam: Adam,
  stats: DensifyStats,
  options: DensifyOptions,
  rng: () => number,
): { blobs: Blobs; adam: Adam } {
  const rows: { source: number; params: Float64Array; depth: number; fresh: boolean }[] = []
  const copy = (i: number) => blobs.params.slice(i * STRIDE, (i + 1) * STRIDE)
  for (let i = 0; i < blobs.count; i++) {
    const row = copy(i)
    if (sigmoid(row[OPACITY]) < options.minOpacity) continue
    const average = stats.seen[i] > 0 ? stats.gradSum[i] / stats.seen[i] : 0
    const room = rows.length + (blobs.count - i) < options.maxCount
    if (average <= options.gradThreshold || !room) {
      rows.push({ source: i, params: row, depth: blobs.depth[i], fresh: false })
      continue
    }
    const sx = Math.exp(row[LSX])
    const sy = Math.exp(row[LSY])
    if (Math.max(sx, sy) < options.sizeThreshold) {
      rows.push({ source: i, params: row, depth: blobs.depth[i], fresh: false })
      rows.push({ source: i, params: copy(i), depth: rng(), fresh: true })
      continue
    }
    const cos = Math.cos(row[ANGLE])
    const sin = Math.sin(row[ANGLE])
    for (let k = 0; k < 2; k++) {
      const child = copy(i)
      const zx = gaussianRandom(rng) * sx
      const zy = gaussianRandom(rng) * sy
      child[MX] += cos * zx - sin * zy
      child[MY] += sin * zx + cos * zy
      child[LSX] -= Math.log(1.6)
      child[LSY] -= Math.log(1.6)
      rows.push({ source: i, params: child, depth: rng(), fresh: true })
    }
  }
  const params = new Float64Array(rows.length * STRIDE)
  const depth = new Float64Array(rows.length)
  const next = new Adam(rows.length * STRIDE)
  next.t = adam.t
  rows.forEach((row, j) => {
    params.set(row.params, j * STRIDE)
    depth[j] = row.depth
    if (!row.fresh) {
      next.m.set(adam.m.subarray(row.source * STRIDE, (row.source + 1) * STRIDE), j * STRIDE)
      next.v.set(adam.v.subarray(row.source * STRIDE, (row.source + 1) * STRIDE), j * STRIDE)
    }
  })
  return { blobs: { count: rows.length, params, depth }, adam: next }
}
```

</details>

---

## Episode 21: Rendering a 3D scene

**Goal**: cameras, projection of 3D Gaussians to splats, view-dependent color, and a viewer that renders `toy-cat.ply` from any position.

### Concepts

For each Gaussian, `projectGaussian` does episodes 6, 8 and 10 in order:

1. Center to camera coordinates: `point_from_camera = R · mean + t`. Skip it if `z < 0.2`.
2. Skip it if the center is far outside the view: `|x/z| > 1.3 · width / (2 f_x)` (and the same for y). The original code keeps these and clamps x/z instead, so large splats just off-screen still show at the edges. Skipping is simpler, and the difference is only visible at the image border.
3. `Σ = covariance3(exp(log scale), quaternion)`.
4. `J` as a 3×3 matrix with a zero third row, `T = J · R`, `Σ_2D = T Σ Tᵀ`. Keep `a = Σ_2D[0][0] + 0.3`, `b = Σ_2D[0][1]`, `c = Σ_2D[1][1] + 0.3`.
5. `det = ac − b²`. Skip it if `det ≤ 0`. The conic is the inverse of Σ_2D, so by episode 4's 2×2 inverse it's `[c/det, −b/det, a/det]`.
6. Radius: `ceil(3 · √λ_max)` with `λ_max = mid + √max(0.1, mid² − det)`, as in the original code.
7. Center on the image: pinhole projection.
8. Color: spherical harmonics with `d = normalize(mean − camera center)`.
9. Opacity: sigmoid. Depth: z.

It returns the `Splat` and also the intermediate values (`cam`, `T`, `Σ`, the color before clamping) that the backward pass needs in episodes 22 and 23. Then `rasterize` from episode 17 draws the list.

Spherical harmonics up to degree 3 (constants from the original code's `auxiliary.h`), with `x, y, z` the direction:

```
degree 0:  C0
degree 1:  −C1·y,  C1·z,  −C1·x
degree 2:  C2[0]·xy,  C2[1]·yz,  C2[2]·(2zz − xx − yy),  C2[3]·xz,  C2[4]·(xx − yy)
degree 3:  C3[0]·y(3xx − yy),  C3[1]·xyz,  C3[2]·y(4zz − xx − yy),  C3[3]·z(2zz − 3xx − 3yy),
           C3[4]·x(4zz − xx − yy),  C3[5]·z(xx − yy),  C3[6]·x(xx − 3yy)

C2 = [1.0925484305920792, −1.0925484305920792, 0.31539156525252005, −1.0925484305920792, 0.5462742152960396]
C3 = [−0.5900435899266435, 2.890611442640554, −0.4570457994644658, 0.3731763325901154,
      −0.4570457994644658, 1.445305721320277, −0.5900435899266435]
```

Each channel's color is `0.5 + Σₖ basisₖ · coefficientₖ`, with coefficient 0 from the row's `f_dc` slot and the rest from `shRest`, then clamped at 0.

### Build

`camera.ts`:

```ts
type Camera = { R: Mat3; t: Vec3; fx: number; fy: number; cx: number; cy: number; width: number; height: number }
lookAt(eye, target, up, fovY, width, height): Camera
toCamera(camera, p): Vec3
cameraCenter(camera): Vec3
projectPoint(camera, p): [u, v, z]
```

`render3d.ts`:

```ts
C0, C1, C2, C3, NEAR = 0.2, LOW_PASS = 0.3
shBasis(degree, direction): number[]
shColor(g, i, direction): { color: Vec3; raw: Vec3 }
type Projected = { splat: Splat; visible: boolean; cam: Vec3; T: Mat3; sigma: Mat3; raw: Vec3 }
projectGaussian(g, i, camera, cameraCenter): Projected
type Render = { projected: Projected[]; raster: Raster }
render(g, camera, background): Render
```

### Checkpoint

`gs_21.ts`:

```ts
import assert from 'node:assert/strict'
import test from 'node:test'
import { lookAt, projectPoint } from './camera.ts'
import { emptyGaussians, MEAN, OPACITY, QUAT, row, SCALE, SH } from './gaussians.ts'
import { writePng } from './image.ts'
import { C0, projectGaussian, render, shBasis } from './render3d.ts'
import type { Vec3 } from './math.ts'

const camera = lookAt([0, 0, 5], [0, 0, 0], [0, 1, 0], Math.PI / 3, 64, 48)

test('the target lands in the middle of the image, up is up and right is right', () => {
  const [u, v, z] = projectPoint(camera, [0, 0, 0])
  assert.ok(Math.abs(u - 32) < 1e-9 && Math.abs(v - 24) < 1e-9 && Math.abs(z - 5) < 1e-9)
  assert.ok(projectPoint(camera, [0, 1, 0])[1] < 24)
  const fromRight = lookAt([5, 0, 0], [0, 0, 0], [0, 1, 0], Math.PI / 3, 64, 48)
  assert.ok(projectPoint(fromRight, [0, 0, -1])[0] > 32)
})

test('focal length follows from the field of view', () => {
  assert.ok(Math.abs(camera.fy - 24 / Math.tan(Math.PI / 6)) < 1e-9)
  const [, v] = projectPoint(camera, [0, 5 * Math.tan(Math.PI / 6), 0])
  assert.ok(Math.abs(v) < 1e-9)
})

function single(mean: Vec3, scale: Vec3, color: Vec3, opacityLogit: number) {
  const g = emptyGaussians(1)
  const r = row(g, 0)
  r.set(mean, MEAN)
  r.set(scale.map(Math.log), SCALE)
  r[QUAT] = 1
  r.set(color.map((c) => (c - 0.5) / C0), SH)
  r[OPACITY] = opacityLogit
  return g
}

test('a round Gaussian projects to a round splat of the expected size', () => {
  const g = single([0, 0, 0], [0.2, 0.2, 0.2], [1, 0, 0], 3)
  const p = projectGaussian(g, 0, camera, [0, 0, 5])
  const pixels = (camera.fx * 0.2) / 5
  assert.ok(Math.abs(p.splat.conic[0] - 1 / (pixels * pixels + 0.3)) < 1e-9)
  assert.ok(Math.abs(p.splat.conic[1]) < 1e-12)
  assert.deepEqual(p.splat.color, [1, 0, 0])
})

test('Gaussians behind the camera are skipped', () => {
  const g = single([0, 0, 6], [0.2, 0.2, 0.2], [1, 0, 0], 3)
  assert.equal(projectGaussian(g, 0, camera, [0, 0, 5]).visible, false)
})

test('degree 0 color is the DC term plus one half', () => {
  assert.deepEqual(shBasis(0, [0, 0, 1]), [C0])
  assert.equal(shBasis(3, [0, 0, 1]).length, 16)
})

test('render three Gaussians', () => {
  const g = emptyGaussians(3)
  const data: [Vec3, Vec3, Vec3][] = [
    [[-0.6, 0, 0], [0.5, 0.2, 0.2], [0.9, 0.2, 0.2]],
    [[0.5, 0.2, 0.5], [0.3, 0.3, 0.3], [0.2, 0.8, 0.3]],
    [[0, -0.5, -0.5], [0.2, 0.6, 0.2], [0.2, 0.3, 0.9]],
  ]
  data.forEach(([m, s, c], i) => row(g, i).set(row(single(m, s, c, 2), 0)))
  const { raster } = render(g, camera, [1, 1, 1])
  writePng('gs_21.png', raster.image)
  const [u, v] = projectPoint(camera, [0.5, 0.2, 0.5])
  const p = (Math.floor(v) * 64 + Math.floor(u)) * 3
  assert.ok(raster.image.data[p + 1] > raster.image.data[p])
  assert.ok(raster.image.data[p + 1] > raster.image.data[p + 2])
})
```

`gs_21_view.ts` frames the scene from its summary (episode 15) and renders one view:

```ts
import { lookAt } from './camera.ts'
import { writePng } from './image.ts'
import type { Vec3 } from './math.ts'
import { readPly, summarize } from './ply.ts'
import { render } from './render3d.ts'

const [path, out = 'view.png', upArg = '-1', angleArg = '0', distanceArg = '1.6'] = process.argv.slice(2)
if (!path) throw new Error('usage: node gs_21_view.ts file.ply [out.png] [up: 1 or -1] [angle in degrees] [distance]')
const g = readPly(path)
const s = summarize(g)
console.log(s)
const up: Vec3 = [0, Number(upArg), 0]
const angle = (Number(angleArg) * Math.PI) / 180
const d = s.size * Number(distanceArg)
const eye: Vec3 = [s.center[0] + d * Math.sin(angle), s.center[1] + up[1] * s.size * 0.3, s.center[2] + d * Math.cos(angle)]
const start = performance.now()
writePng(out, render(g, lookAt(eye, s.center, up, 0.8, 320, 320), [1, 1, 1]).raster.image)
console.log(`wrote ${out} in ${((performance.now() - start) / 1000).toFixed(1)}s`)
```

```
node gs_21.ts
node gs_21_view.ts toy-cat.ply cat.png -1 30
```

`cat.png` should show the cat upright, seen from 30° to its side, in a fraction of a second. If a scene comes out upside down, use `1` instead of `-1`: the up direction depends on the tool that made the file. Try other angles and distances, and try `biker.ply` or the bonsai.

### Try it: render from a photo's exact position

If you made a scene in episode 14 with COLMAP, you can render it from one of your photos' poses and compare. From `images.txt`: `R = quatToMat3([QW, QX, QY, QZ])`, `t = [TX, TY, TZ]`. From `cameras.txt` (model `PINHOLE`: `fx fy cx cy`; `SIMPLE_PINHOLE` or `SIMPLE_RADIAL`: `f cx cy ...`, use f for both and ignore the rest). To render smaller than the photo, multiply fx, fy, cx and cy by your width divided by the photo's width. This lines up only if the trainer kept COLMAP's coordinates. The original code does; with other tools, try it and see.

### Questions

1. The low-pass filter adds 0.3 pixels² to the variance. For a far-away Gaussian that projects to σ = 0.1 pixels, what's its σ after the filter? What would it look like without it?
2. Why is the color direction `mean − camera center` and not the camera's forward axis?
3. Rendering 23,000 splats at 320×320 takes well under a second. What would slow it down most at 1080p with 3 million splats?

<details>
<summary>Answers</summary>

1. `√(0.01 + 0.3) ≈ 0.56` pixels. Without it, a splat that small would light up a pixel only if its center happened to fall almost exactly on that pixel's center. Moving the camera slightly would make it appear and vanish.
2. The color should depend on the direction from which this particular blob is seen. A blob at the edge of the image is seen at an angle, not straight along the forward axis.
3. The number of splat-pixel pairs, which grows with image area and with how many splats overlap each pixel; and the sort. GPUs run the pixels in parallel, sort with a radix sort, and stop each pixel early once it's opaque (episode 25).

</details>

<details>
<summary>Reference solution</summary>

`camera.ts`:

```ts
import { cross, mulVec3, normalize, scale, sub, transpose3, add, type Mat3, type Vec3 } from './math.ts'

export type Camera = {
  R: Mat3
  t: Vec3
  fx: number
  fy: number
  cx: number
  cy: number
  width: number
  height: number
}

export function lookAt(eye: Vec3, target: Vec3, up: Vec3, fovY: number, width: number, height: number): Camera {
  const forward = normalize(sub(target, eye))
  const right = normalize(cross(forward, up))
  const down = cross(forward, right)
  const R: Mat3 = [...right, ...down, ...forward] as Mat3
  const f = height / 2 / Math.tan(fovY / 2)
  return { R, t: scale(mulVec3(R, eye), -1), fx: f, fy: f, cx: width / 2, cy: height / 2, width, height }
}

export function toCamera(camera: Camera, p: Vec3): Vec3 {
  return add(mulVec3(camera.R, p), camera.t)
}

export function cameraCenter(camera: Camera): Vec3 {
  return scale(mulVec3(transpose3(camera.R), camera.t), -1)
}

export function projectPoint(camera: Camera, p: Vec3): [number, number, number] {
  const [x, y, z] = toCamera(camera, p)
  return [camera.fx * (x / z) + camera.cx, camera.fy * (y / z) + camera.cy, z]
}
```

`render3d.ts` (forward pass; the backward pass comes in episodes 22 and 23):

```ts
import { covariance3, diag3, mul3, normalize, quatToMat3, sub, transpose3, type Mat3, type Quat, type Vec3 } from './math.ts'
import { cameraCenter, toCamera, type Camera } from './camera.ts'
import { MEAN, OPACITY, QUAT, restCount, row, SCALE, SH, STRIDE, type Gaussians } from './gaussians.ts'
import { rasterize, rasterizeBackward, type Raster, type Splat } from './raster.ts'
```

```ts
export const C0 = 0.28209479177387814

export const C1 = 0.4886025119029199

export const C2 = [1.0925484305920792, -1.0925484305920792, 0.31539156525252005, -1.0925484305920792, 0.5462742152960396]

export const C3 = [
  -0.5900435899266435, 2.890611442640554, -0.4570457994644658, 0.3731763325901154,
  -0.4570457994644658, 1.445305721320277, -0.5900435899266435,
]

export const NEAR = 0.2

export const LOW_PASS = 0.3

export function shBasis(degree: number, d: Vec3): number[] {
  const [x, y, z] = d
  const b = [C0]
  if (degree > 0) b.push(-C1 * y, C1 * z, -C1 * x)
  if (degree > 1) {
    const [xx, yy, zz] = [x * x, y * y, z * z]
    b.push(C2[0] * x * y, C2[1] * y * z, C2[2] * (2 * zz - xx - yy), C2[3] * x * z, C2[4] * (xx - yy))
  }
  if (degree > 2) {
    const [xx, yy, zz] = [x * x, y * y, z * z]
    b.push(
      C3[0] * y * (3 * xx - yy),
      C3[1] * x * y * z,
      C3[2] * y * (4 * zz - xx - yy),
      C3[3] * z * (2 * zz - 3 * xx - 3 * yy),
      C3[4] * x * (4 * zz - xx - yy),
      C3[5] * z * (xx - yy),
      C3[6] * x * (xx - 3 * yy),
    )
  }
  return b
}

export function shColor(g: Gaussians, i: number, direction: Vec3): { color: Vec3; raw: Vec3 } {
  const r = row(g, i)
  const basis = shBasis(g.shDegree, direction)
  const rest = restCount(g.shDegree)
  const raw: Vec3 = [0.5, 0.5, 0.5]
  for (let c = 0; c < 3; c++) {
    raw[c] += basis[0] * r[SH + c]
    for (let k = 1; k < basis.length; k++) raw[c] += basis[k] * g.shRest[(i * rest + k - 1) * 3 + c]
  }
  return { color: [Math.max(0, raw[0]), Math.max(0, raw[1]), Math.max(0, raw[2])], raw }
}

export type Projected = {
  splat: Splat
  visible: boolean
  cam: Vec3
  T: Mat3
  sigma: Mat3
  raw: Vec3
}

const hidden: Splat = { mean: [0, 0], conic: [0, 0, 0], radius: 0, color: [0, 0, 0], opacity: 0, depth: 0 }

export function projectGaussian(g: Gaussians, i: number, camera: Camera, center: Vec3): Projected {
  const r = row(g, i)
  const mean: Vec3 = [r[MEAN], r[MEAN + 1], r[MEAN + 2]]
  const cam = toCamera(camera, mean)
  const [x, y, z] = cam
  const none = { splat: hidden, visible: false, cam, T: diag3([0, 0, 0]), sigma: diag3([0, 0, 0]), raw: [0, 0, 0] as Vec3 }
  if (z < NEAR) return none
  const limitX = (1.3 * camera.width) / (2 * camera.fx)
  const limitY = (1.3 * camera.height) / (2 * camera.fy)
  if (Math.abs(x / z) > limitX || Math.abs(y / z) > limitY) return none
  const s: Vec3 = [Math.exp(r[SCALE]), Math.exp(r[SCALE + 1]), Math.exp(r[SCALE + 2])]
  const q: Quat = [r[QUAT], r[QUAT + 1], r[QUAT + 2], r[QUAT + 3]]
  const sigma = covariance3(s, q)
  const { fx, fy } = camera
  const J: Mat3 = [fx / z, 0, (-fx * x) / (z * z), 0, fy / z, (-fy * y) / (z * z), 0, 0, 0]
  const T = mul3(J, camera.R)
  const cov = mul3(mul3(T, sigma), transpose3(T))
  const a = cov[0] + LOW_PASS
  const b = cov[1]
  const c = cov[4] + LOW_PASS
  const det = a * c - b * b
  if (det <= 0) return none
  const mid = (a + c) / 2
  const lambda = mid + Math.sqrt(Math.max(0.1, mid * mid - det))
  const { color, raw } = shColor(g, i, normalize(sub(mean, center)))
  return {
    splat: {
      mean: [fx * (x / z) + camera.cx, fy * (y / z) + camera.cy],
      conic: [c / det, -b / det, a / det],
      radius: Math.ceil(3 * Math.sqrt(lambda)),
      color,
      opacity: 1 / (1 + Math.exp(-r[OPACITY])),
      depth: z,
    },
    visible: true,
    cam,
    T,
    sigma,
    raw,
  }
}

export type Render = { projected: Projected[]; raster: Raster }

export function render(g: Gaussians, camera: Camera, background: Vec3): Render {
  const center = cameraCenter(camera)
  const projected = Array.from({ length: g.count }, (_, i) => projectGaussian(g, i, camera, center))
  const raster = rasterize(projected.map((p) => p.splat), camera.width, camera.height, background)
  return { projected, raster }
}
```

</details>

---

## Episode 22: Training in 3D: positions, colors, opacities

**Goal**: train 3D Gaussians from images of a scene, learning positions, colors and opacities, and render a view that wasn't in the training set.

### Concepts

**The scene.** Training needs images with known cameras. `scene.ts` (given below) ray-traces four colored spheres, lit from above, for any camera. `orbitCameras` places cameras in a ring around the origin at a few heights. 30 of them are the training photos; a camera at a different position checks the result.

**Initialization.** Random centers in a cube, all scales 0.08, no rotation, gray (degree-0 coefficient 0), opacity 0.1.

**The backward pass, part 1.** The rasterizer gives `∂L/∂mean₂D`, `∂L/∂conic`, `∂L/∂color` and `∂L/∂opacity` per splat. In this episode:

- **Color**: `color = max(0, 0.5 + C0 · sh)`, so `∂L/∂sh = C0 · ∂L/∂color` where the color wasn't clamped, else 0.
- **Opacity**: times `o(1 − o)`.
- **Position, through the splat center only**: `u = f_x x/z + c_x` and `v = f_y y/z + c_y`, so
  ```
  ∂L/∂x = ∂L/∂u · f_x/z
  ∂L/∂y = ∂L/∂v · f_y/z
  ∂L/∂z = −∂L/∂u · f_x x/z² − ∂L/∂v · f_y y/z²
  ```
  then to world coordinates with `∂L/∂point_in_world = Rᵀ · ∂L/∂point_from_camera` (episode 12, rule 1).

The position also changes the splat's shape (J depends on x, y, z), and this episode ignores that path. The gradient check shows the result: exact for color and opacity, wrong for position. Training still works, because the center path is the larger one. Episode 23 adds the shape path.

**Learning rates** (per step, Adam):

```text
+-------+-------------------+-------------------+
| Slots | What              | Rate              |
+=======+===================+===================+
| 0–2   | center            | 0.002 world units |
| 3–5   | log scale         | 0.01              |
| 6–9   | quaternion        | 0.005             |
| 10–12 | color coefficient | 0.02              |
| 13    | opacity logit     | 0.05              |
+-------+-------------------+-------------------+
```

In this episode the scale and rotation rates are set to 0 in the test.

### Build

`scene.ts` is given:

```ts
import { add, dot, mulVec3, normalize, scale, sub, transpose3, type Vec3 } from './math.ts'
import { cameraCenter, lookAt, type Camera } from './camera.ts'
import { createImage, type Image } from './image.ts'

export type Sphere = { center: Vec3; radius: number; color: Vec3 }

export const SPHERES: Sphere[] = [
  { center: [0, 0, 0], radius: 0.6, color: [0.9, 0.2, 0.15] },
  { center: [0.75, -0.35, 0.3], radius: 0.35, color: [0.2, 0.7, 0.25] },
  { center: [-0.6, -0.45, 0.45], radius: 0.3, color: [0.2, 0.35, 0.9] },
  { center: [0.1, 0.65, -0.4], radius: 0.25, color: [0.95, 0.8, 0.2] },
]

const LIGHT = normalize([0.5, -1, -0.6])

function shade(origin: Vec3, direction: Vec3, spheres: Sphere[], background: Vec3): Vec3 {
  let best = Infinity
  let color = background
  for (const s of spheres) {
    const oc = sub(origin, s.center)
    const b = dot(oc, direction)
    const c = dot(oc, oc) - s.radius * s.radius
    const disc = b * b - c
    if (disc < 0) continue
    const t = -b - Math.sqrt(disc)
    if (t <= 0 || t >= best) continue
    best = t
    const normal = normalize(sub(add(origin, scale(direction, t)), s.center))
    color = scale(s.color, 0.35 + 0.65 * Math.max(0, -dot(normal, LIGHT)))
  }
  return color
}

export function raytrace(camera: Camera, spheres: Sphere[], background: Vec3, samples = 2): Image {
  const image = createImage(camera.width, camera.height)
  const origin = cameraCenter(camera)
  const toWorld = transpose3(camera.R)
  for (let py = 0; py < camera.height; py++) {
    for (let px = 0; px < camera.width; px++) {
      const sum: Vec3 = [0, 0, 0]
      for (let sy = 0; sy < samples; sy++) {
        for (let sx = 0; sx < samples; sx++) {
          const u = (px + (sx + 0.5) / samples - camera.cx) / camera.fx
          const v = (py + (sy + 0.5) / samples - camera.cy) / camera.fy
          const direction = normalize(mulVec3(toWorld, [u, v, 1]))
          const c = shade(origin, direction, spheres, background)
          for (let k = 0; k < 3; k++) sum[k] += c[k] / (samples * samples)
        }
      }
      image.data.set(sum, (py * camera.width + px) * 3)
    }
  }
  return image
}

export function orbitCameras(count: number, distance: number, size: number, elevations: number[]): Camera[] {
  const cameras: Camera[] = []
  for (let i = 0; i < count; i++) {
    const azimuth = (2 * Math.PI * i) / count
    const elevation = elevations[i % elevations.length]
    const eye: Vec3 = [
      distance * Math.cos(elevation) * Math.sin(azimuth),
      distance * Math.sin(elevation),
      distance * Math.cos(elevation) * Math.cos(azimuth),
    ]
    cameras.push(lookAt(eye, [0, 0, 0], [0, 1, 0], (50 * Math.PI) / 180, size, size))
  }
  return cameras
}
```

`train3d.ts`: `initRandom(count, extent, rng)` and `LEARNING_RATES_3D`.

`render3d.ts`: add

```ts
backward(g, camera, result: Render, background, dImage): { grads: Float64Array; splatGrads: SplatGrad[] }
```

`grads` has 14 entries per Gaussian, matching `params`. Skip invisible Gaussians.

### Checkpoint

`gs_22.ts`:

```ts
import assert from 'node:assert/strict'
import test from 'node:test'
import { lookAt } from './camera.ts'
import { MEAN, OPACITY, row, SH, STRIDE } from './gaussians.ts'
import { writePng } from './image.ts'
import { Adam, gradientCheck, mseLoss, mulberry32, psnr } from './optim.ts'
import { backward } from './render3d.ts'
import { render } from './render3d.ts'
import { orbitCameras, raytrace, SPHERES } from './scene.ts'
import { initRandom, LEARNING_RATES_3D } from './train3d.ts'

const white: [number, number, number] = [1, 1, 1]

test('color and opacity gradients match finite differences', () => {
  const rng = mulberry32(3)
  const g = initRandom(6, 0.5, rng)
  for (let i = 0; i < g.count; i++) {
    row(g, i)[OPACITY] = 0.5
    for (let k = 0; k < 3; k++) row(g, i)[SH + k] = rng() - 0.5
  }
  const camera = lookAt([0.3, 0.4, 2.5], [0, 0, 0], [0, 1, 0], 0.9, 24, 24)
  const target = raytrace(camera, SPHERES, white, 1)
  const result = render(g, camera, white)
  const { grads } = backward(g, camera, result, white, mseLoss(result.raster.image, target).grad)
  const loss = () => mseLoss(render(g, camera, white).raster.image, target).loss
  const slots = (offsets: number[]) => Array.from({ length: g.count }, (_, i) => offsets.map((k) => i * STRIDE + k)).flat()
  assert.ok(gradientCheck(loss, g.params, grads, slots([SH, SH + 1, SH + 2, OPACITY])) < 1e-5)
  const meanError = gradientCheck(loss, g.params, grads, slots([MEAN, MEAN + 1, MEAN + 2]))
  console.log('position gradient error without the covariance term', meanError.toFixed(3))
})

test('positions, colors and opacities learn the scene', () => {
  const rng = mulberry32(5)
  const cameras = orbitCameras(30, 4, 64, [0.15, 0.5, -0.1])
  const targets = cameras.map((c) => raytrace(c, SPHERES, white))
  const unseen = lookAt([2.2, 1.8, 2.6], [0, 0, 0], [0, 1, 0], (50 * Math.PI) / 180, 64, 64)
  const unseenTarget = raytrace(unseen, SPHERES, white)
  const g = initRandom(600, 1.2, rng)
  const adam = new Adam(g.params.length)
  const rates = LEARNING_RATES_3D.map((lr, k) => (k >= 3 && k < 10 ? 0 : lr))
  for (let it = 1; it <= 2000; it++) {
    const v = Math.floor(rng() * cameras.length)
    const result = render(g, cameras[v], white)
    const { grad } = mseLoss(result.raster.image, targets[v])
    adam.step(g.params, backward(g, cameras[v], result, white, grad).grads, rates)
  }
  const image = render(g, unseen, white).raster.image
  writePng('gs_22.png', image)
  const score = psnr(mseLoss(image, unseenTarget).loss)
  console.log('unseen view psnr', score.toFixed(1))
  assert.ok(score > 24)
})
```

About 8 seconds. Expect a position gradient error printed near 1 (some entries are completely wrong) and an unseen-view PSNR around 27. Open `gs_22.png` and compare it with a ray-traced image from the same camera.

### Questions

1. Why is the position gradient's relative error so large, when the center path is supposedly the larger part?
2. The splats can't change size or shape here. How do they cover a big sphere anyway?
3. Why does the test score a camera that's not among the 30 training cameras?

<details>
<summary>Answers</summary>

1. The check reports the worst entry. For a Gaussian whose center path is small (a large splat mostly overlapping others, or one near the edge), the missing shape path dominates, and the analytic value can even have the wrong sign.
2. Many overlapping splats of the fixed size, with opacities adjusted. The edges come out softer than with fitted shapes.
3. Matching the training images can be done by putting splats anywhere along each training camera's line of sight. Only a different viewpoint shows whether they ended up in the right 3D place.

</details>

<details>
<summary>Reference solution</summary>

`train3d.ts` (start):

```ts
import type { Vec3 } from './math.ts'
import { quatToMat3 } from './math.ts'
import type { Camera } from './camera.ts'
import type { Image } from './image.ts'
import { Adam, gaussianRandom, logit, mseLoss, sigmoid } from './optim.ts'
import { emptyGaussians, MEAN, OPACITY, QUAT, row, SCALE, STRIDE, type Gaussians } from './gaussians.ts'
import { backward, render } from './render3d.ts'
```

```ts
export function initRandom(count: number, extent: number, rng: () => number): Gaussians {
  const g = emptyGaussians(count)
  for (let i = 0; i < count; i++) {
    const r = row(g, i)
    for (let k = 0; k < 3; k++) {
      r[MEAN + k] = (rng() * 2 - 1) * extent
      r[SCALE + k] = Math.log(0.08)
    }
    r[QUAT] = 1
    r[OPACITY] = logit(0.1)
  }
  return g
}

export const LEARNING_RATES_3D = [0.002, 0.002, 0.002, 0.01, 0.01, 0.01, 0.005, 0.005, 0.005, 0.005, 0.02, 0.02, 0.02, 0.05]
```

`render3d.ts`, the episode 22 `backward`:

```ts
export function backward(g: Gaussians, camera: Camera, result: Render, background: Vec3, dImage: Float64Array) {
  const splatGrads = rasterizeBackward(result.projected.map((p) => p.splat), result.raster, background, dImage)
  const grads = new Float64Array(g.count * STRIDE)
  const { fx, fy } = camera
  const Rt = transpose3(camera.R)
  for (let i = 0; i < g.count; i++) {
    const p = result.projected[i]
    if (!p.visible) continue
    const sg = splatGrads[i]
    const out = grads.subarray(i * STRIDE, (i + 1) * STRIDE)
    for (let c = 0; c < 3; c++) out[SH + c] = p.raw[c] > 0 ? C0 * sg.color[c] : 0
    const o = p.splat.opacity
    out[OPACITY] = sg.opacity * o * (1 - o)
    const [x, y, z] = p.cam
    const dCam: Vec3 = [
      (sg.mean[0] * fx) / z,
      (sg.mean[1] * fy) / z,
      (-sg.mean[0] * fx * x) / (z * z) - (sg.mean[1] * fy * y) / (z * z),
    ]
    for (let k = 0; k < 3; k++) out[MEAN + k] = Rt[k * 3] * dCam[0] + Rt[k * 3 + 1] * dCam[1] + Rt[k * 3 + 2] * dCam[2]
  }
  return { grads, splatGrads }
}
```

</details>

---

## Episode 23: Training in 3D: shape

**Goal**: the complete backward pass through the projection, checked numerically for all 14 parameters, and training of scales and rotations.

### Concepts

This is episode 12's full chain, in code. Per visible Gaussian:

1. **Conic to Σ_2D.** Build `K = [[A, B], [B, C]]` and the matrix gradient `G_K = [[∂A, ∂B/2], [∂B/2, ∂C]]`. Then `G_Σ = −K G_K K` (rule 3). The 0.3 low-pass doesn't change derivatives.
2. **Σ_2D to T and Σ.** Put `G_Σ` in the top-left of a 3×3 matrix G (zeros elsewhere). Then `∂L/∂T = 2 G T Σ` and `∂L/∂Σ = Tᵀ G T` (rule 2).
3. **T to J.** `T = J W` with W fixed, so `∂L/∂J = ∂L/∂T · Wᵀ` (rule 1).
4. **J to camera position.** Add to episode 22's center path:
   ```
   ∂L/∂x += ∂L/∂J₀₂ · (−f_x/z²)
   ∂L/∂y += ∂L/∂J₁₂ · (−f_y/z²)
   ∂L/∂z += ∂L/∂J₀₀ · (−f_x/z²) + ∂L/∂J₀₂ · (2 f_x x/z³) + ∂L/∂J₁₁ · (−f_y/z²) + ∂L/∂J₁₂ · (2 f_y y/z³)
   ```
   (Entry `[r][c]` of a row-major 3×3 is index `3r + c`: J₀₂ is index 2, J₁₁ is 4, J₁₂ is 5.)
5. **Σ to M.** `M = R S`, `∂L/∂M = 2 · ∂L/∂Σ · M` (rule 2).
6. **M to scale.** `∂L/∂s_j = Σᵢ ∂L/∂M[i][j] · R[i][j]`, then times `s_j` for the log.
7. **M to rotation.** `∂L/∂R[i][j] = ∂L/∂M[i][j] · s_j`. Then each entry of R's formula differentiated with respect to w, x, y, z of the normalized quaternion; for example `∂R₀₀/∂y = −4y`, `∂R₀₁/∂w = −2z`. Finally the normalization step from episode 12.

Step 7 is the longest to write out. Work out one column of partial derivatives at a time from the matrix in episode 5, and let the gradient check find mistakes.

`train3d.ts` gets `step(g, camera, target, background)`: render, loss, backward, returning `{ loss, grads, splatGrads, image, visible }`.

### Build

`render3d.ts`: replace `backward` with the full version. `train3d.ts`: add `step`.

### Checkpoint

`gs_23.ts`:

```ts
import assert from 'node:assert/strict'
import test from 'node:test'
import { lookAt } from './camera.ts'
import { OPACITY, QUAT, row, SCALE, SH } from './gaussians.ts'
import { writePng } from './image.ts'
import { Adam, gradientCheck, mseLoss, mulberry32, psnr } from './optim.ts'
import { backward, render } from './render3d.ts'
import { orbitCameras, raytrace, SPHERES } from './scene.ts'
import { initRandom, LEARNING_RATES_3D, step } from './train3d.ts'

const white: [number, number, number] = [1, 1, 1]

test('every gradient matches finite differences', () => {
  const rng = mulberry32(3)
  const g = initRandom(6, 0.5, rng)
  for (let i = 0; i < g.count; i++) {
    const r = row(g, i)
    for (let k = 0; k < 4; k++) r[QUAT + k] = rng() - 0.5
    for (let k = 0; k < 3; k++) {
      r[SCALE + k] = Math.log(0.15 + 0.3 * rng())
      r[SH + k] = rng() - 0.5
    }
    r[OPACITY] = 0.5
  }
  const camera = lookAt([0.3, 0.4, 2.5], [0, 0, 0], [0, 1, 0], 0.9, 24, 24)
  const target = raytrace(camera, SPHERES, white, 1)
  const result = render(g, camera, white)
  const { grads } = backward(g, camera, result, white, mseLoss(result.raster.image, target).grad)
  const loss = () => mseLoss(render(g, camera, white).raster.image, target).loss
  const all = Array.from({ length: g.params.length }, (_, j) => j)
  assert.ok(gradientCheck(loss, g.params, grads, all) < 1e-4)
})

test('learning shape as well beats learning positions alone', () => {
  const rng = mulberry32(5)
  const cameras = orbitCameras(30, 4, 64, [0.15, 0.5, -0.1])
  const targets = cameras.map((c) => raytrace(c, SPHERES, white))
  const unseen = lookAt([2.2, 1.8, 2.6], [0, 0, 0], [0, 1, 0], (50 * Math.PI) / 180, 64, 64)
  const unseenTarget = raytrace(unseen, SPHERES, white)
  const g = initRandom(600, 1.2, rng)
  const adam = new Adam(g.params.length)
  for (let it = 1; it <= 2000; it++) {
    const v = Math.floor(rng() * cameras.length)
    adam.step(g.params, step(g, cameras[v], targets[v], white).grads, LEARNING_RATES_3D)
  }
  const image = render(g, unseen, white).raster.image
  writePng('gs_23.png', image)
  const score = psnr(mseLoss(image, unseenTarget).loss)
  console.log('unseen view psnr', score.toFixed(1))
  assert.ok(score > 28)
})
```

The gradient check now passes for all 14 slots. The unseen-view PSNR should go from about 27 to about 30.6.

### Questions

1. In step 2, why is it `2 G T Σ` and not `G T Σ`?
2. If you get the quaternion gradient's sign wrong for one component, what does the gradient check report, and would training notice?
3. The test's gradient check uses random rotations and different scales per axis. Why not the initial Gaussians (round, no rotation)?

<details>
<summary>Answers</summary>

1. T appears twice in `T Σ Tᵀ`. Each occurrence contributes `G T Σ` (using that G and Σ are symmetric), and the two add.
2. A relative error near 1 for that quaternion slot. Training would still run, with rotations drifting the wrong way; the loss would end higher, but nothing would crash. That's why the check matters.
3. For a round Gaussian with no rotation, many derivatives are exactly 0 or equal by symmetry (rotating a sphere changes nothing). A wrong formula can give the right answer there. Random shapes and rotations exercise every term.

</details>

<details>
<summary>Reference solution</summary>

`render3d.ts`, the full `backward` (with a helper that averages a matrix with its transpose):

```ts
function sym3(m: Mat3): Mat3 {
  return m.map((_, k) => (m[k] + m[(k % 3) * 3 + Math.floor(k / 3)]) / 2) as Mat3
}

export function backward(g: Gaussians, camera: Camera, result: Render, background: Vec3, dImage: Float64Array) {
  const splatGrads = rasterizeBackward(result.projected.map((p) => p.splat), result.raster, background, dImage)
  const grads = new Float64Array(g.count * STRIDE)
  const { fx, fy } = camera
  for (let i = 0; i < g.count; i++) {
    const p = result.projected[i]
    if (!p.visible) continue
    const sg = splatGrads[i]
    const r = row(g, i)
    const out = grads.subarray(i * STRIDE, (i + 1) * STRIDE)
    for (let c = 0; c < 3; c++) out[SH + c] = p.raw[c] > 0 ? C0 * sg.color[c] : 0
    const o = p.splat.opacity
    out[OPACITY] = sg.opacity * o * (1 - o)

    const [A, B, C] = p.splat.conic
    const K = [A, B, B, C]
    const gK = [sg.conic[0], sg.conic[1] / 2, sg.conic[1] / 2, sg.conic[2]]
    const kg = [K[0] * gK[0] + K[1] * gK[2], K[0] * gK[1] + K[1] * gK[3], K[2] * gK[0] + K[3] * gK[2], K[2] * gK[1] + K[3] * gK[3]]
    const gS = [
      -(kg[0] * K[0] + kg[1] * K[2]), -(kg[0] * K[1] + kg[1] * K[3]),
      -(kg[2] * K[0] + kg[3] * K[2]), -(kg[2] * K[1] + kg[3] * K[3]),
    ]
    const G: Mat3 = [gS[0], gS[1], 0, gS[2], gS[3], 0, 0, 0, 0]
    const dT = mul3(mul3(G, p.T), p.sigma).map((v) => 2 * v) as Mat3
    const dSigma = sym3(mul3(mul3(transpose3(p.T), G), p.T))
    const dJ = mul3(dT, transpose3(camera.R))

    const [x, y, z] = p.cam
    const dCam: Vec3 = [
      (sg.mean[0] * fx) / z + dJ[2] * (-fx / (z * z)),
      (sg.mean[1] * fy) / z + dJ[5] * (-fy / (z * z)),
      (-sg.mean[0] * fx * x) / (z * z) - (sg.mean[1] * fy * y) / (z * z)
        + dJ[0] * (-fx / (z * z)) + dJ[2] * ((2 * fx * x) / (z * z * z))
        + dJ[4] * (-fy / (z * z)) + dJ[5] * ((2 * fy * y) / (z * z * z)),
    ]
    const Rt = transpose3(camera.R)
    for (let k = 0; k < 3; k++) out[MEAN + k] = Rt[k * 3] * dCam[0] + Rt[k * 3 + 1] * dCam[1] + Rt[k * 3 + 2] * dCam[2]

    const s: Vec3 = [Math.exp(r[SCALE]), Math.exp(r[SCALE + 1]), Math.exp(r[SCALE + 2])]
    const q: Quat = [r[QUAT], r[QUAT + 1], r[QUAT + 2], r[QUAT + 3]]
    const rot = quatToMat3(q)
    const M = mul3(rot, diag3(s))
    const dM = mul3(dSigma, M).map((v) => 2 * v) as Mat3
    for (let j = 0; j < 3; j++) {
      const ds = dM[j] * rot[j] + dM[3 + j] * rot[3 + j] + dM[6 + j] * rot[6 + j]
      out[SCALE + j] = ds * s[j]
    }
    const dR = dM.map((v, k) => v * s[k % 3]) as Mat3
    const n = Math.hypot(...q)
    const [w, qx, qy, qz] = q.map((v) => v / n)
    const dqn = [
      2 * (-qz * dR[1] + qy * dR[2] + qz * dR[3] - qx * dR[5] - qy * dR[6] + qx * dR[7]),
      2 * (qy * dR[1] + qz * dR[2] + qy * dR[3] - 2 * qx * dR[4] - w * dR[5] + qz * dR[6] + w * dR[7] - 2 * qx * dR[8]),
      2 * (-2 * qy * dR[0] + qx * dR[1] + w * dR[2] + qx * dR[3] + qz * dR[5] - w * dR[6] + qz * dR[7] - 2 * qy * dR[8]),
      2 * (-2 * qz * dR[0] - w * dR[1] + qx * dR[2] + w * dR[3] - 2 * qz * dR[4] + qy * dR[5] + qx * dR[6] + qy * dR[7]),
    ]
    const qn = [w, qx, qy, qz]
    const along = dqn.reduce((acc, v, k) => acc + v * qn[k], 0)
    for (let k = 0; k < 4; k++) out[QUAT + k] = (dqn[k] - qn[k] * along) / n
  }
  return { grads, splatGrads }
}
```

`train3d.ts`:

```ts
export function step(g: Gaussians, camera: Camera, target: Image, background: Vec3) {
  const result = render(g, camera, background)
  const { loss, grad } = mseLoss(result.raster.image, target)
  const { grads, splatGrads } = backward(g, camera, result, background, grad)
  return { loss, grads, splatGrads, image: result.raster.image, visible: result.projected.map((p) => p.visible) }
}
```

</details>

---

## Episode 24: Densify, export, view

**Goal**: densification in 3D, then save your trained scene as a `.ply` and open it in SuperSplat.

### Concepts

Densification works as in episode 20, with 3D details:

- Track `|∂L/∂mean₂D|` (the screen-space center gradient), only for steps where the Gaussian was visible.
- Clone if the largest scale is below 0.06 world units; otherwise split into 2, sampling centers with `R · (s ⊙ z)` where z is 3 standard normal numbers and `⊙` multiplies entry by entry. Divide the children's scales by 1.6.
- Prune below opacity 0.01. Cap at 3000.
- Every 200 steps from step 400 to step 2000 of 3000.

**Writing `.ply`.** The same layout the reader expects: `x y z nx ny nz f_dc_0..2`, then `f_rest_*` if the degree is above 0 (channel by channel), then `opacity scale_0..2 rot_0..3`, all `float`, with normals written as 0. Our parameters are already in stored form, so they're written as they are.

### Build

`train3d.ts`: `Stats3D`, `newStats3D`, `trackStats3D`, `Densify3DOptions`, `densify3D`. `ply.ts`: `writePly(path, g)`.

### Checkpoint

`gs_24.ts`:

```ts
import assert from 'node:assert/strict'
import test from 'node:test'
import { lookAt } from './camera.ts'
import { writePng } from './image.ts'
import { Adam, mseLoss, mulberry32, psnr } from './optim.ts'
import { readPly, writePly } from './ply.ts'
import { render } from './render3d.ts'
import { orbitCameras, raytrace, SPHERES } from './scene.ts'
import { densify3D, initRandom, LEARNING_RATES_3D, newStats3D, step, trackStats3D } from './train3d.ts'

const white: [number, number, number] = [1, 1, 1]
const options = { gradThreshold: 6e-6, sizeThreshold: 0.06, minOpacity: 0.01, maxCount: 3000 }

test('densify, then export a file other tools can open', () => {
  const rng = mulberry32(5)
  const cameras = orbitCameras(30, 4, 64, [0.15, 0.5, -0.1])
  const targets = cameras.map((c) => raytrace(c, SPHERES, white))
  const unseen = lookAt([2.2, 1.8, 2.6], [0, 0, 0], [0, 1, 0], (50 * Math.PI) / 180, 64, 64)
  const unseenTarget = raytrace(unseen, SPHERES, white)
  let g = initRandom(400, 1.2, rng)
  let adam = new Adam(g.params.length)
  let stats = newStats3D(g.count)
  for (let it = 1; it <= 3000; it++) {
    const v = Math.floor(rng() * cameras.length)
    const r = step(g, cameras[v], targets[v], white)
    trackStats3D(stats, r.splatGrads, r.visible)
    adam.step(g.params, r.grads, LEARNING_RATES_3D)
    if (it % 200 === 0 && it >= 400 && it <= 2000) {
      ;({ g, adam } = densify3D(g, adam, stats, options, rng))
      stats = newStats3D(g.count)
    }
  }
  const image = render(g, unseen, white).raster.image
  writePng('gs_24.png', image)
  const score = psnr(mseLoss(image, unseenTarget).loss)
  console.log('count', g.count, 'unseen view psnr', score.toFixed(1))
  assert.ok(g.count > 400)
  assert.ok(score > 32)
  writePly('spheres.ply', g)
  const back = readPly('spheres.ply')
  assert.equal(back.count, g.count)
  const again = render(back, unseen, white).raster.image
  assert.ok(psnr(mseLoss(again, image).loss) > 50)
})
```

About 15 seconds. Expect around 1,060 Gaussians and an unseen-view PSNR around 33. Drag `spheres.ply` into [SuperSplat](https://superspl.at/editor) and orbit around it. Look at the spheres from directions the training cameras didn't cover: straight down from the top, and from below.

### Questions

1. The training cameras are on rings at three heights. What do you expect to see from directly above and below in SuperSplat?
2. Why track the screen-space center gradient for densification rather than the 3D position gradient?
3. Your trained Gaussians only have degree-0 color. Would adding degree 1 help this scene? Which scene property would make it matter?

<details>
<summary>Answers</summary>

1. The tops and bottoms are less constrained: expect blur, wrong colors or stray Gaussians there. The same effect as in episode 14's question 3.
2. The original code does it this way too. Screen space measures how much the Gaussian wants to move in the images, which is comparable across Gaussians near and far. A 3D gradient is larger for Gaussians close to the cameras just because of perspective.
3. Little: the spheres' shading depends on the light direction, not the viewing direction, so their color is the same from every camera. Shiny surfaces or reflections would need it.

</details>

<details>
<summary>Reference solution</summary>

`train3d.ts`:

```ts
export type Stats3D = { gradSum: Float64Array; seen: Float64Array }

export function newStats3D(count: number): Stats3D {
  return { gradSum: new Float64Array(count), seen: new Float64Array(count) }
}

export function trackStats3D(stats: Stats3D, splatGrads: { mean: [number, number] }[], visible: boolean[]): void {
  splatGrads.forEach((g, i) => {
    if (!visible[i]) return
    stats.gradSum[i] += Math.hypot(g.mean[0], g.mean[1])
    stats.seen[i] += 1
  })
}

export type Densify3DOptions = { gradThreshold: number; sizeThreshold: number; minOpacity: number; maxCount: number }

export function densify3D(
  g: Gaussians,
  adam: Adam,
  stats: Stats3D,
  options: Densify3DOptions,
  rng: () => number,
): { g: Gaussians; adam: Adam } {
  const rows: { source: number; values: Float64Array; fresh: boolean }[] = []
  for (let i = 0; i < g.count; i++) {
    const r = row(g, i).slice()
    if (sigmoid(r[OPACITY]) < options.minOpacity) continue
    const average = stats.seen[i] > 0 ? stats.gradSum[i] / stats.seen[i] : 0
    const room = rows.length + (g.count - i) < options.maxCount
    if (average <= options.gradThreshold || !room) {
      rows.push({ source: i, values: r, fresh: false })
      continue
    }
    const s: Vec3 = [Math.exp(r[SCALE]), Math.exp(r[SCALE + 1]), Math.exp(r[SCALE + 2])]
    if (Math.max(...s) < options.sizeThreshold) {
      rows.push({ source: i, values: r, fresh: false })
      rows.push({ source: i, values: r.slice(), fresh: true })
      continue
    }
    const rot = quatToMat3([r[QUAT], r[QUAT + 1], r[QUAT + 2], r[QUAT + 3]])
    for (let k = 0; k < 2; k++) {
      const child = r.slice()
      const z = [gaussianRandom(rng) * s[0], gaussianRandom(rng) * s[1], gaussianRandom(rng) * s[2]]
      for (let a = 0; a < 3; a++) {
        child[MEAN + a] += rot[a * 3] * z[0] + rot[a * 3 + 1] * z[1] + rot[a * 3 + 2] * z[2]
        child[SCALE + a] -= Math.log(1.6)
      }
      rows.push({ source: i, values: child, fresh: true })
    }
  }
  const next = emptyGaussians(rows.length)
  const nextAdam = new Adam(rows.length * STRIDE)
  nextAdam.t = adam.t
  rows.forEach((r, j) => {
    next.params.set(r.values, j * STRIDE)
    if (!r.fresh) {
      nextAdam.m.set(adam.m.subarray(r.source * STRIDE, (r.source + 1) * STRIDE), j * STRIDE)
      nextAdam.v.set(adam.v.subarray(r.source * STRIDE, (r.source + 1) * STRIDE), j * STRIDE)
    }
  })
  return { g: next, adam: nextAdam }
}
```

`ply.ts`:

```ts
export function writePly(path: string, g: Gaussians): void {
  const perChannel = restCount(g.shDegree)
  const properties = [
    'x', 'y', 'z', 'nx', 'ny', 'nz', 'f_dc_0', 'f_dc_1', 'f_dc_2',
    ...Array.from({ length: perChannel * 3 }, (_, k) => `f_rest_${k}`),
    'opacity', 'scale_0', 'scale_1', 'scale_2', 'rot_0', 'rot_1', 'rot_2', 'rot_3',
  ]
  const header = [
    'ply',
    'format binary_little_endian 1.0',
    `element vertex ${g.count}`,
    ...properties.map((p) => `property float ${p}`),
    'end_header',
    '',
  ].join('\n')
  const body = Buffer.alloc(g.count * properties.length * 4)
  for (let i = 0; i < g.count; i++) {
    const r = row(g, i)
    const values = [
      r[MEAN], r[MEAN + 1], r[MEAN + 2], 0, 0, 0, r[SH], r[SH + 1], r[SH + 2],
      ...Array.from({ length: perChannel * 3 }, (_, k) => g.shRest[(i * perChannel + (k % perChannel)) * 3 + Math.floor(k / perChannel)]),
      r[OPACITY], r[SCALE], r[SCALE + 1], r[SCALE + 2], r[QUAT], r[QUAT + 1], r[QUAT + 2], r[QUAT + 3],
    ]
    values.forEach((v, k) => body.writeFloatLE(v, (i * properties.length + k) * 4))
  }
  writeFileSync(path, Buffer.concat([Buffer.from(header, 'ascii'), body]))
}
```

</details>

---

## Episode 25: From this code to real implementations

**Goal**: find each part of your code in the original implementation and know what the real tools add.

No checkpoint this time. The original code is in two repositories: [graphdeco-inria/gaussian-splatting](https://github.com/graphdeco-inria/gaussian-splatting) (Python training code) and its rasterizer, [graphdeco-inria/diff-gaussian-rasterization](https://github.com/graphdeco-inria/diff-gaussian-rasterization) (CUDA).

### Where each piece lives

```text
+--------------------------+--------------------------+------------------------------------+
| Your code                | Original                 | File                               |
+==========================+==========================+====================================+
| quatToMat3, covariance3  | computeCov3D             | cuda_rasterizer/forward.cu         |
+--------------------------+--------------------------+------------------------------------+
| projectGaussian steps    | preprocessCUDA →         | forward.cu, auxiliary.h            |
| 1–6                      | in_frustum, computeCov2D |                                    |
|                          | (the 0.3 is here)        |                                    |
+--------------------------+--------------------------+------------------------------------+
| shBasis, shColor         | computeColorFromSH,      | forward.cu, auxiliary.h            |
|                          | constants SH_C0..SH_C3   |                                    |
+--------------------------+--------------------------+------------------------------------+
| sort by depth            | duplicateWithKeys + CUB  | cuda_rasterizer/rasterizer_impl.cu |
|                          | radix sort on (tile,     |                                    |
|                          | depth) keys              |                                    |
+--------------------------+--------------------------+------------------------------------+
| rasterize                | renderCUDA               | forward.cu                         |
+--------------------------+--------------------------+------------------------------------+
| rasterizeBackward        | renderCUDA               | cuda_rasterizer/backward.cu        |
+--------------------------+--------------------------+------------------------------------+
| backward steps 1–4       | computeCov2DCUDA         | backward.cu                        |
+--------------------------+--------------------------+------------------------------------+
| backward steps 5–7       | computeCov3D             | backward.cu                        |
+--------------------------+--------------------------+------------------------------------+
| activations, densify,    | GaussianModel:           | scene/gaussian_model.py            |
| writePly                 | densify_and_clone,       |                                    |
|                          | densify_and_split,       |                                    |
|                          | prune_points, save_ply   |                                    |
+--------------------------+--------------------------+------------------------------------+
| training loop            | training                 | train.py                           |
+--------------------------+--------------------------+------------------------------------+
```

### What they do that you didn't

**Tiles.** The GPU rasterizer splits the image into 16×16 pixel tiles. Every splat is listed once per tile its bounding box touches, with a 64-bit key: tile number in the high bits, depth in the low bits. One radix sort orders everything by tile and then by depth. Each tile then runs as one block of 256 threads, one per pixel, loading splats in batches into shared memory and stopping when every pixel in the tile is finished. Your loop over splats with per-pixel arrays is the CPU version of the same computation.

**Per-pixel loop in backward.** Each pixel thread walks its tile's list back to front and adds its contribution to each splat's gradient with atomic additions, because many pixels write to the same splat at once.

**Training details** (from `arguments/__init__.py` and `train.py`):

- 30,000 steps. Position learning rate 0.00016 times the scene size, decaying to 1/100 of that by the end. Color 0.0025 (higher degrees 20 times lower), opacity 0.025, scale 0.005, rotation 0.001.
- Loss `0.8 · L1 + 0.2 · (1 − SSIM)`.
- Spherical harmonic degree increases every 1000 steps up to 3.
- Densify every 100 steps from step 500 to 15,000, with a screen-space gradient threshold of 0.0002 and the clone/split size cutoff at 1% of the scene size.
- Every 3000 steps, opacities are reset to at most 0.01.
- Gaussians that get very large on screen or in the world are pruned.

**Follow-up work**, some of which current tools use:

- Anti-aliasing beyond the fixed 0.3 (Mip-Splatting, and an option in the original rasterizer).
- Different densification. Brush 0.3 uses an "MCMC-like" method that moves low-opacity Gaussians to where they're needed instead of cloning and pruning.
- Compression: `.spz`, `.sog` and compressed `.ply` quantize the numbers and order splats spatially.
- Web viewers sort on a worker thread or on the GPU every frame and draw the splats as quads with a shader that evaluates the Gaussian per pixel.

### Other implementations to read

- [gsplat](https://github.com/nerfstudio-project/gsplat): a CUDA library with readable Python reference versions of each step.
- [Brush](https://github.com/ArthurBrussee/brush): Rust and WebGPU; trains and views on Mac, in browsers and on Android.
- [SuperSplat](https://github.com/playcanvas/supersplat): the editor from episode 13, in TypeScript.

### Questions

1. Why does the GPU version need the tile number in the sort key, when your version only sorts by depth?
2. The original position learning rate is multiplied by the scene's size. Why does that make sense, and how did this course get away without it?
3. Pick one follow-up (anti-aliasing, MCMC densification, compression) and work out which of your files it would change.

<details>
<summary>Answers</summary>

1. Each tile processes only the splats that touch it, and each thread block needs its splats contiguous in memory and in depth order. Sorting by (tile, depth) gives every tile its own depth-sorted range in one sort.
2. A step of 0.001 is tiny in a scene 100 units across and huge in one 0.1 across. Scaling by the scene size makes "move about this fraction of the scene per step" mean the same everywhere. The sphere scene is about 2 units across, and the learning rate was chosen for it.
3. Anti-aliasing: `projectGaussian` (the low-pass and an opacity correction) and its backward. MCMC densification: `densify3D` and the training loop. Compression: `ply.ts` only.

</details>
