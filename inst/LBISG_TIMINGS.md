# lBISG: approximate running time by option

These are approximate times for each stage of `lbisg()` and for the options of
`lbisg_control()`. They come from benchmarks on the national voter file used by
Chasalow, Dasanaike and Imai (2026), and from a few smaller timings on a
desktop GPU. Times depend on the hardware, the number of names and lists, and
the options, so treat them as orders of magnitude.

After installing wru, this file is at `system.file("LBISG_TIMINGS.md", package = "wru")`.

## National voter file (217.9 million registrants)

The national file has 6.5 million distinct surnames and 3.3 million distinct
first names, with 125 to 149 lists per name field. GPU times are for one
NVIDIA A100 (40 GB).

### List scores: training the list models

Training uses 5 folds of names for each name field, so there are 10 fold
fits for surnames and first names together. Each fold is either
cross-validated on the other folds, or trained for a fixed number of epochs.

| Options | Time per fold | Both fields (10 folds) | Measured or projected |
|---|---|---|---|
| Earlier wru and paper code: per-list networks in a Python loop, fp32, cross-validation over 1 to 3 epochs | 9.0 to 9.8 h | about 93 GPU-hours | measured (production runs) |
| Current code, `precision = "fp32"`, cross-validation (the defaults otherwise) | about 4 h | about 40 GPU-hours | projected from a half-A100 slice |
| Current code, `precision = "tf32"`, cross-validation | about 2 h | about 20 GPU-hours | measured on a half-A100 slice (3.8 to 4.6 h), scaled |
| Current code, `precision = "bf16"` (the default on a recent GPU), cross-validation | about 30 min | about 5 GPU-hours | projected |
| Current code, `precision = "bf16"`, `epochs = 2` | about 5 min | about 0.8 GPU-hours | measured on a half-A100 slice (10.5 min), scaled |
| Same, with `sample.power = 0.25` | about 12 min | about 2 GPU-hours | measured on a half-A100 slice (26 min), scaled |

- **Scaling:** times on half an A100 (a MIG 3g.20gb slice) are divided by
  2.16, the ratio observed for the production code.
- **Distinct names in a minibatch:** the current code evaluates each distinct name of a
  minibatch once and weights its loss by the number of times it was drawn. With fused Adam
  and torch.compile, this made a training step about 3.5 times faster than computing every
  draw, and changed the list scores by less than a change of seed. (The wru code uses fused
  Adam on a GPU but not torch.compile; the times in the table include torch.compile.)
- **Tempered sampling:** with `sample.power = 0.25`, each minibatch has more distinct
  names, so evaluating them once saves less time. In the national voter file (all five
  folds of first names replaced), top-1 race accuracy against self-reported race was
  .8283 / .8504 / .8349 in FL / LA / NC, against .8288 / .8484 / .8334 with the default.
  The number of first-name clusters that held at least 500 people with a posterior above
  .8 rose from 39 to 42.
- **Ridge (`list.method = "ridge"`):** all five folds of list scores, first names,
  half an A100, against the networks with `epochs = 2`:

  | People in the file | Distinct names | Networks | Ridge (`ridge.power = 0.5`) |
  |---|---|---|---|
  | 20,000 | 5,038 | 18 s | 10 s |
  | 200,000 | 25,621 | 26 s | 25 s |
  | 2 million | 129,673 | 57 s | 46 s |
  | 20 million | 634,136 | 403 s | 155 s |
  | 218 million (national) | 3.3 million | about 50 min | about 12 min |

  On the CPU, the 1930 full-count census (115 million people) took about 20 minutes on
  32 threads for both name fields, against about 500 node-minutes for the networks.
- **Surnames:** the surname times are projected from first names. A bf16 step
  costs about the same for either field.
- **Memory:** the surname embeddings (13.3 GB in float16) need a 40 GB GPU.
- **Cost of the cross-validation:** it is about 80% of the training time, and
  `epochs = 2` removes it. On the national file, the number of epochs it chose
  changed with the random seed, and fixed 1, 2 or 3 epochs gave list scores
  that differed from production by no more than a change of seed.
- **Precision:** `tf32` and `bf16` also changed the scores by less than a
  change of seed.
- **`sampling = "names"`:** an epoch is then a pass over the distinct names
  instead of the people. That is much faster per epoch on a file with many
  people per name, but in the national file it gave less precise list scores
  (people-weighted average precision .569 against .587).
- **`ema`:** averaging the weights costs almost nothing per step.

### Clustering the list scores

| `cluster.method` | Choosing K: one fit at one K on a 5-million-person subsample | Final fit, surnames (K = 5,000) | Final fit, first names (K = 3,000) |
|---|---|---|---|
| `"minibatch"` (scikit-learn, CPU, 8 cores) | about 30 min | 339 min (k-means and assignment) | 97 min |
| `"faiss"` (exact k-means, GPU) | about 0.1 to 1 min | 3.4 min | 1.2 min |
| `"emeans"` (GPU) | about 0.1 min | 2.1 min | 1.1 min |

- **What `"auto"` does:** `"auto"`, the default, uses e-means when it is
  installed and `"minibatch"` otherwise.
- **Quality:** e-means also reached a 3 to 10 times lower k-means objective
  than the mini-batch fit, left no clusters empty, and varied about a third as
  much across seeds in the downstream estimates.
- **Choosing K:** this fits k-means at every value of K in the grid for every
  held-out fold. With `"minibatch"` it therefore takes many hours on a
  national file. With `"emeans"` it takes minutes.

### Other stages

| Stage | Time |
|---|---|
| Name embeddings (E5-large), national file | about 18 min for 6.5 million surnames on one GPU at the default settings (see below); a one-off job, reusable across runs |
| Posterior (Bayes' rule with the estimated P(cluster \| group)) | not benchmarked |

## Small files: desktop GPU, synthetic data

These are times for one training epoch with 1,024-dimensional embeddings (as
from E5-large). The batch size is the automatic one (`batch.size = NULL`).

Measured on an NVIDIA GeForce RTX 4090, and on its host CPU for the CPU row.

| File | Device and `precision` | `sampling` | Batch | Seconds per epoch | Training, cross-validation (about 50 epochs) | Training, `epochs = 2` (about 8 epochs) |
|---|---|---|---|---|---|---|
| 20,000 names, 217,000 people, 20 lists | GPU, fp32 | people | 1,024 | 0.5 | about 25 s | about 4 s |
| | GPU, bf16 | people | 1,024 | 0.5 | about 25 s | about 4 s |
| | GPU, fp32 | names | 64 | 0.7 | about 35 s | about 6 s |
| | CPU, fp32 | people | 1,024 | 41 | about 35 min | about 5.5 min |
| 200,000 names, 2.2 million people, 50 lists | GPU, fp32 | people | 8,192 | 5.0 | about 4 min | about 40 s |
| | GPU, tf32 | people | 8,192 | 4.8 | about 4 min | about 40 s |
| | GPU, bf16 | people | 8,192 | 3.4 | about 3 min | about 27 s |
| | GPU, bf16 | names | 512 | 1.1 | about 1 min | about 9 s |

- **Precision:** at these sizes, bf16 and tf32 save little, because the matrix
  products are small. bf16 pays off from a few million people.
- **CPU:** training on the CPU is about 80 times slower than on the GPU. Use
  `epochs = 2` when there is no GPU.

- **Total training time:** the seconds per epoch are for an epoch over all
  the names. In each of the 5 folds, the cross-validation trains 4 inner
  models for 3 epochs on 3/5 of the names, and then a final model for up to 3
  epochs on 4/5 of them. That is about 50 full epochs in all. With
  `epochs = 2`, it is 5 folds of 2 epochs on 4/5 of the names, about 8.
- **Small files:** these train in seconds to minutes on a GPU, and most of the
  time is in embedding the names and choosing K.

## Embedding the names

E5-large (multilingual), measured on 2010 census surnames. Names are short, about 5 tokens each.

| Backend (chosen by `"auto"`) | Hardware | Names per second | 100,000 names | Agreement with sentence-transformers on the GPU |
|---|---|---|---|---|
| sentence-transformers, 32-bit (with a GPU) | RTX 4090 | about 6,000 | about 17 s | the reference |
| fastembed, ONNX Runtime (no GPU, fastembed installed) | CPU, 8 threads | about 1,760 | about 1 min | cosine above 0.99999 |
| sentence-transformers, 32-bit (no GPU, no fastembed) | CPU, 8 threads | about 90 | about 20 min | the same model in 32-bit; not measured separately |

- **Choosing the backend:** wru picks one automatically. Set
  `options(wru.embedding.backend = "sentence-transformers")` or `"fastembed"`
  to fix it.
- **Faster, not yet in wru:** on a GPU, half precision with names grouped by
  token length reached about 35,000 names per second, so about 3 minutes for
  6.5 million surnames. It changes the embeddings by fp16 rounding (cosine
  above 0.9999), so it is not used by default. In the national end-to-end run
  it embedded the 6.5 million surnames in 6.3 minutes on an A100 (80 GB),
  tokenizing included, and the 3.3 million first names in 6.1 minutes on half
  an A100.

## Adding a list to saved models

`lbisg_add_lists()` trains only the networks of the new lists. On the national
first-name file, one list trained alone took about 1.6 ms per step instead of
about 300 ms for all lists, so a new list takes about a minute with fixed
epochs.

For a file of ridge models (`list.method = "ridge"`), the new lists reuse the
saved random features, penalty and name folds. Their coefficients take one pass
over the training names and a few linear solves, whatever the number of new
lists. The result is the same as fitting the old and new lists together at that
penalty.

## Sources

The benchmarks are described in the replication notes of Chasalow, Dasanaike
and Imai (2026), sections 5bf (clustering) and 5bg (list-score training).
