"""lBISG helper for wru: list scores, clustering and estimation.

Called from R through reticulate (see R/lbisg.R) and not usually run directly.
Name embeddings are obtained with ebisg_helper.embed_names(). Chasalow,
Dasanaike and Imai (2026) describe the method:
https://arxiv.org/abs/2610.06273.

For each name field, lbisg_field()
  1. trains a network for each list on the name embeddings, and scores each
     name with a network that was trained without that name
     (list_scores_oof());
  2. determines the number of clusters K (select_K());
  3. clusters the log-odds list scores, estimates P(cluster | group) by
     weighted least squares on the geographic prior, and applies Bayes' rule
     (fit_posterior()).

combine_fields() combines the posteriors of several name fields.
recover_prevalence() estimates the geographic prior from the list rates when
the prior is unknown or known only for coarse groups. list_quality() estimates
how well the lists separate the groups.

Example:
  >>> res = lbisg_field(emb_unique, idx, onmat_unique, geo, prior)
  >>> res["posterior"].shape  # (N, R)
"""
from __future__ import annotations

import contextlib
import warnings
from typing import Any, Iterator, Sequence

import numpy as np
import numpy.typing as npt
import torch
import torch.nn as nn
from scipy import sparse
from scipy.optimize import nnls
from sklearn.cluster import MiniBatchKMeans
from sklearn.metrics import pairwise_distances_argmin

EPS_Z = 1e-6     # clip for the log-odds of the list scores
# Floor for P(B = b | R = r). The floor ensures that P(B | G) remains above 0.
FLOOR = 1e-9
RIDGE = 1e-9     # added to the diagonal of M'WM
DEFAULT_GRID = [10, 15, 20, 30, 50, 75, 100, 150, 200, 300, 450, 600, 999,
                1500, 2000, 3000, 5000, 7500, 10000, 15000, 20000]

Array = npt.NDArray[np.floating[Any]]
IntArray = npt.NDArray[np.int64]


def _log(verbose: bool, *args: object) -> None:
    if verbose:
        print(*args, flush=True)


def _device() -> torch.device:
    return torch.device("cuda" if torch.cuda.is_available() else "cpu")


# ---------------------------------------------------------------------------
# List scores
# ---------------------------------------------------------------------------
def name_folds(counts: npt.ArrayLike, J: int = 5,
               seed: int = 2026) -> IntArray:
    """Split the distinct names at random into J folds.

    Names are taken in random order, and each name is assigned to the fold
    with the fewest people so far. The folds therefore contain approximately
    equal numbers of people.

    Args:
        counts: (n_names,) number of people with each name.
        J: number of folds.
        seed: random seed for the order of the names.

    Returns:
        (n_names,) integer array with the fold of each name.
    """
    counts = np.asarray(counts, np.float64)
    order = np.random.default_rng(seed).permutation(len(counts))
    load = np.zeros(J)
    fold = np.empty(len(counts), np.int64)
    for i in order:
        f = int(np.argmin(load))
        fold[i] = f
        load[f] += counts[i]
    return fold


SAMPLINGS = ("people", "names")
PRECISIONS = ("auto", "fp32", "tf32", "bf16")
MIN_STEPS = 200  # minibatches per epoch for the automatic batch size
HIDDEN = (256, 128)
DROPOUT = 0.3


def _make_net(input_dim: int, hidden_dims: Sequence[int] = HIDDEN,
              dropout: float = DROPOUT) -> nn.Sequential:
    """Linear -> ReLU -> Dropout per hidden layer, then one output logit."""
    layers: list[nn.Module] = []
    prev = input_dim
    for h in hidden_dims:
        layers += [nn.Linear(prev, h), nn.ReLU(), nn.Dropout(dropout)]
        prev = h
    layers.append(nn.Linear(prev, 1))
    return nn.Sequential(*layers)


class StackedLists(nn.Module):
    """A separate network for each list, held as batched weights.

    Each list has its own network (D -> 256 -> 128 -> 1, ReLU, dropout 0.3),
    and the networks share no parameters. The networks are initialised as
    _make_net() networks built one after another with torch seed `seed`, and
    are evaluated together: the first layers of all lists as one matrix
    product and the later layers as batched products.

    Args:
        input_dim: dimensionality of the name embedding.
        n_lists: number of lists.
        seed: torch seed for the initial weights.
    """

    def __init__(self, input_dim: int, n_lists: int, seed: int) -> None:
        super().__init__()
        h1, h2 = HIDDEN
        self.L, self.h1, self.h2 = n_lists, h1, h2
        with torch.random.fork_rng(devices=[]):
            torch.manual_seed(seed)
            nets = [_make_net(input_dim) for _ in range(n_lists)]
        lin = [[m for m in net if isinstance(m, nn.Linear)] for net in nets]
        with torch.no_grad():
            self.W1 = nn.Parameter(torch.cat([l[0].weight.T for l in lin], 1))
            self.b1 = nn.Parameter(torch.cat([l[0].bias for l in lin]))
            self.W2 = nn.Parameter(torch.stack([l[1].weight.T for l in lin]))
            self.b2 = nn.Parameter(torch.stack([l[1].bias for l in lin]))
            self.W3 = nn.Parameter(torch.stack([l[2].weight.T for l in lin]))
            self.b3 = nn.Parameter(torch.stack([l[2].bias for l in lin]))
        self.gen: torch.Generator | None = None

    def _drop(self, h: torch.Tensor) -> torch.Tensor:
        if not self.training:
            return h
        keep = torch.empty_like(h).bernoulli_(1 - DROPOUT, generator=self.gen)
        return h * keep / (1 - DROPOUT)

    def forward(self, x: torch.Tensor,
                inv: torch.Tensor | None = None) -> torch.Tensor:
        """Logits (B, L) for the embeddings x (U, D).

        With `inv`, the first layer is evaluated once for each row of x and
        row b of the batch is row inv[b] of x.
        """
        h = torch.relu(torch.addmm(self.b1, x, self.W1))
        if inv is not None:
            h = h.index_select(0, inv)
        B = h.shape[0]
        h = self._drop(h).view(B, self.L, self.h1).transpose(0, 1)
        h = torch.relu(torch.baddbmm(self.b2.unsqueeze(1), h, self.W2))
        h = self._drop(h)
        return torch.baddbmm(self.b3.unsqueeze(1), h, self.W3)[..., 0].T


def resolve_precision(precision: str, device: torch.device) -> str:
    """"auto" is bf16 on a GPU that supports it and fp32 otherwise."""
    if precision not in PRECISIONS:
        raise ValueError(f"precision must be one of {PRECISIONS}")
    if precision != "auto":
        return precision
    return ("bf16" if device.type == "cuda" and torch.cuda.is_bf16_supported()
            else "fp32")


def resolve_batch_size(batch_size: int | None, n: float) -> int:
    """With batch_size None, 8,192 (as in Chasalow, Dasanaike and Imai 2026)
    if an epoch of n draws then has at least MIN_STEPS minibatches, and
    otherwise the largest power of two, at least 64, that gives MIN_STEPS."""
    if batch_size is not None:
        return int(batch_size)
    b = 8192
    while b > 64 and n / b < MIN_STEPS:
        b //= 2
    return b


@contextlib.contextmanager
def _precision(precision: str, device: torch.device) -> Iterator[None]:
    """Arithmetic of the list models: "fp32", "tf32" (TF32 matrix products)
    or "bf16" (bfloat16 autocast). On the CPU, always fp32."""
    precision = resolve_precision(precision, device)
    if device.type != "cuda":
        if precision != "fp32":
            warnings.warn(f"precision='{precision}' applies only on a GPU; "
                          f"using fp32.", stacklevel=3)
        yield
        return
    mm = torch.backends.cuda.matmul
    # torch >= 2.9 sets TF32 with fp32_precision; earlier versions with
    # allow_tf32.
    attr = "fp32_precision" if hasattr(mm, "fp32_precision") else "allow_tf32"
    old = getattr(mm, attr)
    tf32 = precision == "tf32"
    setattr(mm, attr, ("tf32" if tf32 else "ieee")
            if attr == "fp32_precision" else tf32)
    try:
        with torch.autocast("cuda", dtype=torch.bfloat16,
                            enabled=precision == "bf16"):
            yield
    finally:
        setattr(mm, attr, old)


class ListTrainer:
    """Training of the list models on the names `train`.

    With sampling="people" (the default), each minibatch is `batch_size`
    names drawn with replacement with probability proportional to the number
    of people with each name, and one epoch is (number of people) /
    `batch_size` minibatches: the fit is a fit on individual people. With
    sampling="names", each epoch is one pass over the distinct names in
    random order, and the loss for each name is weighted by its number of
    people. The loss is the mean binary cross-entropy over the minibatch and
    the lists, minimised by Adam (learning rate 1e-3, weight decay 1e-5).

    With sampling="people" and `sample_power` below 1, names are drawn with
    probability proportional to (number of people) ** sample_power instead,
    which gives rare names more weight; the number of minibatches per epoch is
    unchanged.

    With `ema`, an exponential moving average of the weights, with decay
    min(ema, (1 + t) / (10 + t)) at step t, is kept, and the averaged weights
    are used for the held-out loss and the scores.

    Args:
        X: (n_names, D) embeddings, a float tensor on the training device.
        Y: (n_names, L) 0/1 list membership, a tensor on the same device.
        W: (n_names,) number of people with each name, a float tensor.
        train: indices of the training names.
        seed: seed for the weights, the minibatches and dropout.
        batch_size: minibatch size, in names.
        sampling: "people" or "names".
        precision: "auto" (bf16 on a GPU that supports it, otherwise fp32),
            "fp32", "tf32" or "bf16".
        ema: decay of the moving average of the weights, or None.
        sample_power: power of the number of people in the sampling
            probabilities (sampling="people" only).
    """

    def __init__(self, X: torch.Tensor, Y: torch.Tensor, W: torch.Tensor,
                 train: IntArray, seed: int, batch_size: int,
                 sampling: str = "people", precision: str = "auto",
                 ema: float | None = None,
                 sample_power: float = 1.0) -> None:
        if sampling not in SAMPLINGS:
            raise ValueError(f"sampling must be one of {SAMPLINGS}")
        if not 0 <= sample_power <= 1:
            raise ValueError("sample_power must be in [0, 1]")
        if sampling == "names" and sample_power != 1:
            raise ValueError('sample_power applies to sampling="people" only')
        if ema is not None and not 0 < ema < 1:
            raise ValueError("ema must be in (0, 1)")
        self.X, self.Y, self.W = X, Y, W
        self.device = X.device
        self.batch = int(batch_size)
        self.precision = resolve_precision(precision, X.device)
        self.sampling, self.ema = sampling, ema
        self.model = StackedLists(X.shape[1], Y.shape[1], seed).to(self.device)
        self.gen = torch.Generator(device=self.device)
        self.gen.manual_seed(int(seed))
        self.model.gen = self.gen
        self.opt = torch.optim.Adam(self.model.parameters(), 1e-3,
                                    weight_decay=1e-5,
                                    fused=self.device.type == "cuda")
        self.bce = nn.BCEWithLogitsLoss(reduction="none")
        self.train_idx = torch.as_tensor(np.asarray(train, np.int64),
                                         device=self.device)
        w = W[self.train_idx].double()
        p = w if sample_power == 1 else w ** float(sample_power)
        self.cdf = torch.cumsum(p / p.sum(), 0)
        n_people = float(w.sum())
        self.steps = (int(np.ceil(n_people / self.batch))
                      if sampling == "people"
                      else int(np.ceil(len(train) / self.batch)))
        self.t = 0
        self.shadow = ([p.detach().clone() for p in self.model.parameters()]
                       if ema is not None else None)

    def _batches(self) -> Iterator[tuple[torch.Tensor, torch.Tensor | None]]:
        n = len(self.train_idx)
        if self.sampling == "people":
            for _ in range(self.steps):
                u = torch.rand(self.batch, dtype=torch.float64,
                               device=self.device, generator=self.gen)
                pos = torch.searchsorted(self.cdf, u).clamp_max_(n - 1)
                yield self.train_idx[pos], None
        else:
            perm = self.train_idx[torch.randperm(n, device=self.device,
                                                 generator=self.gen)]
            for s in range(0, n, self.batch):
                i = perm[s:s + self.batch]
                yield i, self.W[i].float()

    def epoch(self) -> None:
        """One epoch of training."""
        m = self.model
        m.train()
        params = list(m.parameters())
        for i, w in self._batches():
            # The precision context (autocast) covers the forward pass of one
            # minibatch only: autocast caches its casts of the weights until
            # the context exits, so a context around several optimizer steps
            # would reuse stale weights.
            if w is None:
                # With sampling="people", each distinct name in the minibatch
                # is evaluated once and its loss is weighted by the number of
                # times that it was drawn. The expected loss is that of the
                # minibatch of draws; only the dropout masks of repeated draws
                # are shared. In the national voter file, this was about three
                # times faster and changed the list scores by less than a
                # change of seed.
                uq, cnt = torch.unique(i, return_counts=True)
                with _precision(self.precision, self.device):
                    out = m(self.X[uq].float())
                loss = self.bce(out.float(), self.Y[uq].float())
                loss = (loss * cnt[:, None]).sum() / (len(i) * loss.shape[1])
            else:
                with _precision(self.precision, self.device):
                    out = m(self.X[i].float())
                loss = self.bce(out.float(), self.Y[i].float())
                loss = (loss * w[:, None]).mean()
            self.opt.zero_grad(set_to_none=True)
            loss.backward()
            self.opt.step()
            if self.shadow is not None:
                self.t += 1
                d = min(self.ema, (1 + self.t) / (10 + self.t))
                with torch.no_grad():
                    for e, p in zip(self.shadow, params):
                        e.lerp_(p.detach(), 1 - d)

    @contextlib.contextmanager
    def _eval_weights(self) -> Iterator[None]:
        """The averaged weights (with `ema`) or the current weights, with
        dropout off."""
        m = self.model
        m.eval()
        if self.shadow is None:
            yield
            return
        params = list(m.parameters())
        saved = [p.detach().clone() for p in params]
        with torch.no_grad():
            for p, e in zip(params, self.shadow):
                p.copy_(e)
        try:
            yield
        finally:
            with torch.no_grad():
                for p, s in zip(params, saved):
                    p.copy_(s)

    def finalize(self) -> None:
        """Replace the weights by their moving average (with `ema`)."""
        if self.shadow is not None:
            with torch.no_grad():
                for p, e in zip(self.model.parameters(), self.shadow):
                    p.copy_(e)
            self.shadow = None
        self.model.eval()

    def heldout_bce(self, idx: IntArray) -> float:
        """People-weighted binary cross-entropy on the names `idx`."""
        num = den = 0.0
        with torch.no_grad(), self._eval_weights(), \
                _precision(self.precision, self.device):
            for s in range(0, len(idx), 16384):
                j = torch.as_tensor(idx[s:s + 16384], device=self.device)
                loss = self.bce(self.model(self.X[j].float()).float(),
                                self.Y[j].float()).mean(1)
                w = self.W[j].double()
                num += float((loss.double() * w).sum())
                den += float(w.sum())
        return num / max(den, 1e-12)

    def predict(self, idx: IntArray) -> npt.NDArray[np.float32]:
        """Predicted probability of membership in each list for names `idx`."""
        out = np.zeros((len(idx), self.Y.shape[1]), np.float32)
        with torch.no_grad(), self._eval_weights(), \
                _precision(self.precision, self.device):
            for s in range(0, len(idx), 16384):
                j = torch.as_tensor(idx[s:s + 16384], device=self.device)
                out[s:s + len(j)] = torch.sigmoid(
                    self.model(self.X[j].float()).float()).cpu().numpy()
        return out


def _tensors(emb: npt.ArrayLike, onmat: npt.ArrayLike, counts: npt.ArrayLike,
             device: torch.device) -> tuple[torch.Tensor, ...]:
    """Embeddings (float16 kept as float16), 0/1 lists as uint8 and counts."""
    emb = np.asarray(emb)
    if emb.dtype != np.float16:
        emb = emb.astype(np.float32, copy=False)
    X = torch.as_tensor(np.ascontiguousarray(emb), device=device)
    Y = torch.as_tensor(np.ascontiguousarray(np.asarray(onmat) > 0, np.uint8),
                        device=device)
    W = torch.as_tensor(np.maximum(np.asarray(counts, np.float64), 1e-4),
                        device=device)
    return X, Y, W


def _select_epochs(trainers: list[ListTrainer], valid: list[IntArray],
                   max_epochs: int, patience: int | None
                   ) -> tuple[int, list[float]]:
    """Train the cross-validation models epoch by epoch; the selected number
    of epochs minimises the mean held-out loss. Training stops after
    `patience` epochs without improvement (None: never), or at max_epochs."""
    curve: list[float] = []
    best_loss, best = np.inf, 1
    for epoch in range(1, int(max_epochs) + 1):
        losses = []
        for tr, va in zip(trainers, valid):
            tr.epoch()
            losses.append(tr.heldout_bce(va))
        curve.append(float(np.mean(losses)))
        if curve[-1] < best_loss:
            best_loss, best = curve[-1], epoch
        elif patience is not None and epoch - best >= patience:
            break
    return best, curve


def _draws(counts: npt.ArrayLike, sampling: str, share: float) -> float:
    """Names drawn in one epoch of training on `share` of the names."""
    n = float(np.sum(counts)) if sampling == "people" else float(len(counts))
    return n * share


def _check_steps(draws: float, batch_size: int) -> None:
    steps = draws / batch_size
    if steps < MIN_STEPS:
        warnings.warn(
            f"With batch_size={batch_size}, an epoch of the list models is "
            f"only about {max(1, int(steps))} minibatches. For small files, "
            f"reduce the batch size (for example to 512) or raise the number "
            f"of epochs.", stacklevel=3)


def list_scores_oof(
        emb: npt.ArrayLike, onmat: npt.ArrayLike, counts: npt.ArrayLike,
        J: int = 5, max_epochs: int = 3, patience: int | None = None,
        batch_size: int | None = None, seed: int = 42, fold_seed: int = 2026,
        verbose: bool = True, epochs: int | None = None,
        sampling: str = "people", precision: str = "auto",
        ema: float | None = None, sample_power: float = 1.0,
) -> tuple[npt.NDArray[np.float32], dict[int, dict[str, Any]]]:
    """Out-of-fold list scores for the distinct names.

    Each name is scored by a model that was trained without the fold that
    contains the name. For each fold k, unless `epochs` is given, the number
    of epochs is selected by cross-validation on the other J - 1 folds: a
    model (seed + 10k + j) is trained with each of those folds j held out,
    and the selected number of epochs, from 1 to `max_epochs`, is the one with
    the lowest mean people-weighted held-out loss. A model (seed + k) is then
    trained on all folds except k for that number of epochs, and it scores
    the names in fold k. With the defaults, this is the procedure of
    Chasalow, Dasanaike and Imai (2026).

    Args:
        emb: (n_names, D) name embeddings.
        onmat: (n_names, L) 0/1 list membership of each name.
        counts: (n_names,) number of people with each name.
        J: number of name folds.
        max_epochs: largest number of epochs considered.
        patience: stop the cross-validation after this many epochs without
            improvement (None: train all max_epochs).
        batch_size: minibatch size, in names. None: 8,192, or less for
            small files (resolve_batch_size()).
        seed: seed for the network weights, minibatches and dropout.
        fold_seed: seed for the name folds.
        verbose: print progress.
        epochs: a fixed number of epochs, in place of the cross-validation.
        sampling, precision, ema, sample_power: see ListTrainer.

    Returns:
        (scores, info): scores is an (n_names, L) array of P(L_l = 1 | name).
        info maps each fold to the selected number of epochs and the mean
        held-out loss for that fold.
    """
    device = _device()
    X, Y, W = _tensors(emb, onmat, counts, device)
    fold = name_folds(counts, J, fold_seed)
    scores = np.full((len(fold), Y.shape[1]), np.nan, np.float32)
    info: dict[int, dict[str, Any]] = {}
    draws = _draws(counts, sampling, (J - 1) / J)
    batch_size = resolve_batch_size(batch_size, draws)
    _check_steps(draws, batch_size)
    _log(verbose, f"  list models: batch size {batch_size}, precision "
                  f"{resolve_precision(precision, device)}")
    kw = dict(batch_size=batch_size, sampling=sampling, precision=precision,
              ema=ema, sample_power=sample_power)

    for k in range(J):
        if epochs is None:
            inner = [j for j in range(J) if j != k]
            trainers = [ListTrainer(
                X, Y, W, np.flatnonzero((fold != k) & (fold != j)),
                seed + 10 * k + j, **kw) for j in inner]
            best, curve = _select_epochs(
                trainers, [np.flatnonzero(fold == j) for j in inner],
                max_epochs, patience)
            del trainers
        else:
            best, curve = int(epochs), []
        tr = ListTrainer(X, Y, W, np.flatnonzero(fold != k), seed + k, **kw)
        for _ in range(best):
            tr.epoch()
        tr.finalize()
        test = np.flatnonzero(fold == k)
        scores[test] = tr.predict(test)
        info[k] = dict(selected_epochs=best, inner_mean_bce=curve)
        _log(verbose, f"  list scores: fold {k + 1} of {J}, {best} epochs")
        del tr
        if device.type == "cuda":
            torch.cuda.empty_cache()

    assert np.isfinite(scores).all()
    return scores, info


RIDGE_LAMBDAS = (1e-5, 1e-4, 1e-3, 1e-2, 1e-1, 1.0, 10.0, 100.0)
RIDGE_CHUNK = 16384


class _RidgeFeatures:
    """Random ReLU features z(x) = [1, ReLU(W'(x - m) / s + b)] of the
    embeddings, with W ~ N(0, 1/D), b ~ N(0, 1), m the people-weighted mean
    and s the overall people-weighted standard deviation of the embeddings;
    with `linear`, the standardized embeddings (x - m) / s are appended."""

    def __init__(self, X: torch.Tensor, w: torch.Tensor | None, H: int,
                 seed: int, linear: bool = False,
                 m: torch.Tensor | None = None,
                 sd: float | None = None) -> None:
        self.X = X
        self.linear = linear
        self.H = int(H)
        self.seed = int(seed)
        self.dim = 1 + H + (X.shape[1] if linear else 0)
        dev = X.device
        D = X.shape[1]
        if m is None or sd is None:
            assert w is not None
            mm = torch.zeros(D, dtype=torch.float64, device=dev)
            for s in range(0, len(X), RIDGE_CHUNK):
                mm += (X[s:s + RIDGE_CHUNK].double()
                       * w[s:s + RIDGE_CHUNK, None]).sum(0)
            mm /= w.sum()
            ss = torch.zeros((), dtype=torch.float64, device=dev)
            for s in range(0, len(X), RIDGE_CHUNK):
                x = X[s:s + RIDGE_CHUNK].double() - mm
                ss += ((x ** 2).sum(1) * w[s:s + RIDGE_CHUNK]).sum()
            self.sd = float((ss / w.sum() / D) ** 0.5)
            self.m = mm.float()
        else:
            self.m = torch.as_tensor(m, dtype=torch.float32, device=dev)
            self.sd = float(sd)
        g = torch.Generator(device="cpu")
        g.manual_seed(int(seed))
        self.W = (torch.randn(D, H, generator=g) / D ** 0.5).to(dev)
        self.b = torch.randn(H, generator=g).to(dev)

    def __call__(self, rows: torch.Tensor) -> torch.Tensor:
        x = (self.X[rows].float() - self.m) / self.sd
        z = torch.relu(x @ self.W + self.b)
        parts = [torch.ones(len(rows), 1, device=z.device), z]
        if self.linear:
            parts.append(x)
        return torch.cat(parts, 1)


def _weighted_ap(pred: torch.Tensor, y: torch.Tensor,
                 w: torch.Tensor, chunk: int = 16) -> float:
    """Mean over lists (with a member among the rows) of the people-weighted
    average precision of `pred` for the 0/1 membership `y`. Lists are taken
    `chunk` at a time to bound the memory of the sort."""
    aps: list[torch.Tensor] = []
    for c in range(0, pred.shape[1], chunk):
        p = pred[:, c:c + chunk]
        order = torch.argsort(p, 0, descending=True)
        yo = y[:, c:c + chunk].gather(0, order).float()
        wo = w[order]
        del order
        yw = yo * wo
        tp = torch.cumsum(yw, 0)
        tot = torch.cumsum(wo, 0)
        pos = tp[-1]
        ap = (yw * (tp / tot)).sum(0) / pos.clamp_min(1e-12)
        aps.append(ap[pos > 0])
    a = torch.cat(aps)
    return float(a.mean()) if len(a) else float("nan")


def _platt(pred: torch.Tensor, y: torch.Tensor, w: torch.Tensor,
           iters: int = 50, chunk: int = 16) -> Any:
    """Per-list people-weighted logistic regression of membership on the
    standardized prediction (Newton's method), `chunk` lists at a time.
    Returns the map from predictions to probabilities."""
    ww = w[:, None]
    sw = ww.sum()
    mu = (pred * ww).sum(0) / sw
    sdp = ((((pred - mu) ** 2) * ww).sum(0) / sw).sqrt().clamp_min(1e-12)
    L = pred.shape[1]
    A = torch.zeros(L, dtype=torch.float64, device=pred.device)
    Bc = torch.ones(L, dtype=torch.float64, device=pred.device)
    wd = ww.double()
    a0 = torch.logit(torch.as_tensor(0.5 / float(sw), dtype=torch.float64))
    for c in range(0, L, chunk):
        sl = slice(c, c + chunk)
        q = ((pred[:, sl] - mu[sl]) / sdp[sl]).double()
        yd = y[:, sl].double()
        a, b = A[sl].clone(), Bc[sl].clone()
        for _ in range(iters):
            s = torch.sigmoid(a + b * q)
            r = (yd - s) * wd
            v = s * (1 - s) * wd + 1e-12
            g0, g1 = r.sum(0), (r * q).sum(0)
            h00, h01, h11 = v.sum(0), (v * q).sum(0), (v * q * q).sum(0)
            det = (h00 * h11 - h01 ** 2).clamp_min(1e-300)
            a = a + (h11 * g0 - h01 * g1) / det
            b = b + (h00 * g1 - h01 * g0) / det
        # A list with no member among the calibration rows gets a constant
        # probability of half a person over the rows' people.
        none = (yd * wd).sum(0) == 0
        bad = none | ~torch.isfinite(a) | ~torch.isfinite(b)
        A[sl] = torch.where(bad, a0.to(a.device), a)
        Bc[sl] = torch.where(bad, torch.zeros_like(b), b)
        del q, yd
    return _Calibration(A.float(), Bc.float(), mu.float(), sdp.float())


class _Calibration:
    """Per-list map p -> sigmoid(A + B (p - mu) / sdp) of _platt()."""

    def __init__(self, A: torch.Tensor, B: torch.Tensor, mu: torch.Tensor,
                 sdp: torch.Tensor) -> None:
        self.A, self.B, self.mu, self.sdp = A, B, mu, sdp

    def __call__(self, p: torch.Tensor) -> torch.Tensor:
        return torch.sigmoid(self.A + self.B * (p - self.mu) / self.sdp)

    def state(self) -> dict[str, torch.Tensor]:
        return dict(A=self.A.cpu(), B=self.B.cpu(), mu=self.mu.cpu(),
                    sdp=self.sdp.cpu())


def _fold_grams(feats: _RidgeFeatures, test: list[torch.Tensor],
                wg: torch.Tensor, Y: torch.Tensor
                ) -> tuple[torch.Tensor, torch.Tensor]:
    """Per-fold cross-products Z'WZ (J, P, P) and Z'WY (J, P, L), float64."""
    J, P, L = len(test), feats.dim, Y.shape[1]
    dev = Y.device
    G = torch.zeros(J, P, P, dtype=torch.float64, device=dev)
    B = torch.zeros(J, P, L, dtype=torch.float64, device=dev)
    for j in range(J):
        for s in range(0, len(test[j]), RIDGE_CHUNK):
            r = test[j][s:s + RIDGE_CHUNK]
            z = feats(r)
            zw = z * wg[r, None]
            G[j] += (zw.T @ z).double()
            B[j] += (zw.T @ Y[r].float()).double()
    return G, B


def _ridge_solve(G: torch.Tensor, B: torch.Tensor, keep: Sequence[int],
                 lam: float) -> torch.Tensor:
    """Ridge coefficients from the folds `keep`; the penalty is lam times
    trace(Z'WZ) / P, and the intercept (feature 0) is not penalized."""
    Gs = G[list(keep)].sum(0)
    Bs = B[list(keep)].sum(0)
    P = Gs.shape[0]
    reg = lam * float(torch.trace(Gs)) / P
    Gs.diagonal().add_(reg)
    Gs[0, 0] -= reg
    return torch.linalg.solve(Gs, Bs).float()


def _ridge_predict(feats: _RidgeFeatures, beta: torch.Tensor,
                   rows: torch.Tensor) -> torch.Tensor:
    out = torch.empty(len(rows), beta.shape[1], device=beta.device)
    for s in range(0, len(rows), RIDGE_CHUNK):
        out[s:s + RIDGE_CHUNK] = feats(rows[s:s + RIDGE_CHUNK]) @ beta
    return out


def ridge_scores_oof(
        emb: npt.ArrayLike, onmat: npt.ArrayLike, counts: npt.ArrayLike,
        J: int = 5, n_features: int | None = None,
        weight_power: float = 0.5,
        lambdas: Sequence[float] | None = None, seed: int = 42,
        fold_seed: int = 2026, verbose: bool = True, linear: bool = False,
) -> tuple[npt.NDArray[np.float32], dict[int, dict[str, Any]]]:
    """Out-of-fold list scores from a random-feature ridge regression.

    An alternative to the neural networks of list_scores_oof(), with the same
    name folds. The embeddings are mapped to `n_features` random ReLU
    features (_RidgeFeatures), and one ridge regression of the 0/1 list
    memberships on the features is fit for all lists at once, with each name
    weighted by (number of people) ** weight_power. For each fold k, the
    penalty (relative to trace(Z'WZ) / P, the intercept unpenalized) is the
    value in `lambdas` with the highest mean people-weighted average
    precision over the inner folds j != k; the predictions of the model fit
    on all folds except k are then mapped to probabilities by a per-list
    logistic (Platt) calibration fit to the inner out-of-fold predictions.
    The cross-products Z'WZ and Z'WY are accumulated once per fold, so each
    fit is a single linear solve.

    On files of 20,000 to 20 million people drawn from the first names of
    the national voter file, with weight_power=0.5, the people-weighted
    average precision was .563 / .566 / .562 / .567 against .525 / .540 /
    .547 / .567 for list_scores_oof(epochs=2) (seed noise about .002), the
    unweighted average precision was higher at every size, and on half an
    A100 the time was 10 s / 25 s / 46 s / 155 s against 18 s / 26 s / 57 s
    / 403 s.

    Args:
        emb: (n_names, D) name embeddings.
        onmat: (n_names, L) 0/1 list membership of each name.
        counts: (n_names,) number of people with each name.
        J: number of name folds.
        n_features: number of random features (None: 8,192, or the number of
            names if fewer).
        weight_power: power of the number of people in the regression
            weights (1: a fit on people; 0: each name counts once).
        lambdas: candidate penalties (None: 1e-5 to 100 by factors of 10).
        seed: seed for the random features.
        fold_seed: seed for the name folds.
        verbose: print progress.
        linear: also include the standardized embeddings as features.

    Returns:
        (scores, info) as in list_scores_oof(); info gives, for each fold,
        the selected penalty and the inner average precision of each
        candidate.
    """
    if not 0 <= weight_power <= 1:
        raise ValueError("weight_power must be in [0, 1]")
    lambdas = [float(v) for v in (lambdas or RIDGE_LAMBDAS)]
    if not lambdas or min(lambdas) <= 0:
        raise ValueError("lambdas must be positive")
    device = _device()
    X, Y, W = _tensors(emb, onmat, counts, device)  # Y stays uint8
    W = W.double()
    n, L = Y.shape
    H = int(n_features) if n_features is not None else min(8192, n)
    if H < 1:
        raise ValueError("n_features must be positive")
    fold = name_folds(counts, J, fold_seed)
    test = [torch.as_tensor(np.flatnonzero(fold == j), device=device)
            for j in range(J)]
    feats = _RidgeFeatures(X, W, H, seed, linear)
    P = feats.dim
    wg = (W ** float(weight_power)).float()
    Wf = W.float()
    _log(verbose, f"  list scores: random-feature ridge, {H} features, "
                  f"weight power {weight_power:g}, on {device.type}")

    G, B = _fold_grams(feats, test, wg, Y)

    def solve(excl: set[int], lam: float) -> torch.Tensor:
        return _ridge_solve(G, B, [j for j in range(J) if j not in excl], lam)

    def predict(beta: torch.Tensor, rows: torch.Tensor) -> torch.Tensor:
        return _ridge_predict(feats, beta, rows)

    scores = np.full((n, L), np.nan, np.float32)
    info: dict[int, dict[str, Any]] = {}
    for k in range(J):
        inner = [j for j in range(J) if j != k]
        ap: dict[float, float] = {}
        best: tuple[float, list[torch.Tensor]] | None = None
        for lam in lambdas:
            preds = [predict(solve({k, j}, lam), test[j]) for j in inner]
            ap[lam] = float(np.nanmean([
                _weighted_ap(p, Y[test[j]], Wf[test[j]])
                for p, j in zip(preds, inner)]))
            if best is None or ap[lam] > ap[best[0]]:
                best = (lam, preds)
        assert best is not None
        lam = best[0]
        rows = torch.cat([test[j] for j in inner])
        cal = _platt(torch.cat(best[1]), Y[rows], Wf[rows])
        del best
        pk = cal(predict(solve({k}, lam), test[k])).clamp(1e-7, 1 - 1e-7)
        scores[test[k].cpu().numpy()] = pk.cpu().numpy()
        info[k] = dict(selected_epochs=None, selected_lambda=lam,
                       inner_ap=ap)
        _log(verbose, f"  list scores: fold {k + 1} of {J}, "
                      f"penalty {lam:g}")
    del G, B
    if device.type == "cuda":
        torch.cuda.empty_cache()
    assert np.isfinite(scores).all()
    return scores, info


def _ridge_fit_lists(feats: _RidgeFeatures, Y: torch.Tensor,
                     W: torch.Tensor, wg: torch.Tensor,
                     test: list[torch.Tensor], lam: float | None,
                     lambdas: Sequence[float]
                     ) -> tuple[torch.Tensor, _Calibration, float,
                                dict[float, float]]:
    """Ridge coefficients on all folds and a Platt calibration fit to the
    out-of-fold predictions. With lam None, the penalty with the highest
    mean out-of-fold people-weighted average precision is used."""
    J = len(test)
    G, B = _fold_grams(feats, test, wg, Y)
    Wf = W.float()
    cand = [float(lam)] if lam is not None else [float(v) for v in lambdas]
    ap: dict[float, float] = {}
    best: tuple[float, list[torch.Tensor]] | None = None
    for lv in cand:
        preds = [_ridge_predict(
            feats, _ridge_solve(G, B, [i for i in range(J) if i != j], lv),
            test[j]) for j in range(J)]
        ap[lv] = float(np.nanmean([_weighted_ap(p, Y[test[j]], Wf[test[j]])
                                   for j, p in enumerate(preds)]))
        if best is None or ap[lv] > ap[best[0]]:
            best = (lv, preds)
    assert best is not None
    rows = torch.cat(test)
    cal = _platt(torch.cat(best[1]), Y[rows], Wf[rows])
    beta = _ridge_solve(G, B, list(range(J)), best[0])
    return beta, cal, best[0], ap


def fit_ridge_model(emb: npt.ArrayLike, onmat: npt.ArrayLike,
                    counts: npt.ArrayLike, groups: Sequence[str],
                    path: str | None = None, lam: float | None = None,
                    J: int = 5, n_features: int | None = None,
                    weight_power: float = 0.5,
                    lambdas: Sequence[float] | None = None, seed: int = 42,
                    fold_seed: int = 2026,
                    embedding: str = "intfloat/multilingual-e5-large",
                    verbose: bool = True) -> dict[str, Any]:
    """Fit the random-feature ridge list model on all names, for
    pretrained_scores() and add_list_models().

    The model is ridge_scores_oof() fit to all the names: the coefficients
    use every name, and the per-list Platt calibration is fit to the
    out-of-fold predictions over J name folds. With `lam` None, the penalty
    is chosen from `lambdas` by out-of-fold average precision. The saved
    state holds the feature seed, the embedding mean and scale, the
    coefficients and the calibration, so the random features are rebuilt
    exactly when the model is used or extended.

    Returns:
        dict with the penalty and the state (also written to `path`).
    """
    if not 0 <= weight_power <= 1:
        raise ValueError("weight_power must be in [0, 1]")
    device = _device()
    X, Y, W = _tensors(emb, onmat, counts, device)  # Y stays uint8
    W = W.double()
    n = len(X)
    H = int(n_features) if n_features is not None else min(8192, n)
    fold = name_folds(counts, J, fold_seed)
    test = [torch.as_tensor(np.flatnonzero(fold == j), device=device)
            for j in range(J)]
    feats = _RidgeFeatures(X, W, H, seed)
    wg = (W ** float(weight_power)).float()
    beta, cal, lam, ap = _ridge_fit_lists(
        feats, Y, W, wg, test, lam, lambdas or RIDGE_LAMBDAS)
    state = dict(
        kind="ridge",
        state=dict(beta=beta.cpu(), m=feats.m.cpu(), **cal.state()),
        sd=feats.sd, seed=int(seed), n_features=H, dim=int(X.shape[1]),
        weight_power=float(weight_power), lam=float(lam), J=int(J),
        fold_seed=int(fold_seed), inner_ap=ap,
        groups=[groups] if isinstance(groups, str)
        else [str(g) for g in groups], embedding=embedding,
        normalisation="upper case, internal spaces collapsed")
    if path is not None:
        torch.save(state, path)
        _log(verbose, f"  saved ridge list model ({Y.shape[1]} lists, "
                      f"penalty {lam:g}) to {path}")
    if device.type == "cuda":
        torch.cuda.empty_cache()
    return dict(lam=float(lam), state=state)


def _ridge_state_scores(ck: dict[str, Any], X: torch.Tensor) -> Array:
    """List scores of a saved ridge model (fit_ridge_model()) for the
    embeddings X."""
    s = ck["state"]
    dev = X.device
    feats = _RidgeFeatures(X, None, int(ck["n_features"]), int(ck["seed"]),
                           m=s["m"], sd=float(ck["sd"]))
    cal = _Calibration(*(s[k].float().to(dev) for k in ("A", "B", "mu",
                                                         "sdp")))
    beta = s["beta"].float().to(dev)
    rows = torch.arange(len(X), device=dev)
    with torch.no_grad():
        p = cal(_ridge_predict(feats, beta, rows)).clamp(1e-7, 1 - 1e-7)
    return p.cpu().numpy()


def _add_ridge_lists(old: dict[str, Any], emb: npt.ArrayLike,
                     onmat: npt.ArrayLike, counts: npt.ArrayLike,
                     groups: list[str]) -> dict[str, Any]:
    """Saved ridge model `old` extended by lists fit with its features,
    penalty and folds on the training names `emb` with `counts`."""
    device = _device()
    X, Y, W = _tensors(emb, onmat, counts, device)  # Y stays uint8
    W = W.double()
    feats = _RidgeFeatures(X, None, int(old["n_features"]), int(old["seed"]),
                           m=old["state"]["m"], sd=float(old["sd"]))
    J = int(old.get("J", 5))
    fold = name_folds(counts, J, int(old.get("fold_seed", 2026)))
    test = [torch.as_tensor(np.flatnonzero(fold == j), device=device)
            for j in range(J)]
    wg = (W ** float(old["weight_power"])).float()
    beta, cal, _, _ = _ridge_fit_lists(feats, Y, W, wg, test,
                                       float(old["lam"]), [])
    new = dict(beta=beta.cpu(), **cal.state())
    merged = dict(old)
    st = dict(old["state"])
    st["beta"] = torch.cat([st["beta"], new["beta"]], 1)
    for k in ("A", "B", "mu", "sdp"):
        st[k] = torch.cat([st[k], new[k]])
    merged["state"] = st
    merged["groups"] = list(old["groups"]) + groups
    return merged


def list_model_state(model: StackedLists, groups: Sequence[str],
                     embedding: str = "intfloat/multilingual-e5-large",
                     ) -> dict[str, Any]:
    """The networks of `model` in the format read by pretrained_scores().

    The per-list networks are stored as stacked weights W1 (L, D, 256),
    b1 (L, 256), W2 (L, 256, 128), b2 (L, 128), W3 (L, 128) and b3 (L), in
    half precision, with the list names in `groups`.
    """
    L, h1 = model.L, model.h1
    f = lambda t: t.detach().contiguous().half().cpu()
    state = dict(
        W1=f(model.W1.view(-1, L, h1).permute(1, 0, 2)),
        b1=f(model.b1.view(L, h1)), W2=f(model.W2), b2=f(model.b2),
        W3=f(model.W3[..., 0]), b3=f(model.b3[:, 0]))
    groups = [groups] if isinstance(groups, str) else groups
    return dict(state=state, groups=[str(g) for g in groups],
                embedding=embedding,
                normalisation="upper case, internal spaces collapsed")


def save_models(path: str, fields: dict[str, Any]) -> None:
    """Save the list models of one or more name fields to one file.

    Args:
        path: file to write.
        fields: maps a name field ("surname", "first") to the output of
            list_model_state().
    """
    torch.save(dict(fields={k: v for k, v in fields.items()
                            if v is not None}), path)


def model_fields(path: str) -> list[str] | None:
    """The name fields in a saved model file, or None for a single model."""
    ck = torch.load(path, map_location="cpu", weights_only=False)
    return list(ck["fields"]) if "fields" in ck else None


def fit_list_model(emb: npt.ArrayLike, onmat: npt.ArrayLike,
                   counts: npt.ArrayLike, groups: Sequence[str],
                   path: str | None = None,
                   epochs: int | None = None, J: int = 5,
                   max_epochs: int = 100, patience: int | None = 100,
                   batch_size: int | None = None, seed: int = 42,
                   fold_seed: int = 2026,
                   embedding: str = "intfloat/multilingual-e5-large",
                   verbose: bool = True, sampling: str = "people",
                   precision: str = "auto",
                   ema: float | None = None,
                   sample_power: float = 1.0) -> dict[str, Any]:
    """Fit the list models on all names and save them for pretrained_scores().

    With `epochs` None, the number of epochs minimizes the mean held-out loss
    over J folds of the names (training stops once it has not improved for
    `patience` epochs, or at `max_epochs`). The model is then fit to all names
    for that number of epochs. To fit on the lists alone, pass the union of the
    lists as the names, with a count of one for each.

    Args:
        batch_size: minibatch size, in names (None: resolve_batch_size()).
        sampling, precision, ema, sample_power: see ListTrainer.

    Returns:
        dict with the number of epochs and the cross-validation curve.
    """
    device = _device()
    X, Y, W = _tensors(emb, onmat, counts, device)
    n_lists = Y.shape[1]
    batch_size = resolve_batch_size(batch_size, _draws(counts, sampling, 1.0))
    kw = dict(batch_size=batch_size, sampling=sampling, precision=precision,
              ema=ema, sample_power=sample_power)
    curve: list[float] = []
    if epochs is None:
        fold = name_folds(counts, J, fold_seed)
        trainers = [ListTrainer(X, Y, W, np.flatnonzero(fold != j), seed + j,
                                **kw) for j in range(J)]
        epochs, curve = _select_epochs(
            trainers, [np.flatnonzero(fold == j) for j in range(J)],
            max_epochs, patience)
        del trainers
    tr = ListTrainer(X, Y, W, np.arange(len(X)), seed, **kw)
    for _ in range(int(epochs)):
        tr.epoch()
    tr.finalize()
    state = list_model_state(tr.model, groups, embedding)
    state["epochs"] = int(epochs)  # read back by add_list_models()
    if path is not None:
        torch.save(state, path)
        _log(verbose, f"  saved list models ({n_lists} lists, {epochs} "
                      f"epochs) to {path}")
    return dict(epochs=int(epochs), cv_curve=curve, state=state)


def add_list_models(path: str, emb: npt.ArrayLike, onmat: npt.ArrayLike,
                    counts: npt.ArrayLike, groups: Sequence[str],
                    out: str | None = None, field: str | None = None,
                    epochs: int | None = None,
                    batch_size: int | None = None, seed: int = 42,
                    sampling: str = "people", precision: str = "auto",
                    ema: float | None = None, sample_power: float = 1.0,
                    verbose: bool = True) -> dict[str, Any]:
    """Add networks for new lists to saved list models.

    The network of each list shares no parameters with the others, so the
    networks of the new lists are trained alone, on the names `emb` with the
    people `counts`, and appended to the saved networks, which are unchanged.
    For a model fit with lbisg(), pass the names of the people in the data;
    for a model fit on the lists alone, the union of all the lists, old and
    new, with a count of one each.

    Args:
        path: saved models (save_models() or fit_list_model()).
        emb: (n_names, D) embeddings of the training names.
        onmat: (n_names, L_new) 0/1 membership in each new list.
        counts: (n_names,) number of people with each name.
        groups: identifiers of the new lists.
        out: file to write (None: overwrite `path`).
        field: name field to extend in a file with several fields.
        epochs: number of epochs (None: the number stored with the saved
            models, or 2).
        batch_size, seed, sampling, precision, ema, sample_power: see
            fit_list_model().

    Returns:
        dict with the number of epochs and the list identifiers of the
        extended model.
    """
    ck = torch.load(path, map_location="cpu", weights_only=False)
    multi = "fields" in ck
    if multi:
        if field is None or field not in ck["fields"]:
            raise ValueError(f"{path} has models for {list(ck['fields'])}; "
                             f"name one of them as `field`.")
        old = ck["fields"][field]
    else:
        old = ck
    groups = [groups] if isinstance(groups, str) else [str(g) for g in groups]
    dup = sorted(set(groups) & set(old["groups"]))
    if dup:
        raise ValueError(f"The saved models already have lists {dup}.")
    if old.get("kind") == "ridge":
        if np.asarray(emb).shape[1] != int(old["dim"]):
            raise ValueError(f"The embeddings have {np.asarray(emb).shape[1]}"
                             f" dimensions; the saved model expects "
                             f"{old['dim']}.")
        merged = _add_ridge_lists(old, emb, onmat, counts, groups)
        if multi:
            ck["fields"][field] = merged
        else:
            ck = merged
        torch.save(ck, out or path)
        _log(verbose, f"  added {len(groups)} ridge lists (penalty "
                      f"{old['lam']:g}) to {out or path}")
        return dict(epochs=None, groups=merged["groups"])
    if np.asarray(emb).shape[1] != old["state"]["W1"].shape[1]:
        raise ValueError(f"The embeddings have {np.asarray(emb).shape[1]} "
                         f"dimensions; the saved models expect "
                         f"{old['state']['W1'].shape[1]}.")
    if epochs is None:
        epochs = int(old.get("epochs", 2))
    res = fit_list_model(emb, onmat, counts, groups, None, epochs=epochs,
                         batch_size=batch_size, seed=seed,
                         embedding=old.get("embedding", ""), verbose=False,
                         sampling=sampling, precision=precision, ema=ema,
                         sample_power=sample_power)
    new = res["state"]
    merged = dict(old)
    merged["state"] = {k: (torch.cat([old["state"][k], new["state"][k]])
                           if k in new["state"] and torch.is_tensor(v) else v)
                       for k, v in old["state"].items()}
    merged["groups"] = list(old["groups"]) + groups
    if multi:
        ck["fields"][field] = merged
    else:
        ck = merged
    torch.save(ck, out or path)
    _log(verbose, f"  added {len(groups)} list models ({epochs} epochs) to "
                  f"{out or path}")
    return dict(epochs=int(epochs), groups=merged["groups"])


# ---------------------------------------------------------------------------
# Clusters, the number of clusters and the posterior
# ---------------------------------------------------------------------------
def logodds(F: npt.ArrayLike) -> Array:
    """Log-odds of the list scores, after clipping the scores to
    [EPS_Z, 1 - EPS_Z]."""
    F = np.clip(np.asarray(F, float), EPS_Z, 1 - EPS_Z)
    return np.log(F) - np.log(1 - F)


CLUSTER_METHODS = ("auto", "minibatch", "faiss", "emeans")


def _emeans_class() -> Any:
    """The e-means class (faiss contrib/e_means, Torch implementation).

    e-means is not part of the released faiss packages. It is imported from
    faiss.contrib.e_means when the installed faiss includes it, and otherwise
    from the directory in the environment variable WRU_EMEANS_PATH (the
    `contrib` directory of a faiss source checkout).
    """
    import os
    import sys
    try:
        from faiss.contrib.e_means.e_means_torch import Emeans
        return Emeans
    except ImportError:
        pass
    path = os.environ.get("WRU_EMEANS_PATH")
    if path:
        if path not in sys.path:
            sys.path.insert(0, path)
        try:
            from e_means.e_means_torch import Emeans
            return Emeans
        except ImportError as err:
            raise ImportError(
                f"cluster_method='emeans': could not import e_means from "
                f"WRU_EMEANS_PATH={path}: {err}") from err
    raise ImportError(
        "cluster_method='emeans' requires faiss contrib/e_means, which is not "
        "in the released faiss packages. Clone the faiss repository and set "
        "WRU_EMEANS_PATH to its `contrib` directory, or use "
        "cluster_method='faiss' or 'minibatch'.")


def resolve_cluster_method(method: str) -> str:
    """"auto" is e-means when it can be imported and mini-batch k-means
    otherwise."""
    if method not in CLUSTER_METHODS:
        raise ValueError(f"cluster_method must be one of {CLUSTER_METHODS}")
    if method != "auto":
        return method
    try:
        _emeans_class()
        return "emeans"
    except ImportError:
        return "minibatch"


def _fit_centres(Z: Array, rows: IntArray, K: int, seed: int,
                 method: str) -> Array:
    """K centres fit on the observations Z[rows] (one row per person)."""
    if method == "minibatch":
        km = MiniBatchKMeans(K, random_state=seed, n_init=3,
                             compute_labels=False).fit(Z[rows])
        return km.cluster_centers_
    if method == "faiss":
        # Exact Lloyd iterations on the distinct score vectors, weighted by
        # their number of people, started from K vectors drawn in proportion
        # to these weights (faiss's own start draws them uniformly).
        import faiss
        u, cnt = np.unique(Z[rows], axis=0, return_counts=True)
        if K >= len(u):
            return u.astype(float)
        x = np.ascontiguousarray(u, dtype=np.float32)
        wt = cnt.astype(np.float32)
        init = x[np.random.default_rng(seed).choice(
            len(x), K, replace=False, p=wt / wt.sum())]
        km = faiss.Kmeans(x.shape[1], K, niter=100, nredo=1, seed=seed,
                          gpu=faiss.get_num_gpus() > 0,
                          max_points_per_centroid=10**9,
                          min_points_per_centroid=1, verbose=False)
        km.train(x, weights=wt, init_centroids=init)
        return km.centroids.astype(float)
    if method == "emeans":
        # e-means with its default settings, on one row per person, so that
        # each distinct score vector is weighted by its number of people.
        Emeans = _emeans_class()
        dev = "cuda" if torch.cuda.is_available() else "cpu"
        x = torch.from_numpy(
            np.ascontiguousarray(Z[rows], dtype=np.float32)).to(dev)
        em = Emeans(x.shape[1], K, seed=seed)
        C, _ = em.train(x)
        C = C if isinstance(C, torch.Tensor) else torch.as_tensor(C)
        return C.detach().double().cpu().numpy()
    raise ValueError(f"cluster_method must be one of {CLUSTER_METHODS}")


def kmeans_occupied(Z: Array, rows: npt.ArrayLike, K: int,
                    seed: int = 0, method: str = "minibatch",
                    ) -> tuple[IntArray, int]:
    """K-means on the log-odds list scores.

    The centres are fit on the observations `rows`, and each observation is
    assigned to the nearest centre. Centres with no observation from `rows`
    are dropped and the observations are reassigned, until each centre has at
    least one observation from `rows`. Without this step, a cluster could
    have P(B = b) = 0 among the fitting observations, and Q(K) would be
    infinite for any held-out observation in that cluster.

    Args:
        Z: (N, L) log-odds list scores.
        rows: indices of the observations used to fit the centres.
        K: number of centres.
        seed: random seed.
        method: "minibatch" (scikit-learn MiniBatchKMeans, the default),
            "faiss" (exact k-means in faiss, weighted by the number of people
            with each score vector, on the GPU when one is available) or
            "emeans" (e-means, arXiv:2611.09501, a mini-batch k-means with
            exponentially averaged cluster counts and sums and revival of
            low-value centres; requires faiss contrib/e_means, see
            _emeans_class(), and is fast on a GPU). "auto" is "emeans" when
            e-means can be imported and "minibatch" otherwise (the default
            of lbisg_field()).

    Returns:
        (labels, K_used): the (N,) cluster of each observation and the
        number of clusters actually used.
    """
    rows = np.asarray(rows, np.int64)
    uniq, inv = np.unique(Z, axis=0, return_inverse=True)
    inv = np.asarray(inv).ravel()
    method = resolve_cluster_method(method)
    centers = _fit_centres(Z, rows, K, seed, method)
    labels_u = pairwise_distances_argmin(uniq, centers)
    while True:
        kept = np.unique(labels_u[inv[rows]])
        if len(kept) == len(centers):
            break
        centers = centers[kept]
        labels_u = pairwise_distances_argmin(uniq, centers)
    return labels_u[inv], len(centers)


def _geo_setup(
        geo: npt.ArrayLike, prior: npt.ArrayLike,
) -> tuple[IntArray, Array, int, Array, Array]:
    """People per geography and the geography-level prior matrix M."""
    geo = np.asarray(geo, np.int64)
    prior = np.asarray(prior, float)
    n_geo = int(geo.max()) + 1
    w = np.bincount(geo, minlength=n_geo).astype(float)
    M = np.column_stack([
        np.bincount(geo, weights=prior[:, r], minlength=n_geo)
        / np.maximum(w, 1)
        for r in range(prior.shape[1])
    ])
    return geo, prior, n_geo, w, M


def wls_pi(C: sparse.csr_matrix, M: Array, w: Array, take: Array) -> Array:
    """P(B = b | R = r) by weighted least squares.

    Args:
        C: (G, K) sparse counts of people by geography and cluster.
        M: (G, R) prior P(R = r | G = g).
        w: (G,) people per geography (the weights W).
        take: (G,) 1 for the geographies used in the fit, 0 otherwise.

    Returns:
        (R, K) array, with each row normalized to sum to one.
    """
    R = M.shape[1]
    XtWX = M.T @ ((w * take)[:, None] * M)
    XtWY = np.asarray(C.T @ (M * take[:, None])).T
    Pi = np.linalg.solve(XtWX + RIDGE * np.eye(R), XtWY)
    Pi = np.maximum(Pi, FLOOR)
    return Pi / Pi.sum(1, keepdims=True)


def shrink_pi(Pi: Array, p_b: npt.ArrayLike, shrink: float) -> Array:
    """Shrink P(B = b | R = r) toward the cluster share P(B = b).

    Returns (1 - shrink) * Pi + shrink * p_b for every group r. With
    shrink > 0 no cell falls below shrink * P(B = b), so a cluster whose
    estimate hit the floor can no longer drive a group's posterior to zero
    whatever the geography says. shrink = 0 returns Pi unchanged.
    """
    if shrink <= 0:
        return Pi
    return (1 - shrink) * Pi + shrink * np.asarray(p_b, float)[None, :]


def geo_folds(geo: IntArray, J: int) -> IntArray:
    """J folds of geographic units with approximately equal numbers of people.

    The units are sorted from largest to smallest and assigned to folds
    0, 1, ..., J - 1, 0, 1, ... in that order.
    """
    n_geo = int(np.max(geo)) + 1
    w = np.bincount(geo, minlength=n_geo).astype(float)
    fold = np.zeros(n_geo, int)
    fold[np.argsort(-w, kind="stable")] = np.arange(n_geo) % J
    return fold


def split_units(n_geo: int, frac: float = 0.2, seed: int = 0) -> IntArray:
    """Random split of the geographic units into training (0) and validation.

    Training units are coded 0 and validation units 1.

    Each unit is in the validation set with probability `frac`.
    """
    return (np.random.default_rng(seed).random(n_geo) < frac).astype(int)


def fold_term(Z: Array, geo: IntArray, M: Array, w: Array, n_geo: int,
              K: int, j: int, fold: IntArray,
              seed: int = 0,
              cluster_method: str = "auto") -> tuple[float, int]:
    """Sum of the log ratios in Q(K) over the units with fold == j.

    The clusters and P(B = b | R = r) are fit on the units with fold != j.
    """
    obs_fold = fold[geo]
    train = np.flatnonzero(obs_fold != j)
    test = np.flatnonzero(obs_fold == j)
    bins, K_used = kmeans_occupied(Z, train, K, seed, cluster_method)
    C = sparse.coo_matrix(
        (np.ones(len(train)), (geo[train], bins[train])),
        shape=(n_geo, K_used)).tocsr()
    Pi = wls_pi(C, M, w, (fold != j).astype(float))
    p_b_given_g = np.einsum("ir,ri->i", M[geo[test]], Pi[:, bins[test]])
    p_b = np.bincount(bins[train], minlength=K_used).astype(float) / len(train)
    log_ratio = np.log(p_b_given_g) - np.log(p_b[bins[test]])
    return float(log_ratio.sum()), K_used


def select_K(F: npt.ArrayLike, geo: npt.ArrayLike, prior: npt.ArrayLike,
             grid: Sequence[int] | None = None, J: int = 5, seed: int = 0,
             extend: bool = True, verbose: bool = True,
             method: str = "split", val_frac: float = 0.2,
             split_seed: int = 0, cluster_method: str = "auto",
             ) -> tuple[int, list[tuple[int, float]]]:
    """Determine the number of clusters K by maximizing the criterion Q(K).

    Q(K) is the mean of log P(B | G) - log P(B) over held-out observations,
    with both probabilities fit on the other geographic units. With
    method="split" (the default), each unit is held out with probability
    `val_frac`. With method="crossfit", the units are divided into J folds of
    approximately equal numbers of people. Each fold is then held out once.

    Values of K below R, or at least the number of distinct score vectors in
    the training data, are excluded. As long as Q(K) is largest at the top of
    the grid, the grid is extended upward by a factor of 1.5.

    Args:
        F: (N, L) list scores per person.
        geo: (N,) 0-based geography of each person.
        prior: (N, R) P(R = r | G) per person, with rows that sum to one.
        grid: candidate values of K (default DEFAULT_GRID).
        J: number of geographic folds (method="crossfit" only).
        seed: random seed for K-means.
        extend: extend the grid upward while the maximum is at the top of
            the grid.
        verbose: print Q(K) as it is computed.
        method: "split" or "crossfit".
        val_frac: probability that a unit is in the validation set
            (method="split" only).
        split_seed: seed of the split (method="split" only).
        cluster_method: see kmeans_occupied() (method).

    Returns:
        (K_star, curve): the selected K and a sorted list of (K, Q(K)).
    """
    Z = logodds(F)
    geo, prior, n_geo, w, M = _geo_setup(geo, prior)
    R = M.shape[1]
    if method == "split":
        fold = split_units(n_geo, val_frac, split_seed)
        held = [1]
        if not ((fold[geo] == 1).any() and (fold[geo] == 0).any()):
            raise ValueError(
                "Choosing K needs geographic units in both the training and "
                "the validation sets. Use more units or another val_frac.")
    elif method == "crossfit":
        fold = geo_folds(geo, J)
        held = list(range(J))
        if len(np.unique(fold)) < J:
            raise ValueError(
                f"Choosing K needs at least J = {J} geographic units")
    else:
        raise ValueError("method must be 'split' or 'crossfit'")
    n_held = int(sum((fold[geo] == j).sum() for j in held))
    limit = min(len(np.unique(Z[fold[geo] != j], axis=0))
                for j in held) - 1
    grid = sorted({int(k) for k in (grid or DEFAULT_GRID)
                   if R <= int(k) <= limit})
    if not grid:
        grid = [max(R, min(limit, 10))]
    curve: list[tuple[int, float]] = []
    done: set[int] = set()

    def run(candidates: Sequence[int]) -> None:
        for K in candidates:
            if K in done:
                continue
            terms = [fold_term(Z, geo, M, w, n_geo, K, j, fold, seed,
                               cluster_method)
                     for j in held]
            curve.append((int(K), sum(t[0] for t in terms) / n_held))
            done.add(K)
            _log(verbose, f"  Q(K = {K}) = {curve[-1][1]:.6f}")

    run(grid)
    best = max(curve, key=lambda kq: kq[1])[0]
    while extend and best == max(k for k, _ in curve) and best < limit:
        new = min(int(best * 1.5), limit)
        if new <= best:
            break
        run([new])
        best = max(curve, key=lambda kq: kq[1])[0]
    return best, sorted(curve)


DEFAULT_SHRINK_GRID = [0, 0.01, 0.02, 0.05, 0.1, 0.2, 0.3, 0.5]


def select_shrink(F: npt.ArrayLike, geo: npt.ArrayLike,
                  prior: npt.ArrayLike, K: int,
                  grid: Sequence[float] | None = None, J: int = 5,
                  seed: int = 0, verbose: bool = True,
                  method: str = "split", val_frac: float = 0.2,
                  split_seed: int = 0, cluster_method: str = "auto",
                  ) -> tuple[float, list[tuple[float, float]]]:
    """Choose the shrinkage weight of shrink_pi() by the held-out Q.

    The held-out units are those of select_K() with the same method,
    val_frac, split_seed and J. On each held-out set, the clusters and
    P(B = b | R = r) are fit on the other units, and each candidate weight is
    scored by the mean held-out log P(B | G) - log P(B) under the shrunk
    matrix. No group labels are used.

    Returns:
        (shrink_star, curve): the selected weight and a sorted list of
        (shrink, Q).
    """
    Z = logodds(F)
    geo, prior, n_geo, w, M = _geo_setup(geo, prior)
    if method == "split":
        fold = split_units(n_geo, val_frac, split_seed)
        held = [1]
    elif method == "crossfit":
        fold = geo_folds(geo, J)
        held = list(range(J))
    else:
        raise ValueError("method must be 'split' or 'crossfit'")
    cand = sorted({float(v) for v in (grid or DEFAULT_SHRINK_GRID)
                   if 0 <= float(v) < 1})
    total = np.zeros(len(cand))
    n_held = 0
    for j in held:
        train = np.flatnonzero(fold[geo] != j)
        test = np.flatnonzero(fold[geo] == j)
        n_held += len(test)
        bins, K_used = kmeans_occupied(Z, train, K, seed, cluster_method)
        C = sparse.coo_matrix(
            (np.ones(len(train)), (geo[train], bins[train])),
            shape=(n_geo, K_used)).tocsr()
        Pi = wls_pi(C, M, w, (fold != j).astype(float))
        p_b = np.bincount(bins[train], minlength=K_used) / len(train)
        for i, v in enumerate(cand):
            pbg = np.einsum("ir,ri->i", M[geo[test]],
                            shrink_pi(Pi, p_b, v)[:, bins[test]])
            total[i] += float((np.log(pbg) - np.log(p_b[bins[test]])).sum())
    curve = [(v, float(t) / n_held) for v, t in zip(cand, total)]
    for v, q in curve:
        _log(verbose, f"  Q(shrink = {v:g}) = {q:.6f}")
    best = max(curve, key=lambda vq: vq[1])[0]
    return best, curve


def fit_posterior(
        F: npt.ArrayLike, geo: npt.ArrayLike, prior: npt.ArrayLike, K: int,
        seed: int = 0, shrink: float = 0.0, cluster_method: str = "auto",
) -> tuple[Array, IntArray, int, Array]:
    """lBISG posterior for all observations.

    The observations are clustered, P(B = b | R = r) is estimated by weighted
    least squares (and shrunk toward the cluster share when shrink > 0), and
    the posterior is computed by Bayes' rule.

    Returns:
        (posterior, bins, K_used, Pi): the (N, R) posterior, the cluster of
        each person, the number of clusters used, and the (R, K_used) matrix
        of P(B = b | R = r), after any shrinkage.
    """
    Z = logodds(F)
    geo, prior, n_geo, w, M = _geo_setup(geo, prior)
    bins, K_used = kmeans_occupied(Z, np.arange(len(Z)), K, seed,
                                   cluster_method)
    C = sparse.coo_matrix((np.ones(len(Z)), (geo, bins)),
                          shape=(n_geo, K_used)).tocsr()
    Pi = wls_pi(C, M, w, np.ones(n_geo))
    p_b = np.bincount(bins, minlength=K_used) / len(bins)
    Pi = shrink_pi(Pi, p_b, float(shrink))
    post = prior * Pi[:, bins].T
    post = post / np.maximum(post.sum(1, keepdims=True), 1e-300)
    return post, bins, K_used, Pi


def lbisg_field(emb_unique: npt.ArrayLike, idx: npt.ArrayLike,
                onmat_unique: npt.ArrayLike, geo: npt.ArrayLike,
                prior: npt.ArrayLike, K: int | None = None,
                grid: Sequence[int] | None = None, n_folds: int = 5,
                geo_folds_J: int = 5, max_epochs: int = 3,
                patience: int | None = None,
                batch_size: int | None = None, seed: int = 42,
                verbose: bool = True, k_method: str = "split",
                val_frac: float = 0.2,
                split_seed: int = 0, keep_model: bool = False,
                groups: Sequence[str] | None = None,
                embedding: str = "intfloat/multilingual-e5-large",
                shrink: float | str = 0.0,
                shrink_grid: Sequence[float] | None = None,
                cluster_method: str = "auto",
                epochs: int | None = None, sampling: str = "people",
                precision: str = "auto", ema: float | None = None,
                sample_power: float = 1.0, list_method: str = "mlp",
                ridge_features: int | None = None,
                ridge_power: float = 0.5,
                ridge_lambdas: Sequence[float] | None = None,
                ) -> dict[str, Any]:
    """lBISG for one name field.

    With `keep_model`, the list models are also fit to all the distinct
    names, for the mean of the numbers of epochs selected in the folds, and
    returned as `model_state` for save_models().

    Args:
        emb_unique: (n_names, D) embeddings of the distinct names.
        idx: (N,) 0-based index into emb_unique of the name of each person.
        onmat_unique: (n_names, L) 0/1 list membership of each name.
        geo: (N,) 0-based geography of each person.
        prior: (N, R) P(R = r | G) per person, with rows that sum to one.
        K: number of clusters, or None to determine K with select_K().
        grid: candidate values of K.
        n_folds: number of name folds for the list scores.
        geo_folds_J: number of geographic folds when
            k_method="crossfit".
        max_epochs, patience, batch_size, seed, epochs, sampling,
            precision, ema, sample_power: see list_scores_oof().
        list_method: "mlp" (list_scores_oof()) or "ridge"
            (ridge_scores_oof(), with n_features=ridge_features,
            weight_power=ridge_power and lambdas=ridge_lambdas).
        verbose: print progress.
        k_method, val_frac, split_seed: see select_K() (method, val_frac,
            split_seed).
        shrink: weight on the cluster share in P(B = b | R = r), a number in
            [0, 1), or "auto" to choose it with select_shrink().
        shrink_grid: candidate weights for shrink="auto".
        cluster_method: k-means implementation, see kmeans_occupied()
            (method).

    Returns:
        dict with posterior (N, R), K, K_used, Q (list of (K, Q(K)) or None),
        shrink, Q_shrink, scores (N, L) and the epochs selected in each name
        fold.
    """
    idx = np.asarray(idx, np.int64)
    geo = np.asarray(geo, np.int64)
    emb_unique = np.asarray(emb_unique)
    counts = np.bincount(idx, minlength=len(emb_unique)).astype(float)
    used = np.flatnonzero(counts > 0)
    remap = np.full(len(emb_unique), -1, np.int64)
    remap[used] = np.arange(len(used))

    if list_method not in ("mlp", "ridge"):
        raise ValueError('list_method must be "mlp" or "ridge"')
    _log(verbose, f"  fitting list scores on {len(used)} distinct names")
    if list_method == "ridge":
        scores, info = ridge_scores_oof(
            emb_unique[used], np.asarray(onmat_unique)[used], counts[used],
            J=int(n_folds), seed=int(seed), verbose=verbose,
            n_features=None if ridge_features is None
            else int(ridge_features),
            weight_power=float(ridge_power),
            lambdas=None if ridge_lambdas is None
            else [float(v) for v in ridge_lambdas])
    else:
        scores, info = list_scores_oof(
            emb_unique[used], np.asarray(onmat_unique)[used],
            counts[used], J=int(n_folds), max_epochs=int(max_epochs),
            patience=None if patience is None else int(patience),
            batch_size=None if batch_size is None else int(batch_size),
            seed=int(seed), verbose=verbose,
            epochs=None if epochs is None else int(epochs),
            sampling=sampling, precision=precision,
            ema=None if ema is None else float(ema),
            sample_power=float(sample_power))
    state = None
    if keep_model and list_method == "ridge":
        # the median of the penalties selected in the name folds
        lam = float(np.median([info[k]["selected_lambda"] for k in info]))
        state = fit_ridge_model(
            emb_unique[used], np.asarray(onmat_unique)[used], counts[used],
            groups or [], None, lam=lam, J=int(n_folds),
            n_features=None if ridge_features is None
            else int(ridge_features),
            weight_power=float(ridge_power), seed=int(seed),
            embedding=embedding, verbose=verbose)["state"]
    elif keep_model:
        ep = max(1, int(round(np.mean([info[k]["selected_epochs"]
                                       for k in info]))))
        state = fit_list_model(
            emb_unique[used], np.asarray(onmat_unique)[used], counts[used],
            groups or [], None, epochs=ep,
            batch_size=None if batch_size is None else int(batch_size),
            seed=int(seed), embedding=embedding, verbose=verbose,
            sampling=sampling, precision=precision,
            ema=None if ema is None else float(ema),
            sample_power=float(sample_power))["state"]
    res = lbisg_field_scores(scores[remap[idx]], geo, prior, K=K, grid=grid,
                             geo_folds_J=geo_folds_J, verbose=verbose,
                             k_method=k_method, val_frac=val_frac,
                             split_seed=split_seed, shrink=shrink,
                             shrink_grid=shrink_grid,
                             cluster_method=cluster_method)
    res["epochs"] = [info[k]["selected_epochs"] for k in sorted(info)]
    res["model_state"] = state
    return res


def lbisg_field_scores(F: npt.ArrayLike, geo: npt.ArrayLike,
                       prior: npt.ArrayLike, K: int | None = None,
                       grid: Sequence[int] | None = None,
                       geo_folds_J: int = 5, verbose: bool = True,
                       k_method: str = "split", val_frac: float = 0.2,
                       split_seed: int = 0, shrink: float | str = 0.0,
                       shrink_grid: Sequence[float] | None = None,
                       cluster_method: str = "auto",
                       ) -> dict[str, Any]:
    """lBISG for one name field from given list scores.

    Clusters the scores, selects K when K is None, and computes the
    posterior. lbisg_field() calls it after fitting the list scores; with
    pre-trained list models it is called on the scores of pretrained_scores().

    Args:
        F: (N, L) list scores per person, in (0, 1).
        geo, prior, K, grid, geo_folds_J, verbose, k_method, val_frac,
            split_seed, shrink, shrink_grid, cluster_method: see
            lbisg_field().

    Returns:
        dict with posterior (N, R), K, K_used, Q (list of (K, Q(K)) or None),
        shrink, Q_shrink (list of (shrink, Q) or None) and scores (N, L).
    """
    F = np.asarray(F, float)
    geo = np.asarray(geo, np.int64)
    cluster_method = resolve_cluster_method(cluster_method)
    _log(verbose, f"  clustering with {cluster_method}")
    curve: list[tuple[int, float]] | None = None
    if K is None:
        K, curve = select_K(F, geo, prior, grid=grid, J=int(geo_folds_J),
                            verbose=verbose, method=k_method,
                            val_frac=float(val_frac),
                            split_seed=int(split_seed),
                            cluster_method=cluster_method)
        _log(verbose, f"  selected K = {K}")
    shrink_curve: list[tuple[float, float]] | None = None
    if isinstance(shrink, str):
        if shrink != "auto":
            raise ValueError("shrink must be a number in [0, 1) or 'auto'")
        shrink, shrink_curve = select_shrink(
            F, geo, prior, int(K), grid=shrink_grid, J=int(geo_folds_J),
            verbose=verbose, method=k_method, val_frac=float(val_frac),
            split_seed=int(split_seed), cluster_method=cluster_method)
        _log(verbose, f"  selected shrink = {shrink:g}")
    shrink = float(shrink)
    if not 0 <= shrink < 1:
        raise ValueError("shrink must be in [0, 1)")
    post, _, K_used, _ = fit_posterior(F, geo, prior, int(K), shrink=shrink,
                                       cluster_method=cluster_method)
    return dict(posterior=post, K=int(K), K_used=int(K_used), Q=curve,
                shrink=shrink, Q_shrink=shrink_curve, scores=F,
                cluster_method=cluster_method)


def pretrained_scores(emb_unique: npt.ArrayLike, path: str,
                      field: str = "surname") -> tuple[Array, list[str]]:
    """List scores from saved list models.

    The checkpoint holds one network per list (D -> 256 -> 128 -> 1, ReLU),
    stored as stacked weights W1 (L, D, 256), b1 (L, 256), W2 (L, 256, 128),
    b2 (L, 128), W3 (L, 128) and b3 (L), with the list identifiers in
    `groups`. A file written by save_models() holds such a model for each
    name field under `fields`; a file with a single model is used for any
    field. The networks share no parameters. Dropout is off at prediction.

    Args:
        emb_unique: (n_names, D) embeddings of the distinct names, from the
            embedding model named in the checkpoint.
        path: path to the .pt checkpoint.
        field: name field ("surname" or "first") to read from a file with
            several fields.

    Returns:
        (scores, groups): the (n_names, L) scores and the list identifiers.
    """
    ck = torch.load(path, map_location="cpu", weights_only=False)
    if "fields" in ck:
        if field not in ck["fields"]:
            raise ValueError(f"{path} has no list models for the {field} "
                             f"field.")
        ck = ck["fields"][field]
    if ck.get("kind") == "ridge":
        X = torch.as_tensor(np.asarray(emb_unique, np.float32),
                            device=_device())
        if X.shape[1] != int(ck["dim"]):
            raise ValueError(f"The embeddings have {X.shape[1]} dimensions; "
                             f"the model expects {ck['dim']}.")
        if len(X) == 0:
            return (np.zeros((0, len(ck["groups"])), np.float32),
                    [str(g) for g in ck["groups"]])
        return _ridge_state_scores(ck, X), [str(g) for g in ck["groups"]]
    s = {k: v.float() for k, v in ck["state"].items()}
    X = torch.as_tensor(np.asarray(emb_unique, np.float32))
    if X.shape[1] != s["W1"].shape[1]:
        raise ValueError(f"The embeddings have {X.shape[1]} dimensions; the "
                         f"model expects {s['W1'].shape[1]}.")
    out = []
    with torch.no_grad():
        for i in range(0, len(X), 4096):
            x = X[i:i + 4096]
            h = torch.relu(torch.einsum("bd,ldh->blh", x, s["W1"]) + s["b1"])
            h = torch.relu(torch.einsum("blh,lhk->blk", h, s["W2"]) + s["b2"])
            out.append(torch.sigmoid(
                torch.einsum("blk,lk->bl", h, s["W3"]) + s["b3"]).numpy())
    scores = (np.concatenate(out) if out
              else np.zeros((0, s["b3"].shape[0]), np.float32))
    return scores, [str(g) for g in ck["groups"]]


def combine_fields(posteriors: Sequence[npt.ArrayLike],
                   prior: npt.ArrayLike) -> Array:
    """Combine the posteriors of several name fields.

    P(R | B_F, B_S, G) is proportional to
    P(R | B_F, G) * P(R | B_S, G) / P(R | G), assuming that the clusters of
    the two fields are independent given R and G.

    Args:
        posteriors: list of (N, R) posteriors, one per name field.
        prior: (N, R) P(R = r | G) per person.

    Returns:
        (N, R) combined posterior, with rows that sum to one.
    """
    prior = np.asarray(prior, float)
    out = np.ones_like(prior)
    for p in posteriors:
        out = out * np.asarray(p, float)
    out = out / np.maximum(prior, 1e-300) ** (len(posteriors) - 1)
    out[prior <= 0] = 0
    return out / np.maximum(out.sum(1, keepdims=True), 1e-300)


# ---------------------------------------------------------------------------
# Estimating the geographic prior from the lists
# ---------------------------------------------------------------------------
def _list_rates(onmat: Array, geo: IntArray,
                n_geo: int) -> tuple[Array, Array]:
    """Share of people in each geography with a name on each list."""
    w = np.bincount(geo, minlength=n_geo).astype(float)
    rho = np.column_stack([
        np.bincount(geo, weights=onmat[:, r], minlength=n_geo)
        for r in range(onmat.shape[1])
    ])
    return rho / np.maximum(w, 1)[:, None], w


def _normalize_to(theta: Array, target: Array) -> Array:
    """Scale the shares in each geography to sum to `target`.

    Geographies in which each estimate is zero are assigned the overall mix of
    the block.
    """
    total = theta.sum(1)
    positive = total > 1e-12
    if positive.any():
        mix = theta[positive].sum(0) / max(theta[positive].sum(), 1e-12)
    else:
        mix = np.full(theta.shape[1], 1 / theta.shape[1])
    theta = np.where(positive[:, None],
                     theta / np.maximum(total, 1e-12)[:, None],
                     mix[None, :])
    return theta * target[:, None]


def _check_coverage(pi: Array, a: Array, lam: float) -> None:
    """Warn when an estimated coverage is not in (lam, 1].

    A coverage outside this range means that the assumptions of the recovery
    do not hold.
    """
    bad = ~np.isfinite(pi) | (a <= 0) | (pi <= lam) | (pi > 1 + 1e-9)
    if bad.any():
        warnings.warn(
            f"estimated coverage outside (lambda, 1] for lists "
            f"{np.flatnonzero(bad).tolist()}: the assumptions of the "
            f"prevalence recovery do not hold at lambda = {lam}",
            stacklevel=3)


def _recover_block(rho: Array, target: Array, weights: Array,
                   lam: float = 0.0) -> tuple[Array, Array]:
    """Estimate the shares of the groups in one block.

    A block is a coarse group, or the whole population. With lam = 0, the
    inverse coverages 1 / pi are fit by non-negative least squares. With
    lam > 0, members of each group are assumed to have a name on each of the
    other lists in the block at rate lam. The shares are then B Pi^{-1}, with
    negative shares set to zero. Finally, the shares are scaled to sum to
    `target` in each geography.

    Args:
        rho: (G, Rc) list rates of the groups in the block.
        target: (G,) total share of the block in each geography.
        weights: (G,) weight of each geography.
        lam: assumed cross-group list rate within the block.

    Returns:
        (Theta, coverage): the (G, Rc) recovered shares and the estimated
        coverage P(L_r = 1 | R = r) of each list.
    """
    sw = np.sqrt(np.maximum(weights, 0))
    if lam == 0:
        u, _ = nnls(rho * sw[:, None], target * sw)
        theta = rho * u[None, :]
        coverage = np.where(u > 0, 1 / np.maximum(u, 1e-300), np.nan)
    else:
        a = np.linalg.lstsq(rho * sw[:, None], target * sw, rcond=None)[0]
        with np.errstate(divide="ignore", invalid="ignore"):
            pi = lam + (1 - lam * a.sum()) / a
        _check_coverage(pi, a, lam)
        Pi = np.diag(pi - lam) + lam * np.ones((len(pi), len(pi)))
        theta = np.maximum(rho @ np.linalg.inv(Pi), 0)
        coverage = pi
    return _normalize_to(theta, target), coverage


def _recover_joint(rho: Array, Mc: Array, coarse_of: IntArray,
                   weights: Array, lam: float,
                   gamma: float) -> tuple[Array, Array]:
    """Estimate subgroup shares when lists also overlap across coarse groups.

    Members of a group are assumed to have a name on the list of another
    group at rate lam within their coarse group and gamma outside it. The
    coverages and the shares B Pi^{-1} are solved for all groups together,
    with negative shares set to zero. The shares in each coarse group are then
    scaled to the share of that coarse group.

    Args:
        rho: (G, L) list rates, after the contribution of the coarse groups
            without a list is subtracted.
        Mc: (G, C) shares of the coarse groups with at least one list.
        coarse_of: (L,) 0-based column of Mc for the group of each list.
        weights: (G,) weight of each geography.
        lam: cross-group list rate within a coarse group.
        gamma: cross-group list rate across coarse groups.

    Returns:
        (Theta, coverage): the (G, L) recovered shares and the estimated
        coverage of each list.
    """
    n_c = Mc.shape[1]
    sw = np.sqrt(np.maximum(weights, 0))
    A = np.linalg.lstsq(rho * sw[:, None], Mc * sw[:, None], rcond=None)[0]
    a = A.sum(1)
    U = np.eye(n_c)[coarse_of]
    Cm = (lam - gamma) * np.eye(n_c) + gamma * np.ones((n_c, n_c))
    num = 1 - Cm @ (U.T @ a)
    with np.errstate(divide="ignore", invalid="ignore"):
        pi = lam + num[coarse_of] / a
    _check_coverage(pi, a, lam)
    Pi = np.diag(pi - lam) + U @ Cm @ U.T
    theta = np.maximum(rho @ np.linalg.inv(Pi), 0)
    for c in range(n_c):
        cols = np.flatnonzero(coarse_of == c)
        theta[:, cols] = _normalize_to(theta[:, cols], Mc[:, c])
    return theta, pi


def recover_prevalence(
        onmat: npt.ArrayLike, geo: npt.ArrayLike,
        coarse_prior: npt.ArrayLike | None = None,
        coarse_of: npt.ArrayLike | None = None, lam: float = 0.0,
        gamma: float = 0.0,
) -> tuple[Array, Array]:
    """Estimate the share of each group in each geography from the list rates.

    Without a coarse prior, the lists must cover the whole population, and the
    shares in each geography sum to one. With a coarse prior, the shares of the
    subgroups of a coarse group sum to the share of that coarse group, and a
    coarse group with a single subgroup retains the share of that coarse group.
    `lam` and
    `gamma` are the assumed rates at which members of a group have a name on
    the list of another group, within and across coarse groups. With
    gamma > 0, all groups are solved together, and members of a coarse group
    without a list are assumed to have a name on each list at rate gamma.

    Args:
        onmat: (N, L) 0/1 list membership per person.
        geo: (N,) 0-based geography of each person.
        coarse_prior: optional (G, C) coarse shares P(C = c | G) per
            geography.
        coarse_of: (L,) 0-based coarse group of the group of each list.
        lam: assumed cross-group list rate (0 for exclusive lists).
        gamma: assumed list rate across coarse groups (coarse prior only).

    Returns:
        (Theta, coverage): the (G, L) recovered shares per geography and the
        estimated coverage of each list.
    """
    if not 0 <= lam < 1:
        raise ValueError("lambda must be in [0, 1)")
    if not 0 <= gamma <= lam:
        raise ValueError("gamma must be between 0 and lambda")
    onmat = np.asarray(onmat, float)
    geo = np.asarray(geo, np.int64)
    n_geo = int(geo.max()) + 1
    rho, n = _list_rates(onmat, geo, n_geo)
    if coarse_prior is None:
        if gamma > 0:
            raise ValueError("gamma requires a coarse prior")
        return _recover_block(rho, np.ones(n_geo), n, lam)

    Mc = np.asarray(coarse_prior, float)
    if coarse_of is None:
        raise ValueError("coarse_prior requires coarse_of")
    coarse_of = np.asarray(coarse_of, np.int64)
    if gamma > 0:
        listed = np.unique(coarse_of)
        unlisted = np.setdiff1d(np.arange(Mc.shape[1]), listed)
        rho_net = rho - gamma * Mc[:, unlisted].sum(1, keepdims=True)
        return _recover_joint(rho_net, Mc[:, listed],
                              np.searchsorted(listed, coarse_of), n, lam,
                              gamma)

    theta = np.zeros((n_geo, onmat.shape[1]))
    coverage = np.full(onmat.shape[1], np.nan)
    for c in np.unique(coarse_of):
        cols = np.flatnonzero(coarse_of == c)
        if len(cols) == 1:
            # A coarse group with a single subgroup retains the share of that
            # coarse group,
            # and the coverage of that list remains NaN.
            theta[:, cols[0]] = Mc[:, c]
            continue
        theta[:, cols], coverage[cols] = _recover_block(
            rho[:, cols], Mc[:, c], n * Mc[:, c], lam)
    return theta, coverage


# ---------------------------------------------------------------------------
# List quality
# ---------------------------------------------------------------------------
def list_quality(onmat: npt.ArrayLike, geo: npt.ArrayLike,
                 prior: npt.ArrayLike,
                 list_group: npt.ArrayLike | None = None,
                 min_geo_n: int = 1) -> dict[str, Any]:
    """How well the lists separate the groups, estimated without labels.

    Pi[r, l] = P(L_l = 1 | R = r) is fit by least squares on
    P(L_l = 1 | G) = sum_r Pi[r, l] P(R = r | G), with each geography weighted
    by the number of people in that geography. The estimates are then clipped
    to [0, 1].

    Args:
        onmat: (N, L) 0/1 list membership per person.
        geo: (N,) 0-based geography of each person.
        prior: (N, R) P(R = r | G) per person, with rows that sum to one.
        list_group: (L,) 0-based group that corresponds to each list (by
            default, list l corresponds to group l).
        min_geo_n: geographies with fewer than min_geo_n people are excluded
            from the least squares fit of Pi.

    Returns:
        dict with Pi (R, L), the diagonal dominance D, and the coverage and
        precision of each list, plus the group shares q.
    """
    onmat = np.asarray(onmat, float)
    geo, prior, n_geo, w, M = _geo_setup(geo, prior)
    rho, _ = _list_rates(onmat, geo, n_geo)
    keep = w >= max(min_geo_n, 1)
    sw = np.sqrt(w[keep])
    Pi = np.linalg.lstsq(M[keep] * sw[:, None], rho[keep] * sw[:, None],
                         rcond=None)[0]
    Pi = np.clip(Pi, 0, 1)

    n_lists = onmat.shape[1]
    if list_group is None:
        list_group = np.arange(n_lists)
    list_group = np.asarray(list_group, np.int64)
    q = (M * w[:, None]).sum(0) / w.sum()

    # D: for each group, the rate on the list of that group minus the mean rate
    # on the other lists, averaged over groups. With one list and two groups, D
    # is pi_1 - pi_0.
    block = Pi[list_group, :]
    if n_lists == 1 and M.shape[1] == 2:
        D = float(Pi[list_group[0], 0] - Pi[1 - list_group[0], 0])
    elif n_lists == 1:
        D = float(block[0, 0])
    else:
        D = float(np.mean([block[i, i] - np.delete(block[i], i).mean()
                           for i in range(n_lists)]))

    coverage = np.array([Pi[list_group[l], l] for l in range(n_lists)])
    precision = np.array([
        q[list_group[l]] * Pi[list_group[l], l]
        / max((q * Pi[:, l]).sum(), 1e-300)
        for l in range(n_lists)
    ])
    return dict(Pi=Pi, D=D, coverage=coverage, precision=precision, q=q)
