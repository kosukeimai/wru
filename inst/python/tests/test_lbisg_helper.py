"""Tests of lbisg_helper: list scores, clustering, the geographic solve
and the recovery of geographic prevalence."""
from __future__ import annotations

from typing import Any

import numpy as np
import pytest
import torch
from scipy import sparse

import lbisg_helper as lb


def people_from_shares(shares: np.ndarray, rates: np.ndarray,
                       per_geo: int = 1000) -> tuple[np.ndarray, ...]:
    """People whose group and list shares equal `shares` and `rates` exactly.

    Each geography has `per_geo` people split into groups by `shares`
    (G, R), and within group r the first rates[r, l] of the people are on
    list l. The shares and rates must produce whole numbers of people.
    """
    geo, grp, onmat = [], [], []
    for g, row in enumerate(shares):
        for r, s in enumerate(row):
            m = int(round(s * per_geo))
            on = np.zeros((m, rates.shape[1]))
            for col in range(rates.shape[1]):
                on[:int(round(rates[r, col] * m)), col] = 1
            geo += [g] * m
            grp += [r] * m
            onmat.append(on)
    return np.array(geo), np.array(grp), np.vstack(onmat)


# ---------------------------------------------------------------------------
# List scores
# ---------------------------------------------------------------------------
def test_name_folds_balances_people_across_folds() -> None:
    counts = np.random.default_rng(0).integers(1, 50, 500)
    fold = lb.name_folds(counts, J=5, seed=1)
    load = np.bincount(fold, weights=counts, minlength=5)
    assert set(fold) == set(range(5))
    assert load.max() - load.min() <= counts.max()
    np.testing.assert_array_equal(fold, lb.name_folds(counts, J=5, seed=1))


def test_make_net_has_the_requested_layers() -> None:
    net = lb._make_net(8, hidden_dims=(6, 4))
    linear = [m for m in net if isinstance(m, torch.nn.Linear)]
    assert [(m.in_features, m.out_features) for m in linear] == [
        (8, 6), (6, 4), (4, 1)]
    assert net(torch.zeros(3, 8)).shape == (3, 1)


def separable_names(n: int = 400, seed: int = 0) -> tuple[np.ndarray, ...]:
    """Embeddings for which the first two coordinates determine membership in
    two lists."""
    rng = np.random.default_rng(seed)
    emb = rng.normal(size=(n, 4)).astype(np.float32)
    onmat = np.column_stack([emb[:, 0] > 0, emb[:, 1] > 0.5]).astype(float)
    counts = rng.integers(1, 10, n).astype(float)
    return emb, onmat, counts


def test_list_scores_oof_learns_the_lists() -> None:
    emb, onmat, counts = separable_names()
    scores, info = lb.list_scores_oof(emb, onmat, counts, J=3, max_epochs=8,
                                      patience=3, batch_size=64,
                                      verbose=False)
    assert scores.shape == onmat.shape
    assert np.all((scores >= 0) & (scores <= 1))
    assert sorted(info) == [0, 1, 2]
    assert all(1 <= info[k]["selected_epochs"] <= 8 for k in info)
    for col in range(2):
        on = onmat[:, col] == 1
        assert scores[on, col].mean() > scores[~on, col].mean() + 0.2


@pytest.mark.parametrize("power", [0.0, 0.5, 1.0])
def test_ridge_scores_oof_learns_the_lists(power: float) -> None:
    emb, onmat, counts = separable_names()
    scores, info = lb.ridge_scores_oof(emb, onmat, counts, J=3,
                                       n_features=256, weight_power=power,
                                       verbose=False)
    assert scores.shape == onmat.shape
    assert np.all((scores > 0) & (scores < 1))
    assert sorted(info) == [0, 1, 2]
    assert all(info[k]["selected_lambda"] in lb.RIDGE_LAMBDAS for k in info)
    for col in range(2):
        on = onmat[:, col] == 1
        assert scores[on, col].mean() > scores[~on, col].mean() + 0.2


def test_ridge_scores_oof_never_sees_the_scored_names_labels() -> None:
    emb, onmat, counts = separable_names(n=200)
    fold = lb.name_folds(counts, 3, 2026)
    a, _ = lb.ridge_scores_oof(emb, onmat, counts, J=3, n_features=64,
                               verbose=False)
    flipped = onmat.copy()
    flipped[fold == 0] = 1 - flipped[fold == 0]
    b, _ = lb.ridge_scores_oof(emb, flipped, counts, J=3, n_features=64,
                               verbose=False)
    np.testing.assert_allclose(a[fold == 0], b[fold == 0], rtol=1e-5,
                               atol=1e-6)


def test_ridge_platt_handles_a_list_without_members() -> None:
    emb, onmat, counts = separable_names(n=200)
    onmat = np.column_stack([onmat, np.zeros(len(onmat))])
    onmat[0, 2] = 1
    scores, _ = lb.ridge_scores_oof(emb, onmat, counts, J=3, n_features=64,
                                    verbose=False)
    assert np.isfinite(scores).all()
    assert scores[:, 2].max() < 0.5

def test_list_scores_oof_never_sees_the_scored_names_labels() -> None:
    """Changing the labels in fold 0 does not change the scores in fold 0."""
    emb, onmat, counts = separable_names(n=200)
    fold = lb.name_folds(counts, J=3, seed=2026)
    flipped = onmat.copy()
    flipped[fold == 0] = 1 - flipped[fold == 0]
    kw: dict[str, Any] = dict(J=3, max_epochs=3, patience=2, batch_size=64,
                              verbose=False)
    a, _ = lb.list_scores_oof(emb, onmat, counts, **kw)
    b, _ = lb.list_scores_oof(emb, flipped, counts, **kw)
    np.testing.assert_allclose(a[fold == 0], b[fold == 0], rtol=1e-6,
                               atol=1e-6)
    assert not np.allclose(a[fold != 0], b[fold != 0])


def trainer(emb: np.ndarray, onmat: np.ndarray, counts: np.ndarray,
            **kw: Any) -> lb.ListTrainer:
    X, Y, W = lb._tensors(emb, onmat, counts, torch.device("cpu"))
    return lb.ListTrainer(X, Y, W, np.arange(len(emb)), seed=0,
                          batch_size=64, **kw)


@pytest.mark.parametrize("sampling", ["people", "names"])
def test_list_trainer_heldout_loss_falls_with_training(sampling: str) -> None:
    emb, onmat, counts = separable_names()
    tr = trainer(emb, onmat, counts, sampling=sampling)
    idx = np.arange(len(emb))
    before = tr.heldout_bce(idx)
    for _ in range(5):
        tr.epoch()
    assert tr.heldout_bce(idx) < before
    assert tr.predict(idx[:7]).shape == (7, 2)


def test_list_trainer_samples_people_in_proportion_to_counts() -> None:
    emb, onmat, counts = separable_names()
    tr = trainer(emb, onmat, counts)
    assert tr.steps == int(np.ceil(counts.sum() / 64))
    drawn = torch.cat([i for _ in range(10)
                       for i, _ in tr._batches()]).numpy()
    freq = np.bincount(drawn, minlength=len(counts)) / len(drawn)
    assert np.corrcoef(freq, counts / counts.sum())[0, 1] > 0.8


def test_sample_power_tempers_the_sampling_probabilities() -> None:
    emb, onmat, counts = separable_names()
    tr = trainer(emb, onmat, counts, sample_power=0.25)
    assert tr.steps == int(np.ceil(counts.sum() / 64))
    p = np.diff(tr.cdf.numpy(), prepend=0.0)
    q = counts ** 0.25
    np.testing.assert_allclose(p, q / q.sum(), rtol=1e-10)
    with pytest.raises(ValueError):
        trainer(emb, onmat, counts, sampling="names", sample_power=0.5)
    with pytest.raises(ValueError):
        trainer(emb, onmat, counts, sample_power=1.5)

def test_stacked_lists_equal_separate_networks() -> None:
    """The stacked networks are the _make_net() networks of the same seed."""
    torch.manual_seed(7)
    nets = [lb._make_net(5) for _ in range(3)]
    m = lb.StackedLists(5, 3, seed=7).eval()
    x = torch.randn(11, 5)
    with torch.no_grad():
        sep = torch.cat([net.eval()(x) for net in nets], 1)
        np.testing.assert_allclose(m(x).numpy(), sep.numpy(), atol=1e-6)
        uq, inv = torch.unique(torch.tensor([3, 1, 3, 0]), return_inverse=True)
        np.testing.assert_allclose(m(x[uq], inv).numpy(),
                                   m(x[[3, 1, 3, 0]]).numpy(), atol=1e-6)


def test_list_scores_oof_with_fixed_epochs_skips_the_cross_validation(
) -> None:
    emb, onmat, counts = separable_names(n=200)
    _, info = lb.list_scores_oof(emb, onmat, counts, J=3, epochs=2,
                                 batch_size=64, verbose=False)
    assert all(info[k] == dict(selected_epochs=2, inner_mean_bce=[])
               for k in info)


def test_list_scores_oof_is_reproducible_and_seeded() -> None:
    emb, onmat, counts = separable_names(n=200)
    kw: dict[str, Any] = dict(J=3, epochs=1, batch_size=64, verbose=False)
    a, _ = lb.list_scores_oof(emb, onmat, counts, **kw)
    np.testing.assert_array_equal(a, lb.list_scores_oof(emb, onmat, counts,
                                                        **kw)[0])
    assert not np.allclose(a, lb.list_scores_oof(emb, onmat, counts,
                                                 seed=1, **kw)[0])


def test_ema_scores_with_the_averaged_weights() -> None:
    emb, onmat, counts = separable_names()
    tr = trainer(emb, onmat, counts, ema=0.9)
    for _ in range(3):
        tr.epoch()
    idx = np.arange(len(emb))
    averaged = tr.predict(idx)
    tr.finalize()
    np.testing.assert_allclose(tr.predict(idx), averaged, atol=1e-6)
    assert tr.shadow is None


def test_list_trainer_rejects_unknown_options() -> None:
    emb, onmat, counts = separable_names(n=50)
    with pytest.raises(ValueError, match="sampling"):
        trainer(emb, onmat, counts, sampling="voters")
    with pytest.raises(ValueError, match="ema"):
        trainer(emb, onmat, counts, ema=1.5)
    with pytest.raises(ValueError, match="precision"):
        trainer(emb, onmat, counts, precision="fp8").epoch()


def test_list_scores_oof_warns_when_an_epoch_is_a_few_minibatches() -> None:
    emb, onmat, counts = separable_names(n=100)
    with pytest.warns(UserWarning, match="batch_size"):
        lb.list_scores_oof(emb, onmat, counts, J=3, epochs=1, verbose=False)


def test_saved_models_reproduce_the_trained_scores(tmp_path: Any) -> None:
    emb, onmat, counts = separable_names(n=120)
    res = lb.fit_list_model(emb, onmat, counts, ["a", "b"],
                            str(tmp_path / "m.pt"), epochs=2,
                            precision="fp32", verbose=False)
    scores, groups = lb.pretrained_scores(emb, str(tmp_path / "m.pt"))
    X, Y, W = lb._tensors(emb, onmat, counts, lb._device())
    tr = lb.ListTrainer(X, Y, W, np.arange(len(emb)), 42, 64,
                        precision="fp32")
    for _ in range(2):
        tr.epoch()
    tr.finalize()
    assert groups == ["a", "b"] and res["epochs"] == 2
    # the saved weights are half precision
    np.testing.assert_allclose(scores, tr.predict(np.arange(len(emb))),
                               atol=5e-3)


def test_resolve_batch_size_keeps_200_minibatches_per_epoch() -> None:
    assert lb.resolve_batch_size(None, 1e9) == 8192
    assert lb.resolve_batch_size(None, 200 * 1000) == 512
    assert lb.resolve_batch_size(None, 10) == 64
    assert lb.resolve_batch_size(300, 10) == 300


def test_resolve_precision_is_fp32_on_the_cpu() -> None:
    assert lb.resolve_precision("auto", torch.device("cpu")) == "fp32"
    assert lb.resolve_precision("tf32", torch.device("cpu")) == "tf32"
    with pytest.raises(ValueError, match="precision"):
        lb.resolve_precision("fp8", torch.device("cpu"))


def test_resolve_cluster_method_falls_back_without_emeans(
        monkeypatch: pytest.MonkeyPatch) -> None:
    def missing() -> None:
        raise ImportError("no e-means")
    monkeypatch.setattr(lb, "_emeans_class", missing)
    assert lb.resolve_cluster_method("auto") == "minibatch"
    assert lb.resolve_cluster_method("faiss") == "faiss"
    with pytest.raises(ValueError, match="cluster_method"):
        lb.resolve_cluster_method("kmeans++")


def test_add_list_models_appends_without_changing_the_saved_lists(
        tmp_path: Any) -> None:
    emb, onmat, counts = separable_names(n=150)
    path, out = str(tmp_path / "m.pt"), str(tmp_path / "m2.pt")
    lb.save_models(path, dict(surname=lb.fit_list_model(
        emb, onmat[:, :1], counts, ["a"], None, epochs=2,
        verbose=False)["state"]))
    res = lb.add_list_models(path, emb, onmat[:, 1:], counts, ["b"], out=out,
                             field="surname", verbose=False)
    assert res == dict(epochs=2, groups=["a", "b"])
    before, _ = lb.pretrained_scores(emb, path, "surname")
    after, groups = lb.pretrained_scores(emb, out, "surname")
    assert groups == ["a", "b"]
    np.testing.assert_allclose(after[:, :1], before, atol=1e-6)
    alone = lb.fit_list_model(emb, onmat[:, 1:], counts, ["b"], None,
                              epochs=2, verbose=False)["state"]["state"]
    np.testing.assert_array_equal(
        lb.list_model_state(lb.StackedLists(4, 1, 0), ["x"])["state"]["W1"]
        .shape, (1, 4, 256))
    lb.save_models(str(tmp_path / "b.pt"), dict(surname=dict(
        state=alone, groups=["b"])))
    np.testing.assert_allclose(
        after[:, 1:], lb.pretrained_scores(emb, str(tmp_path / "b.pt"),
                                           "surname")[0], atol=1e-6)
    with pytest.raises(ValueError, match="already"):
        lb.add_list_models(out, emb, onmat[:, 1:], counts, ["b"],
                           field="surname", verbose=False)


def test_saved_ridge_model_scores_and_learns_the_lists(tmp_path: Any) -> None:
    emb, onmat, counts = separable_names()
    path = str(tmp_path / "r.pt")
    res = lb.fit_ridge_model(emb, onmat, counts, ["a", "b"], None, J=3,
                             n_features=128, verbose=False)
    assert res["lam"] in lb.RIDGE_LAMBDAS
    lb.save_models(path, dict(first=res["state"]))
    scores, groups = lb.pretrained_scores(emb, path, "first")
    assert groups == ["a", "b"] and scores.shape == onmat.shape
    assert np.all((scores > 0) & (scores < 1))
    for col in range(2):
        on = onmat[:, col] == 1
        assert scores[on, col].mean() > scores[~on, col].mean() + 0.2
    again = lb.fit_ridge_model(emb, onmat, counts, ["a", "b"], None, J=3,
                               n_features=128, lam=res["lam"],
                               verbose=False)["state"]
    np.testing.assert_allclose(again["state"]["beta"],
                               res["state"]["state"]["beta"], rtol=1e-5,
                               atol=1e-6)


def test_add_list_models_extends_a_ridge_model(tmp_path: Any) -> None:
    emb, onmat, counts = separable_names(n=200)
    path, out = str(tmp_path / "r.pt"), str(tmp_path / "r2.pt")
    lb.save_models(path, dict(surname=lb.fit_ridge_model(
        emb, onmat[:, :1], counts, ["a"], None, J=3, n_features=64,
        verbose=False)["state"]))
    res = lb.add_list_models(path, emb, onmat[:, 1:], counts, "b", out=out,
                             field="surname", verbose=False)
    assert res == dict(epochs=None, groups=["a", "b"])
    before, _ = lb.pretrained_scores(emb, path, "surname")
    after, groups = lb.pretrained_scores(emb, out, "surname")
    assert groups == ["a", "b"]
    np.testing.assert_allclose(after[:, :1], before, atol=1e-6)
    # the added list equals a model of both lists fit at the same penalty
    lam = torch.load(path, weights_only=False)["fields"]["surname"]["lam"]
    both = lb.fit_ridge_model(emb, onmat, counts, ["a", "b"], None, J=3,
                              n_features=64, lam=lam, verbose=False)
    lb.save_models(str(tmp_path / "both.pt"), dict(surname=both["state"]))
    np.testing.assert_allclose(
        after, lb.pretrained_scores(emb, str(tmp_path / "both.pt"),
                                    "surname")[0], atol=1e-4)
    with pytest.raises(ValueError, match="already"):
        lb.add_list_models(out, emb, onmat[:, 1:], counts, ["b"],
                           field="surname", verbose=False)


# ---------------------------------------------------------------------------
# Clusters, the number of clusters and the posterior
# ---------------------------------------------------------------------------
def test_logodds_clips_at_zero_and_one() -> None:
    z = lb.logodds([0.0, 0.5, 1.0])
    assert np.all(np.isfinite(z))
    assert z[1] == 0
    np.testing.assert_allclose(z[0], -z[2])


def test_kmeans_occupied_leaves_every_cluster_with_a_fitting_observation(
) -> None:
    rng = np.random.default_rng(3)
    Z = np.round(rng.normal(size=(3000, 3)), 1)
    rows = np.sort(rng.choice(3000, 2000, replace=False))
    labels, K_used = lb.kmeans_occupied(Z, rows, 300, 0)
    assert set(labels[rows]) == set(range(K_used))
    assert labels.max() < K_used <= 300
    # identical score vectors share a cluster
    _, inv = np.unique(Z, axis=0, return_inverse=True)
    inv = np.asarray(inv).ravel()
    first = {}
    for i, u in enumerate(inv):
        assert first.setdefault(u, labels[i]) == labels[i]


def test_geo_setup_averages_the_prior_within_geography() -> None:
    geo = np.array([0, 0, 2, 2, 2])
    prior = np.array([[1, 0], [0, 1], [1, 0], [1, 0], [0, 1]], float)
    geo_a, prior_a, n_geo, w, M = lb._geo_setup(geo, prior)
    assert n_geo == 3
    np.testing.assert_array_equal(w, [2, 0, 3])
    np.testing.assert_allclose(M, [[0.5, 0.5], [0, 0], [2 / 3, 1 / 3]])


def test_wls_pi_recovers_noiseless_cluster_rates() -> None:
    rng = np.random.default_rng(0)
    G, R, K = 60, 3, 7
    M = rng.dirichlet(np.ones(R), G)
    w = rng.integers(50, 500, G).astype(float)
    Pi = rng.dirichlet(np.ones(K), R)
    C = sparse.csr_matrix(w[:, None] * (M @ Pi))
    np.testing.assert_allclose(lb.wls_pi(C, M, w, np.ones(G)), Pi, atol=1e-6)
    # geographies excluded from the fit do not affect the estimates
    take = (np.arange(G) % 3 != 0).astype(float)
    C_bad = C.toarray()
    C_bad[take == 0] = rng.random((int((take == 0).sum()), K)) * 100
    np.testing.assert_allclose(
        lb.wls_pi(sparse.csr_matrix(C_bad), M, w, take), Pi, atol=1e-6)


def test_geo_folds_balances_people() -> None:
    geo = np.repeat(np.arange(30), np.arange(1, 31))
    fold = lb.geo_folds(geo, 4)
    load = np.bincount(fold, weights=np.bincount(geo), minlength=4)
    assert set(fold) == set(range(4))
    assert load.max() - load.min() <= 30


def test_fold_term_is_finite(sim_small: dict[str, Any]) -> None:
    Z = lb.logodds(sim_small["fields"][0])
    geo, _, n_geo, w, M = lb._geo_setup(sim_small["geo"], sim_small["prior"])
    fold = lb.geo_folds(geo, 3)
    q, K_used = lb.fold_term(Z, geo, M, w, n_geo, 10, 0, fold)
    assert np.isfinite(q)
    assert K_used <= 10


def test_select_k_returns_a_value_on_its_curve(
        sim_small: dict[str, Any]) -> None:
    K, curve = lb.select_K(sim_small["fields"][0], sim_small["geo"],
                           sim_small["prior"], grid=[3, 5, 10], J=3,
                           extend=False, verbose=False)
    ks = [k for k, _ in curve]
    assert ks == sorted(ks) == [3, 5, 10]
    assert K == max(curve, key=lambda kq: kq[1])[0]
    assert all(np.isfinite(q) for _, q in curve)


def test_select_k_extends_the_grid_while_its_top_is_best(
        sim_small: dict[str, Any]) -> None:
    _, curve = lb.select_K(sim_small["fields"][0], sim_small["geo"],
                           sim_small["prior"], grid=[3], J=3, verbose=False)
    ks = [k for k, _ in curve]
    assert ks[0] == 3 and len(ks) > 1


def test_select_k_needs_j_geographies() -> None:
    geo = np.repeat(np.arange(2), 50)
    with pytest.raises(ValueError, match="geographic units"):
        lb.select_K(np.random.default_rng(0).random((100, 3)), geo,
                    np.full((100, 2), 0.5), J=5, verbose=False,
                    method="crossfit")


def test_split_units_is_the_papers_split() -> None:
    # each unit is in the validation set with probability 0.2, seed 0
    expected = (np.random.default_rng(0).random(500) < 0.2).astype(int)
    np.testing.assert_array_equal(lb.split_units(500, 0.2, 0), expected)
    assert 0.15 < expected.mean() < 0.25


def test_select_k_split_is_the_mean_over_the_validation_units(
        sim_small: dict[str, Any]) -> None:
    F = sim_small["fields"][0]
    Z = lb.logodds(F)
    geo, _, n_geo, w, M = lb._geo_setup(sim_small["geo"], sim_small["prior"])
    fold = lb.split_units(n_geo, 0.2, 0)
    total, _ = lb.fold_term(Z, geo, M, w, n_geo, 5, 1, fold, 0)
    _, curve = lb.select_K(F, sim_small["geo"], sim_small["prior"], grid=[5],
                           extend=False, verbose=False)
    assert curve[0][1] == pytest.approx(total / (fold[geo] == 1).sum())
    _, cross = lb.select_K(F, sim_small["geo"], sim_small["prior"], grid=[5],
                           J=3, extend=False, verbose=False,
                           method="crossfit")
    assert np.isfinite(cross[0][1]) and cross[0][1] != curve[0][1]


def test_select_k_split_needs_both_sets() -> None:
    geo = np.zeros(100, int)
    with pytest.raises(ValueError, match="validation"):
        lb.select_K(np.random.default_rng(0).random((100, 3)), geo,
                    np.full((100, 2), 0.5), verbose=False)
    with pytest.raises(ValueError, match="method"):
        lb.select_K(np.random.default_rng(0).random((100, 3)), geo,
                    np.full((100, 2), 0.5), verbose=False, method="other")


def test_fit_posterior_sharpens_the_prior(sim: dict[str, Any]) -> None:
    post, bins, K_used, Pi = lb.fit_posterior(sim["fields"][0], sim["geo"],
                                              sim["prior"], 30)
    np.testing.assert_allclose(post.sum(1), 1)
    np.testing.assert_allclose(Pi.sum(1), 1)
    assert Pi.shape == (3, K_used) and bins.max() < K_used
    own = np.arange(len(post)), sim["grp"]
    assert post[own].mean() > sim["prior"][own].mean() + 0.1


def test_shrink_pi_bounds_cells_below_and_keeps_rows_normalized() -> None:
    Pi = np.array([[0.5, 0.5, 0.0], [1e-9, 0.3, 0.7 - 1e-9]])
    p_b = np.array([0.2, 0.3, 0.5])
    out = lb.shrink_pi(Pi, p_b, 0.1)
    np.testing.assert_allclose(out.sum(1), 1)
    assert (out >= 0.1 * p_b[None, :] - 1e-12).all()
    np.testing.assert_array_equal(lb.shrink_pi(Pi, p_b, 0.0), Pi)


def test_select_shrink_returns_a_value_on_its_curve(
        sim_small: dict[str, Any]) -> None:
    for method in ["split", "crossfit"]:
        lam, curve = lb.select_shrink(
            sim_small["fields"][0], sim_small["geo"], sim_small["prior"], 10,
            grid=[0, 0.1, 0.3], J=3, verbose=False, method=method)
        assert [v for v, _ in curve] == [0, 0.1, 0.3]
        assert lam == max(curve, key=lambda vq: vq[1])[0]
        assert all(np.isfinite(q) for _, q in curve)


def test_select_shrink_at_zero_is_q_of_k(sim_small: dict[str, Any]) -> None:
    F = sim_small["fields"][0]
    _, qk = lb.select_K(F, sim_small["geo"], sim_small["prior"], grid=[10],
                        extend=False, verbose=False)
    _, qs = lb.select_shrink(F, sim_small["geo"], sim_small["prior"], 10,
                             grid=[0], verbose=False)
    assert qs[0][1] == pytest.approx(qk[0][1])


def test_lbisg_field_scores_shrink_options(sim_small: dict[str, Any]) -> None:
    F, geo, prior = (sim_small["fields"][0], sim_small["geo"],
                     sim_small["prior"])
    r0 = lb.lbisg_field_scores(F, geo, prior, K=10, verbose=False)
    assert r0["shrink"] == 0 and r0["Q_shrink"] is None
    ra = lb.lbisg_field_scores(F, geo, prior, K=10, shrink="auto",
                               shrink_grid=[0, 0.1], verbose=False)
    assert ra["shrink"] in (0, 0.1) and len(ra["Q_shrink"]) == 2
    np.testing.assert_allclose(ra["posterior"].sum(1), 1)
    r1 = lb.lbisg_field_scores(F, geo, prior, K=10, shrink=0.2,
                               verbose=False)
    assert r1["posterior"].min() > r0["posterior"].min()
    with pytest.raises(ValueError, match="shrink"):
        lb.lbisg_field_scores(F, geo, prior, K=10, shrink="x", verbose=False)
    with pytest.raises(ValueError, match="shrink"):
        lb.lbisg_field_scores(F, geo, prior, K=10, shrink=1.0, verbose=False)


def test_lbisg_field_runs_end_to_end(sim_small: dict[str, Any]) -> None:
    rng = np.random.default_rng(0)
    n_names = 150
    name_grp = rng.integers(0, 3, n_names)
    emb = (np.eye(3)[name_grp] + rng.normal(0, 0.3, (n_names, 3)))
    onmat = (np.eye(3)[name_grp] * (rng.random((n_names, 3)) < 0.7))
    grp = sim_small["grp"]
    idx = np.array([rng.choice(np.flatnonzero(name_grp == g)) for g in grp])
    res = lb.lbisg_field(emb, idx, onmat, sim_small["geo"],
                         sim_small["prior"], grid=[3, 6], n_folds=3,
                         geo_folds_J=3, max_epochs=3, patience=2,
                         batch_size=64, verbose=False)
    assert res["posterior"].shape == sim_small["prior"].shape
    ks = [k for k, _ in res["Q"]]
    assert ks[:2] == [3, 6] and res["K"] in ks
    assert res["K_used"] <= res["K"]
    assert res["scores"].shape == (len(idx), 3) and len(res["epochs"]) == 3
    fixed = lb.lbisg_field(emb, idx, onmat, sim_small["geo"],
                           sim_small["prior"], K=4, n_folds=3,
                           max_epochs=2, batch_size=64, verbose=False)
    assert fixed["K"] == 4 and fixed["Q"] is None
    ridge = lb.lbisg_field(emb, idx, onmat, sim_small["geo"],
                           sim_small["prior"], K=4, n_folds=3,
                           list_method="ridge", ridge_features=32,
                           verbose=False)
    assert ridge["posterior"].shape == sim_small["prior"].shape
    assert np.isfinite(ridge["posterior"]).all()
    kept = lb.lbisg_field(emb, idx, onmat, sim_small["geo"],
                          sim_small["prior"], K=4, n_folds=3,
                          list_method="ridge", ridge_features=32,
                          keep_model=True, groups=["a", "b", "c"],
                          verbose=False)
    assert kept["model_state"]["kind"] == "ridge"
    assert kept["model_state"]["groups"] == ["a", "b", "c"]


def test_combine_fields_divides_out_the_repeated_prior() -> None:
    rng = np.random.default_rng(0)
    prior = rng.dirichlet(np.ones(4), 10)
    prior[0, 1] = 0
    p1, p2 = rng.dirichlet(np.ones(4), (2, 10))
    out = lb.combine_fields([p1, p2], prior)
    expected = p1 * p2 / np.where(prior > 0, prior, 1)
    expected[prior == 0] = 0
    np.testing.assert_allclose(out, expected / expected.sum(1, keepdims=True))
    # one field: the posterior itself, zero where the prior is zero
    one = np.where(prior > 0, p1, 0)
    np.testing.assert_allclose(lb.combine_fields([p1], prior),
                               one / one.sum(1, keepdims=True))


# ---------------------------------------------------------------------------
# Estimating the geographic prior from the lists
# ---------------------------------------------------------------------------
SHARES = np.array([[0.5, 0.3, 0.2], [0.1, 0.6, 0.3], [0.2, 0.2, 0.6],
                   [0.4, 0.4, 0.2], [0.7, 0.1, 0.2]])
COVERAGE = np.array([0.5, 0.8, 0.3])


def test_recover_block_with_exclusive_lists() -> None:
    rho = SHARES * COVERAGE
    theta, coverage = lb._recover_block(rho, np.ones(5), np.ones(5))
    np.testing.assert_allclose(theta, SHARES, atol=1e-8)
    np.testing.assert_allclose(coverage, COVERAGE, atol=1e-8)


def test_recover_block_with_a_cross_group_list_rate() -> None:
    lam = 0.05
    Pi = np.diag(COVERAGE - lam) + lam
    theta, coverage = lb._recover_block(SHARES @ Pi, np.ones(5), np.ones(5),
                                        lam=lam)
    np.testing.assert_allclose(theta, SHARES, atol=1e-8)
    np.testing.assert_allclose(coverage, COVERAGE, atol=1e-8)


def test_recover_prevalence_from_people() -> None:
    geo, _, onmat = people_from_shares(SHARES, np.diag(COVERAGE))
    theta, coverage = lb.recover_prevalence(onmat, geo)
    np.testing.assert_allclose(theta, SHARES, atol=1e-8)
    np.testing.assert_allclose(coverage, COVERAGE, atol=1e-8)


def test_recover_prevalence_within_coarse_groups() -> None:
    geo, _, onmat = people_from_shares(SHARES, np.diag(COVERAGE))
    coarse = np.column_stack([SHARES[:, :2].sum(1), SHARES[:, 2]])
    theta, coverage = lb.recover_prevalence(onmat, geo, coarse_prior=coarse,
                                            coarse_of=[0, 0, 1])
    np.testing.assert_allclose(theta, SHARES, atol=1e-8)
    np.testing.assert_allclose(coverage[:2], COVERAGE[:2], atol=1e-8)
    assert np.isnan(coverage[2])
    with pytest.raises(ValueError, match="coarse_of"):
        lb.recover_prevalence(onmat, geo, coarse_prior=coarse)


# Four listed groups in two coarse groups and a fifth coarse group with no
# list, over six geographies
SHARES5 = np.array([[0.3, 0.1, 0.2, 0.1, 0.3], [0.1, 0.3, 0.1, 0.2, 0.3],
                    [0.2, 0.2, 0.3, 0.1, 0.2], [0.1, 0.1, 0.2, 0.4, 0.2],
                    [0.4, 0.1, 0.1, 0.1, 0.3], [0.2, 0.3, 0.2, 0.2, 0.1]])
COVERAGE4 = np.array([0.5, 0.6, 0.4, 0.7])
COARSE_OF = np.array([0, 0, 1, 1])


def rates_with(lam: float, gamma: float) -> np.ndarray:
    """P(L_l = 1 | R = r) with the coverage of each list, lam within a coarse
    group and gamma across coarse groups. The fifth group, which has no list,
    has rate gamma on each list."""
    rates = np.full((5, 4), gamma)
    for r in range(4):
        for l in range(4):
            if COARSE_OF[r] == COARSE_OF[l]:
                rates[r, l] = COVERAGE4[r] if r == l else lam
    return rates


@pytest.mark.parametrize("lam,gamma", [(0.05, 0.0), (0.05, 0.02),
                                       (0.05, 0.05)])
def test_recover_prevalence_with_lambda_and_gamma(lam: float,
                                                  gamma: float) -> None:
    geo, _, onmat = people_from_shares(SHARES5, rates_with(lam, gamma),
                                       per_geo=10000)
    coarse = np.column_stack([SHARES5[:, :2].sum(1), SHARES5[:, 2:4].sum(1),
                              SHARES5[:, 4]])
    theta, coverage = lb.recover_prevalence(onmat, geo, coarse_prior=coarse,
                                            coarse_of=COARSE_OF, lam=lam,
                                            gamma=gamma)
    np.testing.assert_allclose(theta, SHARES5[:, :4], atol=1e-8)
    np.testing.assert_allclose(coverage, COVERAGE4, atol=1e-8)


def test_recover_joint_with_every_coarse_group_listed() -> None:
    # gamma = lam: each cross-group rate is lam
    lam = 0.04
    shares = SHARES5[:, :4] / SHARES5[:, :4].sum(1, keepdims=True)
    Pi = np.diag(COVERAGE4 - lam) + lam
    coarse = np.column_stack([shares[:, :2].sum(1), shares[:, 2:].sum(1)])
    theta, coverage = lb._recover_joint(shares @ Pi, coarse, COARSE_OF,
                                        np.ones(6), lam, lam)
    np.testing.assert_allclose(theta, shares, atol=1e-8)
    np.testing.assert_allclose(coverage, COVERAGE4, atol=1e-8)


def test_recover_prevalence_checks_lambda_and_gamma() -> None:
    geo, _, onmat = people_from_shares(SHARES, np.diag(COVERAGE))
    coarse = np.column_stack([SHARES[:, :2].sum(1), SHARES[:, 2]])
    with pytest.raises(ValueError, match="gamma must be between"):
        lb.recover_prevalence(onmat, geo, coarse_prior=coarse,
                              coarse_of=[0, 0, 1], lam=0.01, gamma=0.02)
    with pytest.raises(ValueError, match="requires a coarse prior"):
        lb.recover_prevalence(onmat, geo, lam=0.02, gamma=0.01)
    with pytest.raises(ValueError, match="lambda"):
        lb.recover_prevalence(onmat, geo, lam=1.0)


def test_coverage_outside_its_range_warns() -> None:
    with pytest.warns(UserWarning, match="lists \\[1\\]"):
        lb._check_coverage(np.array([0.5, 0.04]), np.ones(2), 0.05)


# ---------------------------------------------------------------------------
# List quality
# ---------------------------------------------------------------------------
def test_list_quality_recovers_list_rates_without_labels() -> None:
    rates = np.array([[0.6, 0.1], [0.2, 0.7], [0.1, 0.0]])
    geo, grp, onmat = people_from_shares(SHARES, rates)
    prior = SHARES[geo]
    res = lb.list_quality(onmat, geo, prior)
    np.testing.assert_allclose(res["Pi"], rates, atol=1e-8)
    np.testing.assert_allclose(res["coverage"], [0.6, 0.7], atol=1e-8)
    q = np.bincount(grp, minlength=3) / len(grp)
    np.testing.assert_allclose(res["q"], q)
    for col in range(2):
        on = onmat[:, col] == 1
        np.testing.assert_allclose(res["precision"][col],
                                   (grp[on] == col).mean(), atol=1e-8)
    np.testing.assert_allclose(res["D"], np.mean([0.6 - 0.1, 0.7 - 0.2]))


def test_list_quality_binary_dominance() -> None:
    shares = SHARES[:, :2] / SHARES[:, :2].sum(1, keepdims=True)
    shares = np.round(shares, 1)
    shares[:, 1] = 1 - shares[:, 0]
    rates = np.array([[0.6], [0.1]])
    geo, _, onmat = people_from_shares(shares, rates)
    res = lb.list_quality(onmat, geo, shares[geo])
    np.testing.assert_allclose(res["D"], 0.5, atol=1e-8)


def test_kmeans_occupied_rejects_an_unknown_cluster_method() -> None:
    Z = np.random.default_rng(0).normal(size=(50, 2))
    with pytest.raises(ValueError):
        lb.kmeans_occupied(Z, np.arange(50), 5, 0, "lloyd")


@pytest.mark.parametrize("method", ["faiss", "emeans"])
def test_kmeans_occupied_alternative_methods(method: str) -> None:
    if method == "faiss":
        pytest.importorskip("faiss")
    else:
        try:
            lb._emeans_class()
        except ImportError:
            pytest.skip("faiss contrib/e_means not available")
    rng = np.random.default_rng(3)
    Z = np.round(rng.normal(size=(3000, 3)), 1)
    rows = np.sort(rng.choice(3000, 2000, replace=False))
    labels, K_used = lb.kmeans_occupied(Z, rows, 50, 0, method)
    assert set(labels[rows]) == set(range(K_used))
    assert labels.max() < K_used <= 50
