from .variables import HiLo, _clean_global


def get_categorical_combinations(
    variable, uniqs, newdata, comparison, lab, combo="reference"
):
    def clean(k):
        return _clean_global(k, newdata.shape[0])

    if not isinstance(combo, str):
        raise TypeError("The 'variables' value must be a string.")

    if len(uniqs) > 25:
        raise ValueError("There are too many unique categories to compute comparisons.")

    n = len(uniqs)
    if combo == "reference":
        pairs = [(u, uniqs[0]) for u in uniqs if u != uniqs[0]]
    elif combo == "revreference":
        pairs = [(u, uniqs[-1]) for u in uniqs if u != uniqs[-1]]
    elif combo == "sequential":
        pairs = [(uniqs[i + 1], uniqs[i]) for i in range(n - 1)]
    elif combo == "revsequential":
        pairs = [(uniqs[i - 1], uniqs[i]) for i in range(n - 1, 0, -1)]
    elif combo == "pairwise":
        pairs = [(uniqs[j], uniqs[i]) for i in range(n) for j in range(i + 1, n)]
    elif combo == "all":
        pairs = [(uniqs[j], uniqs[i]) for i in range(n) for j in range(n) if i != j]
    elif combo == "revpairwise":
        pairs = [(uniqs[i], uniqs[j]) for i in range(n) for j in range(i + 1, n)]
    else:
        raise ValueError(
            "The supported comparisons are: 'reference', 'revreference', 'sequential', "
            "'revsequential', 'pairwise', 'revpairwise', and 'all'."
        )

    labels = _contrast_labels_unique(lab, pairs)
    return [
        HiLo(
            variable=variable,
            hi=clean([hi]),
            lo=clean([lo]),
            lab=label,
            comparison=comparison,
            pad=uniqs,
        )
        for (hi, lo), label in zip(pairs, labels)
    ]


def _contrast_labels_unique(lab, pairs):
    """Contrast labels that identify their pair, as R's contrast_labels_unique().

    Issue #1803: level names can make two different pairs share a label (e.g.
    levels "a - b" and "c" vs. "a" and "b - c"), and estimates with the same
    label were averaged together. Wrap the levels in parentheses on collision,
    then make the labels unique as a last resort.
    """
    labels = [lab.format(hi=hi, lo=lo) for hi, lo in pairs]
    if "{hi}" not in lab and "{lo}" not in lab:
        return labels
    if len(set(labels)) < len(labels):
        labels = [lab.format(hi=f"({hi})", lo=f"({lo})") for hi, lo in pairs]
    if len(set(labels)) < len(labels):
        labels = _make_unique(labels)
    return labels


def _make_unique(labels):
    """R's make.unique(): append .1, .2, ... to repeated labels."""
    seen = set(labels)
    counts = {}
    out = []
    used = set()
    for x in labels:
        if x not in used:
            used.add(x)
            out.append(x)
            continue
        k = counts.get(x, 0)
        while True:
            k += 1
            candidate = f"{x}.{k}"
            if candidate not in seen and candidate not in used:
                break
        counts[x] = k
        used.add(candidate)
        out.append(candidate)
    return out


def _get_cross_factorial_combinations(
    variables, model, newdata, comparison, eps, by, wts, modeldata
):
    """Create HiLo objects for cross comparisons with factorial grid combinations."""
    from itertools import product

    from .comparison import sanitize_comparison

    def clean(k):
        return _clean_global(k, newdata.shape[0])

    # Get unique levels for each variable
    var_levels = {}
    var_names = []
    var_combos = {}  # Store the comparison type for each variable

    for var_name, var_value in variables.items():
        if var_name not in newdata.columns:
            continue

        var_names.append(var_name)
        var_combos[var_name] = var_value

        # Get unique levels from modeldata
        uniqs = modeldata[var_name].unique().sort()
        var_levels[var_name] = uniqs.to_list()

    # Create factorial grid
    level_lists = [var_levels[vn] for vn in var_names]
    grid_combinations = list(product(*level_lists))

    comparison_obj, _lab = sanitize_comparison(comparison, by, wts)

    out = []

    # For factorial grids, use pairwise logic (C(n,2) unique unordered pairs)
    # This applies to both "pairwise" and "all" to keep comparisons manageable
    for i in range(len(grid_combinations)):
        for j in range(i + 1, len(grid_combinations)):
            hi_vals = grid_combinations[j]
            lo_vals = grid_combinations[i]

            # Create label showing which variables differ
            lab_parts = [
                f"{var_names[k]}{hi_vals[k]} - {var_names[k]}{lo_vals[k]}"
                for k in range(len(var_names))
            ]
            combined_lab = " ".join(lab_parts)

            # Create HiLo with all variables set
            # Store var_names as a tuple in the variable field to signal this is a grid comparison
            hl = HiLo(
                variable=tuple(
                    var_names
                ),  # Tuple of variable names signals factorial grid
                hi=clean(list(hi_vals)),
                lo=clean(list(lo_vals)),
                lab=combined_lab,
                comparison=comparison_obj,
                pad=None,
            )
            out.append(hl)

    return out
