from __future__ import annotations

import warnings
from collections.abc import Iterable, Iterator
from dataclasses import dataclass, replace
from typing import Any

import polars as pl


def _default_mapping(
    data: pl.DataFrame,
    datagrid_explicit: Iterable[str],
) -> dict[str, str]:
    datagrid_explicit = list(datagrid_explicit)
    datagrid_map = dict(zip(datagrid_explicit, datagrid_explicit))
    contrast_columns = {
        col: f"C: {col.split('_', 1)[1]}"
        for col in data.columns
        if col.startswith("contrast_")
    }
    mapping: dict[str, str] = {
        "hypothesis": "Hypothesis",
        "term": "Term",
        "group": "Group",
        **datagrid_map,
        **contrast_columns,
        "contrast": "Contrast",
        "estimate": "Estimate",
        "std_error": "Std.Error",
        "statistic": "z",
        "p_value": "P(>|z|)",
        "s_value": "S",
        "p_value_noninf": "p (NonInf)",
        "p_value_nonsup": "p (NonSup)",
        "p_value_equiv": "p (Equiv)",
        "pred_low": "Pred low",
        "pred_high": "Pred high",
    }
    return mapping


_ROWS_MODIFIED = (
    "This object was subset, reordered, or modified after estimation, so its Jacobian "
    "and covariance matrix no longer match its rows. To test hypotheses on a subset of "
    "estimates, use the `hypothesis`, `by`, `newdata`, or `variables` arguments in the "
    "original call instead of modifying the result."
)

_CHECKED_COLUMNS = ("estimate", "std_error", "conf_low", "conf_high")


def _same_estimates(new: pl.DataFrame, old: pl.DataFrame) -> bool:
    """Do two tables hold the same estimates and intervals, row by row?"""
    return (
        new.height == old.height
        and "estimate" in new.columns
        and all(
            new[x].equals(old[x], null_equal=True)
            for x in _CHECKED_COLUMNS
            if x in old.columns and x in new.columns
        )
    )


_COLUMNWISE_METHODS = frozenset({"with_columns", "drop", "rename", "cast", "clone"})


@dataclass
class _Metadata:
    by: Any | None
    conf_level: float
    inference: Any | None
    datagrid_explicit: Iterable[str]
    print_head: str
    mapping: dict[str, str]
    # Name under which an input column called `rowid` is displayed.
    rowid_name: str | None = None


class MarginaleffectsResult:
    """
    Wrapper around a Polars DataFrame that preserves metadata for
    marginaleffects outputs while leaving the underlying data untouched.
    """

    def __init__(
        self,
        data: pl.DataFrame,
        *,
        by: Any | None = None,
        conf_level: float = 0.95,
        inference: Any | None = None,
        newdata: Any | None = None,
        mapping: dict[str, str] | None = None,
        print_head: str = "",
        rowid_name: str | None = None,
    ) -> None:
        if not isinstance(data, pl.DataFrame):
            raise TypeError("MarginaleffectsResult requires a Polars DataFrame.")

        datagrid_explicit = getattr(newdata, "datagrid_explicit", []) or []
        base_mapping = _default_mapping(data, datagrid_explicit)
        if mapping is None:
            final_mapping = base_mapping
        else:
            final_mapping = mapping.copy()
            for key, value in base_mapping.items():
                final_mapping.setdefault(key, value)

        self._data = data
        # In-place methods can change `_data`. A clone shares its memory, and
        # keeps the rows which the covariance describes.
        self._estimated = data.clone()
        self._meta = _Metadata(
            by=by,
            conf_level=conf_level,
            inference=inference,
            datagrid_explicit=list(datagrid_explicit),
            print_head=print_head,
            mapping=final_mapping,
            rowid_name=rowid_name,
        )

    # --------------------------------------------------------------------- #
    # Public attributes
    # --------------------------------------------------------------------- #
    @property
    def data(self) -> pl.DataFrame:
        """Return the underlying Polars DataFrame without modification."""
        return self._data

    @property
    def by(self) -> Any | None:
        return self._meta.by

    @property
    def conf_level(self) -> float:
        return self._meta.conf_level

    @property
    def jacobian(self) -> Any | None:
        """Derivatives of the displayed estimates in the model coefficients.

        One row per estimate, on the scale of the estimates after `transform`.
        `None` without standard errors, when the rows were changed since the
        estimation, or when the transformation has no elementwise derivative.
        """
        inference = self._current_inference()
        return None if inference is None else inference.get_jacobian()

    @property
    def jacobian_method(self) -> str | None:
        """Method used to differentiate the coefficient-to-estimand map."""
        inference = self._meta.inference
        return None if inference is None else inference.method

    def vcov(self) -> Any:
        """Covariance matrix of the displayed estimates.

        Raises an error when the rows were subset or reordered after estimation,
        because the matrix would no longer match them.
        """
        inference = self._current_inference()
        if inference is None:
            raise ValueError("This object holds no covariance matrix.")
        return inference.get_vcov()

    @property
    def datagrid_explicit(self) -> Iterable[str]:
        return self._meta.datagrid_explicit

    # --------------------------------------------------------------------- #
    # Formatting / summary
    # --------------------------------------------------------------------- #
    def summary(self) -> str:
        mapping = self._meta.mapping.copy()
        mapping.setdefault("conf_low", "conf_low")
        mapping.setdefault("conf_high", "conf_high")

        if self.conf_level is not None:
            conf_low = f"{(1 - self.conf_level) / 2 * 100:.1f}%"
            conf_high = f"{(1 - (1 - self.conf_level) / 2) * 100:.1f}%"
        else:
            conf_low, conf_high = "[", "]"
        mapping["conf_low"] = conf_low
        mapping["conf_high"] = conf_high

        columns = list(mapping.keys())
        if isinstance(self.by, list):
            columns = list(self.by) + columns
        elif isinstance(self.by, str):
            columns = [self.by] + columns
        elif self.by is False:
            columns = list(mapping.keys())

        columns = list(self.datagrid_explicit) + columns
        columns = [col for col in columns if col in self._data.columns]
        columns = list(dict.fromkeys(columns))  # preserve order, drop dupes

        tmp = self._data.select(columns).rename(
            {k: mapping[k] for k in columns if k in mapping}
        )

        numeric_cols = [col for col in tmp.columns if tmp.schema[col].is_numeric()]
        if numeric_cols:
            tmp = tmp.with_columns(
                [
                    pl.col(col).map_elements(
                        lambda v: f"{v:.3g}" if v is not None else v,
                        return_dtype=pl.Utf8,
                    )
                    for col in numeric_cols
                ]
            )

        term_str = None
        contrast_str = None
        if "Term" in tmp.columns and tmp["Term"].n_unique() == 1:
            term_str = tmp["Term"].unique()[0]
            tmp = tmp.drop("Term")
        if "Contrast" in tmp.columns and tmp["Contrast"].n_unique() == 1:
            contrast_str = tmp["Contrast"].unique()[0]
            tmp = tmp.drop("Contrast")

        out_lines = self._meta.print_head + tmp.__str__()
        if term_str is not None:
            out_lines += f"\nTerm: {term_str}"
        if contrast_str is not None:
            out_lines += f"\nContrast: {contrast_str}"
        return out_lines

    # --------------------------------------------------------------------- #
    # Dunder forwarding
    # --------------------------------------------------------------------- #
    def __str__(self) -> str:  # pragma: no cover - simple forwarder
        return self.summary()

    def __repr__(self) -> str:  # pragma: no cover
        return self.summary()

    def __len__(self) -> int:
        return len(self._data)

    def __iter__(self) -> Iterator[Any]:
        return iter(self._data)

    def __getitem__(self, key: Any) -> Any:
        return self._data[key]

    def head(self, *args: Any, **kwargs: Any) -> pl.DataFrame:
        return self._data.head(*args, **kwargs)

    def __getattr__(self, item: str) -> Any:
        attr = getattr(self._data, item)

        if callable(attr):

            def wrapper(*args: Any, **kwargs: Any) -> Any:
                result = attr(*args, **kwargs)
                if isinstance(result, pl.DataFrame):
                    clone = MarginaleffectsResult(
                        result,
                        by=self.by,
                        conf_level=self.conf_level,
                        inference=self._derived_inference(item, result),
                        mapping=self._meta.mapping.copy(),
                        print_head=self._meta.print_head,
                        rowid_name=self._meta.rowid_name,
                    )
                    clone._meta.datagrid_explicit = list(self.datagrid_explicit)
                    return clone
                return result

            return wrapper

        return attr

    def _current_inference(self) -> Any:
        """The covariance, unless the estimates were modified in place."""
        inference = self._meta.inference
        if inference is None or inference.unavailable is not None:
            return inference
        if _same_estimates(self._data, self._estimated):
            return inference
        return replace(inference, unavailable=_ROWS_MODIFIED)

    def _derived_inference(self, method: str, result: pl.DataFrame) -> Any:
        """Keep the covariance only when its rows still match ``result``.

        Comparing estimates is not enough to detect a new order, because
        estimates can be tied. Only methods which work column by column may
        change the table, and then only its labels.
        """
        inference = self._current_inference()
        if inference is None or inference.unavailable is not None:
            return inference
        if method in _COLUMNWISE_METHODS:
            same = _same_estimates(result, self._data)
        else:
            same = result.equals(self._data)
        if same:
            return inference
        return replace(inference, unavailable=_ROWS_MODIFIED)

    # Helpful explicit method for conversions
    def to_polars(self) -> pl.DataFrame:
        return self._data


# Backwards compatibility alias
class MarginaleffectsDataFrame(MarginaleffectsResult):
    def __init__(self, *args, **kwargs):
        warnings.warn(
            "MarginaleffectsDataFrame is deprecated; use MarginaleffectsResult instead.",
            DeprecationWarning,
            stacklevel=2,
        )
        super().__init__(*args, **kwargs)
