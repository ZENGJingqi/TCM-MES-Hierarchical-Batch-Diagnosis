"""Same-input linear and tree comparators for direct and residual prediction."""
from sklearn.ensemble import ExtraTreesRegressor, HistGradientBoostingRegressor, RandomForestRegressor
from sklearn.linear_model import Ridge
from sklearn.preprocessing import StandardScaler

from analysis.tabular_models.paired import ridge


def fit_comparators(train, test, cols, y, offset, direct, seeds):
    if direct:
        cols = cols + ["history"]
        scaler = StandardScaler().fit(train[cols])
        x, xt = scaler.transform(train[cols]), scaler.transform(test[cols])
        yield "ridge_direct", 0, Ridge(alpha=.1*len(train)).fit(x, y).predict(xt)
    else:
        x, xt = train[cols], test[cols]
        yield "ridge_sources", 0, ridge(train, test, cols)[0]
        hist = HistGradientBoostingRegressor(max_iter=80, max_leaf_nodes=7, min_samples_leaf=12,
                                             learning_rate=.05, early_stopping=False, random_state=7)
        yield "hist_gradient_boosting", 0, offset + hist.fit(x, y).predict(xt)
    for seed in seeds:
        estimators = [ExtraTreesRegressor] if direct else [ExtraTreesRegressor, RandomForestRegressor]
        for cls in estimators:
            trees = cls(n_estimators=160, min_samples_leaf=6, max_features=1.0, n_jobs=1, random_state=seed)
            yield cls.__name__, seed, offset + trees.fit(x, y).predict(xt)
