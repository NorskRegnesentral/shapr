from sklearn.ensemble import RandomForestRegressor

from pyshapr import explain
from pyshapr.datasets import load_california_housing

dfx_train, dfx_explain, dfy_train, dfy_explain = load_california_housing()

## Fit model
model = RandomForestRegressor(random_state=0)
model.fit(dfx_train, dfy_train.values.flatten())

## Shapr
explanation = explain(
    model=model,
    x_train=dfx_train,
    x_explain=dfx_explain,
    approach="empirical",
    phi0=dfy_train.mean().item(),
    seed=1,
)

explanation.print()

"""
   explain_id  none MedInc HouseAge AveRooms AveBedrms Population  AveOccup
        <int> <num>  <num>    <num>    <num>     <num>      <num>     <num>
1:          1  2.21 -0.643   0.0634  -0.1189     0.118    -0.0355 -0.237244
2:          2  2.21 -0.533   0.0150  -0.4125    -0.196     0.0276  0.166689
3:          3  2.21  0.314   0.5788  -0.0721    -0.165     0.0602  0.929404
4:          4  2.21  0.315  -0.0703   0.0442     0.125    -0.1292 -0.130029
5:          5  2.21 -0.372  -0.1147  -0.1302     0.164     0.1046 -0.000864
   Latitude Longitude
      <num>     <num>
1:  -0.4371   -0.1974
2:  -0.1789   -0.0753
3:   0.1375    0.2775
4:   0.1200    0.1982
5:   0.0906    0.3284
"""

explanation.print("MSEv")
"""
    MSEv MSEv_sd
   <num>   <num>
1: 0.544   0.257
"""

# Now do this for grouping as well

group = {
    "A": ["MedInc", "HouseAge", "AveRooms"],
    "B": ["AveBedrms", "Population", "AveOccup"],
    "C": ["Latitude", "Longitude"],
}

explanation_g = explain(
    model=model,
    x_train=dfx_train,
    x_explain=dfx_explain,
    approach="empirical",
    phi0=dfy_train.mean().item(),
    group=group,
    seed=1,
)
explanation_g.print()


"""
   explain_id  none      A        B      C
        <int> <num>  <num>    <num>  <num>
1:          1  2.21 -0.594 -0.20940 -0.684
2:          2  2.21 -1.228 -0.20620  0.248
3:          3  2.21  0.918  0.65076  0.491
4:          4  2.21  0.206  0.00726  0.259
5:          5  2.21 -0.535 -0.01470  0.621
"""


#### Asymmetric and causal Shapley values

# Assuming a causal ordering (just random in this case)
causal_ordering = {
    "A": ["MedInc"],
    "B": ["HouseAge", "AveRooms"],
    "C": ["AveBedrms", "Population", "AveOccup", "Latitude", "Longitude"],
}


explanation_c_a = explain(
    model=model,
    x_train=dfx_train,
    x_explain=dfx_explain,
    approach="empirical",
    causal_ordering=causal_ordering,
    asymmetric=True,
    phi0=dfy_train.mean().item(),
    seed=1,
)

explanation_c_a.print()


"""
   explain_id  none MedInc HouseAge AveRooms AveBedrms Population AveOccup
        <int> <num>  <num>    <num>    <num>     <num>      <num>    <num>
1:          1  2.21 -1.243 -0.00905  -0.0319  -0.00445   -0.04148  -0.0180
2:          2  2.21 -0.521 -0.13240  -0.4802   0.00343   -0.00131   0.0401
3:          3  2.21 -0.282  0.94903   0.6062   0.01412   -0.07641  0.7280
4:          4  2.21  0.640 -0.29357  -0.0494   0.05476    0.01534 -0.0429
5:          5  2.21  0.177 -0.28963  -0.0481   0.01340    0.02549  -0.0387
   Latitude Longitude
      <num>     <num>
1:  -0.1349  -0.00308
2:  -0.0781  -0.01667
3:   0.0391   0.08207
4:   0.0448   0.10398
5:   0.1716   0.05948
"""
