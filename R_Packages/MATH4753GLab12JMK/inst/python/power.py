import numpy as np
from scipy.optimize import root_scalar
from scipy.stats import t as t_dist, nct

def power_t_test(n=None, delta=None, sd=1.0, power=None, sig_level=0.05, 
                 alternative="two.sided", type="two.sample", strict=False, tol=1e-8):
    
    # Validate that exactly one core parameter is None
    params = [n, delta, sd, power, sig_level]
    if sum(p is None for p in params) != 1:
        raise ValueError("exactly one of 'n', 'delta', 'sd', 'power', and 'sig_level' must be NULL")
    
    # Validation helpers for probabilities
    def assert_null_or_prob(val):
        if val is not None and not (0 <= val <= 1):
            raise ValueError("must be a probability between 0 and 1")
            
    assert_null_or_prob(sig_level)
    assert_null_or_prob(power)
    
    # Match arguments
    valid_types = ["one.sample", "two.sample", "paired"]
    if type not in valid_types:
        raise ValueError(f"'type' should be one of {', '.join(valid_types)}")
        
    valid_alts = ["two.sided", "one.sided"]
    if alternative not in valid_alts:
        raise ValueError(f"'alternative' should be one of {', '.join(valid_alts)}")
        
    tsample = 1 if type in ["one.sample", "paired"] else 2
    tside = 2 if alternative == "two.sided" else 1
    
    if tside == 2 and delta is not None:
        delta = abs(delta)
        
    # Define the power calculation function block using scipy.stats.nct
    def compute_power(n_val, delta_val, sd_val, sig_level_val):
        nu = max(1e-07, n_val - 1) * tsample
        # Critical value from standard central t-distribution
        qu = t_dist.ppf(1.0 - sig_level_val / tside, nu)
        
        # Non-centrality parameter
        ncp_val = np.sqrt(n_val / tsample) * delta_val / sd_val
        
        if strict and tside == 2:
            p1 = 1.0 - nct.cdf(qu, df=nu, nc=ncp_val)
            p2 = nct.cdf(-qu, df=nu, nc=ncp_val)
            return p1 + p2
        else:
            return 1.0 - nct.cdf(qu, df=nu, nc=ncp_val)

    # Solve for the missing parameter
    if power is None:
        power = compute_power(n, delta, sd, sig_level)
    elif n is None:
        res = root_scalar(lambda x: compute_power(x, delta, sd, sig_level) - power, 
                          bracket=[2.0, 1e7], xtol=tol)
        n = res.root
    elif sd is None:
        res = root_scalar(lambda x: compute_power(n, delta, x, sig_level) - power, 
                          bracket=[delta * 1e-07, delta * 1e7], xtol=tol)
        sd = res.root
    elif delta is None:
        res = root_scalar(lambda x: compute_power(n, x, sd, sig_level) - power, 
                          bracket=[sd * 1e-07, sd * 1e7], xtol=tol)
        delta = res.root
    elif sig_level is None:  
        res = root_scalar(lambda x: compute_power(n, delta, sd, x) - power, 
                          bracket=[1e-10, 1.0 - 1e-10], xtol=tol)
        sig_level = res.root
    else:
        raise RuntimeError("internal error")

    # Format output notes and methods
    note_map = {
        "paired": "n is number of *pairs*, sd is std.dev. of *differences* within pairs",
        "two.sample": "n is number in *each* group"
    }
    NOTE = note_map.get(type, None)
    
    type_label = {"one.sample": "One-sample", "two.sample": "Two-sample", "paired": "Paired"}[type]
    METHOD = f"{type_label} t test power calculation"
    
    # Return dictionary 
    return {
        "n": float(n),
        "delta": float(delta),
        "sd": float(sd),
        "sig.level": float(sig_level), 
        "power": float(power),
        "alternative": alternative,
        "note": NOTE,
        "method": METHOD
    }
