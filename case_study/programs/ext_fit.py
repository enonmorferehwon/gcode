import numpy as np
import matplotlib.pyplot as plt
from lmfit import Parameters, Minimizer, report_fit

R = 8.314     # J / (mol * K)
LAMBDA = 10

# Experimental data
T_sperimentale = np.array([353, 373, 393, 413, 433, 453, 473, 493, 513, 533])
S_CO2_sperimentale = np.array([1.000, 1.000, 0.956, 0.830, 0.740, 0.639, 0.544, 0.460, 0.392, 0.368])

# Associated tabulated data
T_tabella = np.array([353, 373, 393, 413, 433, 453, 473, 493, 513, 533])
TOF_CO2_tab = np.array([2.079899E-012, 3.010704E-012, 3.141739E-012, 3.089000E-012, 3.006628E-012, 2.930647E-012, 2.924640E-012, 2.847441E-012, 2.842875E-012, 4.079374E-012])
TOF_H2O_tab = np.array([7.190308E-022, 5.969366E-021, 2.979313E-020, 1.282270E-019, 4.138917E-019, 1.297427E-018, 3.687849E-018, 9.405917E-018, 2.273451E-017, 6.896272E-017])
alpha_tab = np.array([0.00218, 0.00425, 0.00639, 0.00823, 0.00969, 0.01092, 0.01187, 0.01271, 0.01361, 0.01473])

T_tabella = np.array([300, 350, 400, 450, 500])
T_tabella = np.array([353, 373, 393, 413, 433, 453, 473, 493, 513, 533])
TOF_CO2_tab = np.array([2.079899E-012, 3.010704E-012, 3.141739E-012, 3.089000E-012, 3.006628E-012, 2.930647E-012, 2.924640E-012, 2.847441E-012, 2.842875E-012, 4.079374E-012])
TOF_H2O_tab = np.array([7.190308E-022, 5.969366E-021, 2.979313E-020, 1.282270E-019, 4.138917E-019, 1.297427E-018, 3.687849E-018, 9.405917E-018, 2.273451E-017, 6.896272E-017])
alpha_tab = np.array([0.00218, 0.00425, 0.00639, 0.00823, 0.00969, 0.01092, 0.01187, 0.01271, 0.01361, 0.01473])

# =====================================================================
# RESIDUALS FUNCTION FOR LMFIT
# =====================================================================
def residui_modello(params, T, data=None):
    """Calcola la differenza tra il modello e i dati sperimentali."""
    # Extraction of parameters stimated by the optimizer
    dG_CO2 = params['dG_CO2'].value
    dG_H2O = params['dG_H2O'].value
    
    # Linear interpolation of tabulated data at experimental temperatures
    tof_co2 = np.interp(T, T_tabella, TOF_CO2_tab)
    tof_h2o = np.interp(T, T_tabella, TOF_H2O_tab)
    alpha = np.interp(T, T_tabella, alpha_tab)
    
    # Boltzmann exponentials
    exp_CO2 = np.exp(-dG_CO2 / (R * T))
    exp_H2O = np.exp(-dG_H2O / (R * T))
    
    # LaTeX mathematical model
    numeratore = tof_co2 + LAMBDA * alpha * exp_CO2
    denominatore = tof_co2 + tof_h2o + LAMBDA * alpha * (exp_CO2 + exp_H2O)
    modello = numeratore / denominatore
    
    if data is None:
        return modello
    return modello - data

# =====================================================================
# SETTING PARAMETERS, BOUNDS AND INITIAL VALUES
# =====================================================================
p = Parameters()
p.add('dG_CO2', value=80000, min=10000, max=200000)
p.add('dG_H2O', value=80000, min=10000, max=200000)

# =====================================================================
# FIT EXECUTION AND REPORT
# =====================================================================
minizer = Minimizer(residui_modello, p, fcn_args=(T_sperimentale, S_CO2_sperimentale))
risultato = minizer.minimize(method='leastsq')

print("\n" + "="*50)
print(" PARAMETERS, COVARIANCE AND CORRELATION")
print("="*50)
report_fit(risultato)

# =====================================================================
# GRAPHS: FIT, RESIDUALS AND INITIAL VALUES EXPLORATION
# =====================================================================
T_fit = np.linspace(min(T_sperimentale), max(T_sperimentale), 200)
S_fit_ottimale = residui_modello(risultato.params, T_fit)

# Calculation of residuals for experimental points
residui_punti = risultato.residual
fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(8, 8), sharex=True, gridspec_kw={'height_ratios': [2, 1]})

# Main fit graph 
ax1.scatter(T_sperimentale, S_CO2_sperimentale, color='darkred', label='exp', zorder=3)
ax1.plot(T_fit, S_fit_ottimale, color='navy', lw=2, label='fit ($\lambda=1$)')

ax1.set_ylabel(r'$S_{CO2}$', fontsize=14)
ax1.legend()
ax1.grid(True, linestyle=':', alpha=0.6)

# Residuals graph
ax2.scatter(T_sperimentale, residui_punti, color='purple', s=60, zorder=3)
ax2.axhline(0, color='black', linestyle='--', lw=1.5)
ax2.set_xlabel('T (K)', fontsize=12)
ax2.set_ylabel('Residuals (exp - fit)', fontsize=12)
ax2.grid(True, linestyle=':', alpha=0.6)

plt.tight_layout()
plt.savefig('fit_py_lambda1.png')
plt.show()

