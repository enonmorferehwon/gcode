import numpy as np
import matplotlib.pyplot as plt
from lmfit import Parameters, Minimizer, report_fit
import pandas as pd  

R = 8.314     # J / (mol * K)
LAMBDA = 1.0 

T_sperimentale = np.array([353, 373, 393, 413, 433, 453, 473, 493, 513, 533])
S_CO2_sperimentale = np.array([1.000, 1.000, 0.956, 0.830, 0.740, 0.639, 0.544, 0.460, 0.392, 0.368])

T_tabella = np.array([353, 373, 393, 413, 433, 453, 473, 493, 513, 533])
TOF_CO2_tab = np.array([2.079899E-012, 3.010704E-012, 3.141739E-012, 3.089000E-012, 3.006628E-012, 2.930647E-012, 2.924640E-012, 2.847441E-012, 2.842875E-012, 4.079374E-012])
TOF_H2O_tab = np.array([7.190308E-022, 5.969366E-021, 2.979313E-020, 1.282270E-019, 4.138917E-019, 1.297427E-018, 3.687849E-018, 9.405917E-018, 2.273451E-017, 6.896272E-017])
alpha_tab = np.array([0.00218, 0.00425, 0.00639, 0.00823, 0.00969, 0.01092, 0.01187, 0.01271, 0.01361, 0.01473])

# =====================================================================
# RESIDUALS FUNCTION FOR LMFIT
# =====================================================================
def residui_modello(params, T, data=None):
    dG_CO2 = params['dG_CO2'].value
    dG_H2O = params['dG_H2O'].value
    
    tof_co2 = np.interp(T, T_tabella, TOF_CO2_tab)
    tof_h2o = np.interp(T, T_tabella, TOF_H2O_tab)
    alpha = np.interp(T, T_tabella, alpha_tab)
    
    exp_CO2 = np.exp(-dG_CO2 / (R * T))
    exp_H2O = np.exp(-dG_H2O / (R * T))
    
    numeratore = tof_co2 + LAMBDA * alpha * exp_CO2
    denominatore = tof_co2 + tof_h2o + LAMBDA * alpha * (exp_CO2 + exp_H2O)
    modello = numeratore / denominatore
    
    if data is None:
        return modello
    return modello - data

# =====================================================================
# FUNCTION FOR THE STABILITY GRID PLOT 
# =====================================================================
def plot_griglia_stabilita(df):
    """
    Generates a two-dimensional plot showing the convergence of the fit based on the starting grid values.
    """
    plt.figure(figsize=(7, 6))

    soglia_chi2 = 0.003

    # Separation of stable points from out-of-scale points
    punti_globali = df[df['Chi2_Ridotto'] < soglia_chi2]
    punti_fuori_scala = df[df['Chi2_Ridotto'] >= soglia_chi2]

    # 1. Plot of points converging to the global minimum (Green dots)
    plt.scatter(punti_globali['Start_dG_CO2'] / 1000,
                punti_globali['Start_dG_H2O'] / 1000,
                color='forestgreen', marker='o', s=100, edgecolors='black',
                label='Global minimum ($\chi^2 < 0.003$)')

    # 2. Plot of out-of-scale/trapped points (Red crosses)
    plt.scatter(punti_fuori_scala['Start_dG_CO2'] / 1000,
                punti_fuori_scala['Start_dG_H2O'] / 1000,
                color='crimson', marker='x', s=120, lw=2.5,
                label='Numerical trap')

    # Personalizing axes (expressed in kJ/mol for improved readability)
    plt.xlabel('$\Delta G_{CO2}$ initial value (kJ/mol)', fontsize=12)
    plt.ylabel('$\Delta G_{H2O}$ initial value (kJ/mol)', fontsize=12)

    valori_kJ = np.unique(df['Start_dG_CO2'].values) / 1000
    plt.xticks(valori_kJ)
    plt.yticks(valori_kJ)

    plt.grid(True, linestyle=':', alpha=0.5)
    plt.tight_layout()

# =====================================================================
# SCANNING GRID OF INITIAL VALUES (Global stability)
# =====================================================================
# Generates the grid from 20 to 200 with a step of 20 (multiplied by 1000 for the scale in Joules)
valori_griglia = np.arange(50000, 125000, 15000) 

risultati_griglia = []
print("Optimizing grid...")
for start_co2 in valori_griglia:
    for start_h2o in valori_griglia:
        # Configurating parameters for each grid point
        p = Parameters()
        p.add('dG_CO2', value=start_co2, min=10000, max=300000)
        p.add('dG_H2O', value=start_h2o, min=10000, max=300000)
        
        # Fit execution
        minimizer = Minimizer(residui_modello, p, fcn_args=(T_sperimentale, S_CO2_sperimentale))
        risultato = minimizer.minimize(method='leastsq')
        
        risultati_griglia.append({
            'Start_dG_CO2': start_co2,
            'Start_dG_H2O': start_h2o,
            'Success': risultato.success,
            'Fit_dG_CO2': risultato.params['dG_CO2'].value,
            'Fit_dG_H2O': risultato.params['dG_H2O'].value,
            'Reduced Chi2': risultato.redchi
        })

df_risultati = pd.DataFrame(risultati_griglia)

print("\n" + "="*70)
print(" BEHAVIOUR GRID")
print("="*70)
print(df_risultati.to_string(index=False))

plot_griglia_stabilita(df_risultati)
plt.savefig('fit_py_grid.png')
plt.show()

