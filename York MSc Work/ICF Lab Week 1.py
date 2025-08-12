# Import necessary modules
import numpy as np
from scipy.optimize import curve_fit
import icf
import matplotlib.pyplot as plt

global n
n = 6

def gaussian(x, *params):  # Calculate Gaussian fit from passed parameters
    A = params[0]
    x0 = params[1]
    c = params[2]
    y0 = params[3]

    return y0 + A * np.exp(-(x - x0) ** 2 / (2 * c * c))


def supergaussian(x, *params):  # Calculate super-Gaussian fit from passed parameters
    A = params[0]
    x0 = params[1]
    c = params[2]
    y0 = params[3]

    return y0 + A * np.exp((-(x - x0) ** n) / ((2 * c * c) ** n/2))


xdata, ydata = icf.load_2col("wax3_1 data vertical.txt")  # Load data to be used
xdata *= 60/1000  # Convert from pixels to um
xmin = icf.find_closest(xdata, 5.0)  # Find data nearest to where peak starts
xmax = icf.find_closest(xdata, 8.0)  # Find data nearest to where peak ends
xfitdata = xdata[xmin:xmax]  # Use this data to set region for fitting
yfitdata = ydata[xmin:xmax]

'''guess_g = [2948, 7.40, 0.64, 28690]  # Initial fitting parameters
popt_g, pcov_g = curve_fit(gaussian, xfitdata, yfitdata, p0=guess_g)  # Optimize fitting parameters

ygauss = gaussian(xfitdata, *popt_g)  # Calculate fitting data

print('Gaussian parameters')
for i in range(len(popt_g)):
    print("Parameter", i, ":", popt_g[i], "+/-", np.sqrt(pcov_g[i][i]))  # Print each parameter
print("Gaussian R^2 = ", icf.r_squared(yfitdata, ygauss))  # Print R^2 value'''

# Same as above but for super-gaussian
guess_sg = [2964, 6.32, 0.62, 28704]
popt_sg, pcov_sg = curve_fit(supergaussian, xfitdata, yfitdata, p0=guess_sg)
param_errors = []

ysupergauss = supergaussian(xfitdata, *popt_sg)

print('\nSuper-Gaussian parameters')
for i in range(len(popt_sg)):
    print("Parameter", i, ":", popt_sg[i], "+/-", np.sqrt(pcov_sg[i][i]))
    param_errors.append(np.sqrt(pcov_sg[i][i]))
print("Super-Gaussian R^2 = ", icf.r_squared(yfitdata, ysupergauss))  # Print R^2 value

FWHM = 2*popt_sg[2]*np.sqrt(2)*(np.log(2)**(1/n))  # Calculate FWHM
FWHM_error = 2*param_errors[2]*np.sqrt(2)*(np.log(2)**(1/n))  # Calculate error

try:
    print("FWHM = ", FWHM, '+/-', FWHM_error)  # Output FWHM with error
except:
    print('Error finding FWHM')

# Plot the graphs + fits
plt.plot(xdata, ydata, lw=2, label="Data")
#plt.plot(xfitdata, ygauss, lw=1, label="Gaussian")
plt.plot(xfitdata, ysupergauss, lw=1, label="Supergaussian")
plt.legend()
plt.show()

print('Write to file? ')  # Ensure value is acceptable before writing to file
ans = input()
if ans == 'y':
    f = open('FWHMs Data Point 1.txt', 'a')  # Write the values to file
    f.write(str(FWHM))
    f.write('    ')
    f.write(str(FWHM_error))
    f.write("\n")
    f.close()
