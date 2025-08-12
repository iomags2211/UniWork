import numpy as np
import matplotlib.pyplot as plt
from scipy.optimize import curve_fit
from scipy.integrate import dblquad
from math import sin, cos, tan, pi

# read in data
intensity = np.loadtxt('intensity.dat')	 # 2D array of CCD counts data
wavelength = np.loadtxt('lambda.dat')  # 2D array of wavelength data
radius = np.loadtxt('radius.dat')  # 1D array of major radii
angle = np.loadtxt('angle.dat')  # 1D array of scattering angles

# Estimate fraction of photons collected
planck = 6.63e-34
light_speed = 3.0e8
lens_diameter = 30  # Diameter of lens in cm
distance = 2  # Distance between lens and scattering volume in m
scatter_length = 1  # Length of scattering volume in cm
plasma_density = 5.0e19  # Density of plasma in m^-3
thomson_cross = 6.65e-29  # Cross-section for Thomson scattering in m^2
laser_wavelength = 694.3  # Wavelength of ruby laser (scattered from) in nm
pulse_energy = 10  # Energy per pulse of laser in J
pulse_duration = 10  # Pulse duration in ns

'''
Volume of Thomson scattering is cross-section multiplied by the length of the
plasma, so number of electrons is length x cross-section x density.
Scattering angle for collected electrons theta = tan(radius of lens*distance 
from scattering volume) both above and below the normal to the lens.
Scattering is best described by emission coefficients in radial and tangential
plane: emission_t = thomson_cross*incident flux*number of electrons*3/16pi
and emission_r = emission_t*cos^2(theta). The total energy radiated by 
volume element dV in dt between for a small range of lambda is the integral
of the sum of emission coefficients over all angles (2pi in one direction,
pi in the perpendicular direction).
This means that the energy collected by the lens will be the same integral 
over 2pi in one direction, and scatter_angle in the other (as this sweeps out
a cone with the point at the scattering volume and the face being the lens).
This will need to be integrated over the time period of the pulse.
The energy of a photon is hc/lambda (Planck's constant*speed of light/photon 
wavelength) so the total energy can be used to determine the number of incident
photons. 
The number of incident photons is the energy per pulse divided by the energy per
photon, so the fraction of photons collected is number scattered/number incident
'''

thomson_volume = (scatter_length/100)*thomson_cross  # Volume responsible for Thomson scattering in m^3
electron_number = thomson_volume*plasma_density  # Number of electrons for scattering
scatter_angle = tan((lens_diameter/100)*distance)  # Max scattering angle of collected photons in radians
incident_flux = pulse_energy/thomson_cross/pulse_duration  # Flux in W/m^2

emission = thomson_cross*incident_flux*electron_number*3/(16*pi)  # Tangential emission coefficient

# Energy collected by lens in time dt in J using given energy function
collected_energy_dt = dblquad(lambda x, y: (emission + emission*cos(x)*cos(x))*sin(x), 0, 2*pi, lambda x: 0, lambda x: scatter_angle)
collected_energy = collected_energy_dt*10e-9  # Total energy collected by lens over laser pulse time

photon_energy = planck*light_speed/laser_wavelength  # Energy of each photon in J
incident_photons = pulse_energy/photon_energy  # Number of incident photons
collected_photons = collected_energy/photon_energy  # Number of collected photons
fraction_collected = collected_photons/incident_photons  # Fraction of collected photons

print(fraction_collected)  # Output fraction of collected photons
