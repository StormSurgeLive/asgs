#!/bin/bash
#----------------------------------------------------------------
# init.sh
#----------------------------------------------------------------
# Copyright(C) 2026 Jason Fleming
#
# This file is part of the ADCIRC Surge Guidance System (ASGS).
#
# The ASGS is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# ASGS is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with the ASGS.  If not, see <http://www.gnu.org/licenses/>.
#----------------------------------------------------------------
#
if [[ $GRIDNAME == "PRVI" || $GRIDNAME == "PRVI15" ]]; then
    STDMESHNAME=PRVI15
    nodes=2733258
    elements=5392748
    GRIDFILE=PRVI15_fort.14  # mesh (fort.14) file
    # wind at 10m fort.15 template
    CONTROLTEMPLATENOROUGH=PRVI15_norough_fort.15.template
    NAFILE=PRVI15_fort.13
    CONTROLTEMPLATE=PRVI15_fort.15.template  # designed for 2s timestep (any adcirc version)
    h0=0.05
    ELEVSTATIONS=prhsofs_stations_20180907.txt
    VELSTATIONS=$ELEVSTATIONS
    METSTATIONS=$ELEVSTATIONS
fi
if [[ $GRIDNAME == "PRVI26" ]]; then
    STDMESHNAME=PRVI26
    nodes=1139081
    elements=2242442
    GRIDFILE=PRVI26_fort.14  # mesh (fort.14) file
    CONTROLTEMPLATE=PRVI26_fort.15.template  # designed for 2s timestep (any adcirc version)
    NAFILE=PRVI26_fort.13.template
    case $parameterPackage in
    "2026.1"|"default")
        MESHURL=${MESHURL:-"scp://lsu_tds//data/archive/meshes"}
        NODALATTRIBUTESURL=${NODALATTRIBUTESURL:-"scp://lsu_tds//data/archive/nodal-attributes"}
        LOADTIDEURL=${LOADTIDEURL:-"scp://lsu_tds//data/archive/tides"}
        # numerics/physics (fort.15)
        TIMESTEPSIZE=1.0                      # DTDP in seconds
        advection="on"                        # on|off for advection (NOLICA=1|0/NOLICAT=1|0)
        solver_time_integration="implicit"    # implicit|explicit|full-gravity-wave-implicit
        time_weighting_coefficients="0.35 0.30 0.35" # A00 B00 C00 in fort.15
        lateral_turbulence="eddy_viscosity"   # "smagorinsky" or "eddy_viscosity"
        eddy_viscosity_coefficient="5.0"      # ESL
        bottom_friction_limit=0.0025          # min when using Manning's n (CF/FFACTOR)
        h0=0.1                                # min depth (m) to be considered wet
        velmin=0.01
        nodal_attribute_activate=( sea_surface_height_above_geoid )
        nodal_attribute_activate+=( mannings_n_at_sea_floor )
        nodal_attribute_activate+=( surface_directional_effective_roughness_length )
        nodal_attribute_activate+=( average_horizontal_eddy_viscosity_in_sea_water_wrt_depth )
        nodal_attribute_activate+=( elemental_slope_limiter )
        nodal_attribute_activate+=( primitive_weighting_in_continuity_equation )
        nodal_attribute_activate+=( advection_state )
        # tidal forcing
        tidalConstituents=( "q1" "o1" "p1" "k1" "n2" "m2" "s2" "k2" )
        # recording stations
        ELEVSTATIONS=PRVI26_stations_20261201.txt
        VELSTATIONS=$ELEVSTATIONS
        METSTATIONS=$ELEVSTATIONS
        # nodal attributes file
        NAFILE=PRVI26_fort.13.template
        nodal_attribute_default_values["sea_surface_height_above_geoid"]="0.0"
        nodal_attribute_default_values["mannings_n_at_sea_floor"]="0.005"
        nodal_attribute_default_values["surface_directional_effective_roughness_length"]="0.0  0.0  0.0 0.0  0.0  0.0  0.0  0.0  0.0  0.0  0.0  0.0"
        nodal_attribute_default_values["average_horizontal_eddy_viscosity_in_sea_water_wrt_depth"]="4.0"
        nodal_attribute_default_values["elemental_slope_limiter"]="0.02"
        nodal_attribute_default_values["primitive_weighting_in_continuity_equation"]="0.03"
        nodal_attribute_default_values["advection_state"]="-55555.0"
        metControl["DragLawString"]="Powell" # "garratt" or "powell"
        metControl["WindDragLimit"]="0.0035"  # max wind drag coefficient, unitless
        metControl["rhoAir"]="1.15"           # kg/m^3, not often modified
        metControl["invertedBarometerOnElevationBoundary"]="yes" # yes|no to include inverse barometer effect on boundary
        # control writing of individual metControl
        # namelist parameters to fort.15
        metControl["write_metControlNamelist"]="yes"  # yes|no
        metControl["write_WindDragLimit"]="yes"
        metControl["write_DragLawString"]="yes"
        metControl["write_rhoAir"]="yes"
        metControl["write_invertedBarometerOnElevationBoundary"]="yes"
        # wetting and drying
        wetDryControl["StatPartWetFix"]="on" # on|off to use nearby node in elements with less than 3 wet nodes
        wetDryControl["write_wetDryControlNamelist"]="yes"  # yes|no
        wetDryControl["write_StatPartWetFix"]="yes"
        # troubleshooting support
        nfover["NFOVER"]=0
        nfover["WarnElev"]=10.0
        nfover["iWarnElevDump"]=1
        nfover["WarnElevDumpLimit"]=10
        nfover["ErrorElev"]=20.0
        # control writing in the warnElevControl namelist
        nfover["write_warnElevControlNamelist"]="yes"
        nfover["write_WarnElev"]="yes"
        nfover["write_iWarnElevDump"]="yes"
        nfover["write_WarnElevDumpLimit"]="yes"
        nfover["write_ErrorElev"]="yes"
        # metadata
        netcdf_metadata["NCPROJ"]="CARICOOS tidal cold-start / Maria hot-start"        # project title
        netcdf_metadata["NCINST"]="LSU"                                                # institution
        netcdf_metadata["NCSOUR"]="ADCIRC v56.2.1 official pinned source"              # source (model, instrument type)
        netcdf_metadata["NCHIST"]="Maria 2017 parametric wind screening"               # history (audit trail of processing operations)
        netcdf_metadata["NCREF"]="Original Caricoos_Final_1 mesh and nodal attributes" # reference (publications, URLs)
        netcdf_metadata["NCCOM"]="UTC; astronomical tides; datum review required"      # comments
        netcdf_metadata["NCHOST"]="LONI Queen Bee 3"                                   # host
        netcdf_metadata["NCCONV"]="CF"                                                 # conventions
        netcdf_metadata["NCCONT"]="Zaid"                                               # contact information
        # strongly suggest NCDATE be hardcoded to "%CSYEAR%-%CSMONTH%-%CSDAY% %CSHOUR%:00:00"
        # in the control file (fort.15) template
        netcdf_metadata["NCDATE"]="2010-05-01 00:00:00 UTC"   # cold start date and time (with time zone)
        ;;
    *)
        fatal "The parameter package '$parameterPackage' is not supported for the mesh '$GRIDNAME'."
        ;;
    esac
fi
MESHPROPERTIES=${GRIDFILE}.properties
# interaction between mesh and models:
SWANDT=1200                 # swan timestep / coupling interval (seconds)
# intersection between mesh, models, hpc platform, and number of compute cores:
HINDCASTWALLTIME="24:00:00" # hindcast wall clock time
ADCPREPWALLTIME="02:00:00"  # adcprep wall clock time, including partmesh
NOWCASTWALLTIME="07:00:00"  # longest nowcast wall clock time
FORECASTWALLTIME="07:00:00" # forecast wall clock time
