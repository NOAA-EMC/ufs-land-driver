#!/bin/sh -l
#
# Resources estimate:
#   C96  :  ~5 minutes per year (  4 tasks), monthly restarts
#   C192 :  ~7 minutes per year ( 16 tasks), monthly restarts
#   C384 :  ~8 minutes per year ( 64 tasks), monthly restarts
#   C768 :  ~? minutes per year ( 64 tasks), monthly restarts
#   C768 :  ~? minutes per year (128 tasks), monthly restarts
#   C1152: ~30 minutes per year (128 tasks), monthly restarts
#   0.1d : ~20 minutes per year (192 tasks), monthly restarts
#
#SBATCH --partition=u1-service
#SBATCH --ntasks=64
#
#SBATCH -q batch
#
#SBATCH --time=0:30:00
#
#SBATCH --account=fv3-cpu
#
#SBATCH --job-name=UFS-Land
#SBATCH -o spinup_%j.out
#SBATCH --open-mode=truncate
#
#SBATCH --chdir=.

################################################################
# case resolution: C96.mx100/C192.mx100/C192.mx025/C384.mx025/C768.mx025/C1152.mx025

case_resolution="C192.mx025"

################################################################
# case name: results will go in directory $case_resolution_$case_name

case_name="test"

################################################################
# case type: daily_output/monthly_restart/daily_restart/hourly_restart
#  defines output type and frequency

case_type="monthly_restart"

################################################################
# simulation start: cold start date [yyyy-mm-dd hh:mm:ss]

simulation_start="1980-01-01 00:00:00"
cold_start_date="1979-12-31_23:00:00"    # one timestep before simulation_start
cold_start_label=".SMspin"               # extra string to add in cold start filename

################################################################
# restart date: leave blank if not a restart [yyyy-mm-dd hh:mm:ss]
# restart path: full path to the restart file

restart_date=""
restart_path=""

################################################################
# loop a period before starting simulation, loop starts at simulation_start
# number_of_loops: 0 for no loops
# loop_end_date: loop end date, final loop will end at simulation_end [yyyy-mm-dd hh:mm:ss]

number_of_loops=0
loop_end_date="1980-02-01 00:00:00"

################################################################
# simulation end: end date [yyyy-mm-dd hh:mm:ss]

simulation_end="2026-01-01 00:00:00"

################################################################
# input data base directory, where static/init/datm live
# vector_inputs_label: extra string to add to vector_inputs directory

input_directory="/scratch4/NCEPDEV/land/data/ufs-land-driver/"
vector_inputs_label=".soilgrids"

################################################################
# data atmosphere source: ERA5

datm_source="ERA5"

################################################################
# time step

timestep_seconds=3600

################################################################
# noahmp options: 

dynamic_vegetation_option=4
canopy_stomatal_resistance_option=2
soil_wetness_option=1
runoff_option=3
surface_exchange_option=3
supercooled_soilwater_option=1
frozen_soil_adjust_option=1
radiative_transfer_option=3
snow_albedo_option=1
precip_partition_option=1
soil_temp_lower_bdy_option=2
soil_temp_time_scheme_option=3
thermal_roughness_scheme_option=2
surface_evap_resistance_option=4
glacier_option=2
tq_diagnostic_option=2

################################################################
# forcing names:
#  for example: precipitation_bilinear, precipitation_neareststod
#  default ERA5
#   forcing_name_precipitation     = "precipitation_bilinear"
#   forcing_name_temperature       = "temperature"
#   forcing_name_specific_humidity = "specific_humidity"
#   forcing_name_wind_speed        = "wind_speed"
#   forcing_name_pressure          = "surface_pressure"
#   forcing_name_sw_radiation      = "solar_radiation"
#   forcing_name_lw_radiation      = "longwave_radiation"
#  to get GFS-adjusted ERA5, append "_GFSadj" to the ERA5 names (only C192.mx025)

forcing_name_precipitation="precipitation_bilinear"
forcing_name_temperature="temperature"
forcing_name_specific_humidity="specific_humidity"
forcing_name_wind_speed="wind_speed"
forcing_name_pressure="surface_pressure"
forcing_name_sw_radiation="solar_radiation"
forcing_name_lw_radiation="longwave_radiation"

################################################################
################################################################
# shouldn't need to change below this line
################################################################
################################################################

module purge
module use /contrib/spack-stack/spack-stack-1.9.2/envs/ue-oneapi-2024.2.1/install/modulefiles/Core
module load stack-oneapi/2024.2.1 
module load stack-intel-oneapi-mpi/2021.13 
module load netcdf-fortran/4.6.1 
module load nco
module list

if [[ $case_resolution = "C96.mx100" ]]; then 
  location_end=18320
elif [[ $case_resolution = "C192.mx100" ]]; then 
  location_end=69465
elif [[ $case_resolution = "C192.mx025" ]]; then 
  location_end=70664
elif [[ $case_resolution = "C384.mx025" ]]; then 
  location_end=272699
elif [[ $case_resolution = "C768.mx025" ]]; then 
  location_end=1067333
elif [[ $case_resolution = "C1152.mx025" ]]; then 
  location_end=2381853
elif [[ $case_resolution = "global_0.1" ]]; then 
  location_end=1530973
else
  echo "ERROR: unknown $case_resolution"
  exit 1
fi

echo "total locations for $case_resolution set to $location_end"

if [[ $datm_source = "ERA5" ]] || [[ $datm_source = "CORe" ]] || [[ $datm_source = "GFS" ]]; then 
  forcing_timestep_seconds=3600
  forcing_type="dd_1h"
  forcing_time_solar="instantaneous"
elif [[ $datm_source = "CORe_monthly" ]]; then 
  forcing_timestep_seconds=10800
  forcing_type="mm_3h"
  forcing_time_solar="period_average"
else
  echo "ERROR: unknown $datm_source"
  exit 2
fi

echo "DATM source $datm_source forcing_timestep_seconds set to $forcing_timestep_seconds"
echo "DATM source $datm_source forcing_type set to $forcing_type"
echo "DATM source $datm_source forcing_time_solar set to $forcing_time_solar"

loop=0

case_directory=""

# change format of date to use in filename

loop_date_format=${loop_end_date//" "/"_"}
loop_date_format=${loop_date_format//":"/"-"}
start_date_format=${simulation_start//" "/"_"}
start_date_format=${start_date_format//":"/"-"}

while [[ "$loop" -le "$number_of_loops" ]]; do

  echo "starting loop: $loop"

  previous_directory=$case_directory

  if [[ $loop -ne $number_of_loops ]]; then  # all but last loop only monthly restart

    restart_frequency_s=-2
    output_frequency_s=0

    case_directory="${case_resolution}_${case_name}.loop${loop}"

    this_loop_end=$loop_end_date

  else

    if [[ $case_type = "monthly_restart" ]]; then 
      restart_frequency_s=-2
      output_frequency_s=0
    elif [[ $case_type = "daily_restart" ]]; then 
      restart_frequency_s=-1
      output_frequency_s=0
    elif [[ $case_type = "hourly_restart" ]]; then 
      restart_frequency_s=3600
      output_frequency_s=0
    elif [[ $case_type = "daily_output" ]]; then 
      restart_frequency_s=0
      output_frequency_s=3600
    else
      echo "ERROR: unknown $case_type"
      exit 2
    fi

    case_directory="${case_resolution}_${case_name}"

    this_loop_end=$simulation_end

  fi

  if [[ -d $case_directory ]]; then 
    echo "case_directory directory $case_directory already exists"
  else
    echo "creating directory: "$case_directory
    mkdir -p $case_directory
  fi

  if [[ $restart_date = "" ]]; then 
    restart_simulation=".false."
  else
    restart_simulation=".true."
    cp ${restart_path} $case_directory
  fi

  if [[ $loop -gt 0 ]]; then  # all but first loop are restarts
    restart_simulation=".true."
    restart_date=$simulation_start
    cp ${previous_directory}/ufs_land_restart.${loop_date_format}.nc ${case_directory}/ufs_land_restart.${start_date_format}.nc
    ncks -A -v time ${previous_directory}/ufs_land_restart.${start_date_format}.nc ${case_directory}/ufs_land_restart.${start_date_format}.nc
  fi

  cp ufs-land.namelist.template $case_directory/ufs-land.namelist
  cd $case_directory

################################################################
# start namelist generation

  static_file="${input_directory}vector_inputs/${case_resolution}${vector_inputs_label}/ufs-land_${case_resolution}_static_fields.nc"

  if [[ -e $static_file ]]; then 
    echo "using static_file: $static_file"
  else
    echo "ERROR: missing static_file: $static_file"
    exit
  fi

  if [[ $restart_simulation = ".false." ]]; then
    init_file="${input_directory}cold_start/${case_resolution}/${datm_source}-${case_resolution}_cold_start_${cold_start_date}${cold_start_label}.nc"

    if [[ -e $init_file ]]; then 
      echo "using init_file: $init_file"
    else
      echo "ERROR: missing init_file: $init_file"
      exit
    fi
  fi

  forcing_dir="${input_directory}datm/${datm_source}/${case_resolution}"
  forcing_filename_preamble="${datm_source}-${case_resolution}_datm_"

  if [[ -d $forcing_dir ]]; then 
    echo "using forcing_dir: $forcing_dir"
  else
    echo "ERROR: missing forcing_dir: $forcing_dir"
    exit
  fi

  sed -i "s,<static_file>,${static_file},g" ufs-land.namelist
  sed -i "s,<init_file>,${init_file},g" ufs-land.namelist
  sed -i "s,<forcing_dir>,${forcing_dir},g" ufs-land.namelist
  sed -i "s/<output_frequency_s>/$output_frequency_s/g" ufs-land.namelist
  sed -i "s/<restart_frequency_s>/$restart_frequency_s/g" ufs-land.namelist
  sed -i "s/<restart_simulation>/$restart_simulation/g" ufs-land.namelist
  sed -i "s/<restart_date>/$restart_date/g" ufs-land.namelist
  sed -i "s/<timestep_seconds>/$timestep_seconds/g" ufs-land.namelist
  sed -i "s/<simulation_start>/$simulation_start/g" ufs-land.namelist
  sed -i "s/<simulation_end>/$simulation_end/g" ufs-land.namelist
  sed -i "s/<location_end>/$location_end/g" ufs-land.namelist
  sed -i "s/<dynamic_vegetation_option>/$dynamic_vegetation_option/g" ufs-land.namelist
  sed -i "s/<canopy_stomatal_resistance_option>/$canopy_stomatal_resistance_option/g" ufs-land.namelist
  sed -i "s/<soil_wetness_option>/$soil_wetness_option/g" ufs-land.namelist
  sed -i "s/<runoff_option>/$runoff_option/g" ufs-land.namelist
  sed -i "s/<surface_exchange_option>/$surface_exchange_option/g" ufs-land.namelist
  sed -i "s/<supercooled_soilwater_option>/$supercooled_soilwater_option/g" ufs-land.namelist
  sed -i "s/<frozen_soil_adjust_option>/$frozen_soil_adjust_option/g" ufs-land.namelist
  sed -i "s/<radiative_transfer_option>/$radiative_transfer_option/g" ufs-land.namelist
  sed -i "s/<snow_albedo_option>/$snow_albedo_option/g" ufs-land.namelist
  sed -i "s/<precip_partition_option>/$precip_partition_option/g" ufs-land.namelist
  sed -i "s/<soil_temp_lower_bdy_option>/$soil_temp_lower_bdy_option/g" ufs-land.namelist
  sed -i "s/<soil_temp_time_scheme_option>/$soil_temp_time_scheme_option/g" ufs-land.namelist
  sed -i "s/<thermal_roughness_scheme_option>/$thermal_roughness_scheme_option/g" ufs-land.namelist
  sed -i "s/<surface_evap_resistance_option>/$surface_evap_resistance_option/g" ufs-land.namelist
  sed -i "s/<glacier_option>/$glacier_option/g" ufs-land.namelist
  sed -i "s/<tq_diagnostic_option>/$tq_diagnostic_option/g" ufs-land.namelist
  sed -i "s/<forcing_timestep_seconds>/$forcing_timestep_seconds/g" ufs-land.namelist
  sed -i "s,<forcing_type>,$forcing_type,g" ufs-land.namelist
  sed -i "s,<forcing_filename_preamble>,$forcing_filename_preamble,g" ufs-land.namelist
  sed -i "s,<forcing_time_solar>,$forcing_time_solar,g" ufs-land.namelist
  sed -i "s,<forcing_name_precipitation>,$forcing_name_precipitation,g" ufs-land.namelist
  sed -i "s,<forcing_name_temperature>,$forcing_name_temperature,g" ufs-land.namelist
  sed -i "s,<forcing_name_specific_humidity>,$forcing_name_specific_humidity,g" ufs-land.namelist
  sed -i "s,<forcing_name_wind_speed>,$forcing_name_wind_speed,g" ufs-land.namelist
  sed -i "s,<forcing_name_pressure>,$forcing_name_pressure,g" ufs-land.namelist
  sed -i "s,<forcing_name_sw_radiation>,$forcing_name_sw_radiation,g" ufs-land.namelist
  sed -i "s,<forcing_name_lw_radiation>,$forcing_name_lw_radiation,g" ufs-land.namelist

  cp ../../../../ccpp-physics/physics/SFC_Models/Land/Noahmp/noahmptable.tbl .

  land_exe="ufsLand.exe.$case_name"

  cp ../../../ufsLand.exe $land_exe

  echo "starting $land_exe"

  time srun -n $SLURM_NTASKS $land_exe

  cd ..

  loop=$((loop + 1))

done
