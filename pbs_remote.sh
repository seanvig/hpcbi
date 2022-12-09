#!/bin/bash
module load pbspro/2020.1

# query loop logic from: https://stackoverflow.com/questions/25674240/how-to-know-when-pbs-batch-jobs-are-complete
numJobs=0
# jobid=$(~/tmp/pbs_wrapper.sh ~/tmp/knitRForBiols.pbs)

if [ ! -f "$1" ]; then
    echo "$1 does not exist."
    exit 1
fi

jobid=$(qsub $1)
echo "job: $jobid"
echo "arg: $1"
(( numJobs++ ))
numDone=0
while [ $numDone -lt $numJobs ]; do
  if qstat -xf $jobid | grep 'Exit_status = '
  then
    (( numDone++ ))
    echo "pbs job $jobid returned"
    echo "arg: $1"
  else
    echo "sleeping while waiting on $jobid to finish"
    sleep 10
  fi
done
