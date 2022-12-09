#!/bin/bash

echo "copy repo to test machine tmp"
# sshpass -f ~/.ssh/rsc-auto-passwd scp -r * svc_rsc_hpc_auto@cybertron:~/tmp/
# 
# echo "make sure bats conda environment is up to date on test machine"
# sshpass -f ~/.ssh/rsc-auto-passwd ssh svc_rsc_hpc_auto@cybertron "conda env update --name bats --file ~/tmp/test/bats.yml --prune"
# 
# echo "schedule the test remotely"
# sshpass -f ~/.ssh/rsc-auto-passwd ssh svc_rsc_hpc_auto@cybertron "~/tmp/pbs_remote.sh ~/tmp/test/introToNGSData/test_fastqc.pbs" &
# sshpass -f ~/.ssh/rsc-auto-passwd ssh svc_rsc_hpc_auto@cybertron "~/tmp/pbs_remote.sh ~/tmp/test/introToNGSData/test_cellranger.pbs" &
# echo "remote job(s) scheduled"
# wait # wait for pbs job(s) to finish running
# 
# echo "copy test output to bamboo machine"
# sshpass -f ~/.ssh/rsc-auto-passwd scp -r svc_rsc_hpc_auto@cybertron:~/tmp/test-reports .
# 
# echo "clean up test machine"
# sshpass -f ~/.ssh/rsc-auto-passwd ssh svc_rsc_hpc_auto@cybertron "rm -r ~/tmp/*"

echo "FINISHED TEST"
exit