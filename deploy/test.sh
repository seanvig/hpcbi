#!/bin/bash

echo "copy repo to test machine tmp"
sshpass -f ~/.ssh/rsc-auto-passwd scp -r * svc_rsc_hpc_auto@cybertron:~/tmp/

echo "schedule the test remotely"
sshpass -f ~/.ssh/rsc-auto-passwd ssh svc_rsc_hpc_auto@cybertron "~/tmp/deploy/pbs_remote.sh ~/tmp/deploy/test_hpcbi.pbs" &
echo "remote job(s) scheduled"
wait # wait for pbs job(s) to finish running

echo "copy test output to bamboo machine"
sshpass -f ~/.ssh/rsc-auto-passwd scp -r svc_rsc_hpc_auto@cybertron:~/tmp/test-reports .

echo "define artifact and deployment dirs"
ART_DIR=./artifacts
echo $ART_DIR

echo "copy app files to artifact dir"
mkdir $ART_DIR
cp -R *.R *.md *.Rmd DESCRIPTION LICENSE NAMESPACE inst/ man/ R/ vignettes/ $ART_DIR/

echo "clean up test machine"
sshpass -f ~/.ssh/rsc-auto-passwd ssh svc_rsc_hpc_auto@cybertron "rm -r ~/tmp/*"

echo "FINISHED TEST"
exit