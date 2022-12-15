#!/bin/bash

# start Bamboo agent on pdlets01
# from elevated service account in a screen session
# java -Djavax.net.ssl.trustStore=/etc/pki/java/cacerts -jar atlassian-bamboo-agent-installer-8.0.4.jar https://childrens-atlassian/bamboo/agentServer/

# make this file executable in the repo: https://medium.com/@akash1233/change-file-permissions-when-working-with-git-repos-on-windows-ea22e34d5cee
# see current file permissions (last 3 digits of the first 6 digits) from the following command
#   git ls-files --stage
# set executable with the following command
#   git update-index --chmod=+x 'name-of-shell-script'

echo "build on HPC with user:"
echo $USER

echo "create working dir on build machine"
TEMP_DIR=$(sshpass -f ~/.ssh/rsc-auto-passwd ssh svc_rsc_hpc_auto@cybertron "mktemp -d -p ~/bamboo_tmp")
echo "created $TEMP_DIR"

echo "copy repo to build machine tmp"
sshpass -f ~/.ssh/rsc-auto-passwd scp -r * svc_rsc_hpc_auto@cybertron:$TEMP_DIR

echo "schedule the build remotely"
sshpass -f ~/.ssh/rsc-auto-passwd ssh svc_rsc_hpc_auto@cybertron "$TEMP_DIR/deploy/pbs_remote.sh $TEMP_DIR/introToNGSData/introToNGSData.pbs $TEMP_DIR" &
echo "remote job scheduled"
wait # wait for pbs jobs to finish running

echo "copy build output to bamboo machine"
rm -rf results
sshpass -f ~/.ssh/rsc-auto-passwd scp -r svc_rsc_hpc_auto@cybertron:$TEMP_DIR/results .

echo "clean up build machine"
sshpass -f ~/.ssh/rsc-auto-passwd ssh svc_rsc_hpc_auto@cybertron "rm -rf $TEMP_DIR"

echo "FINISHED BUILD"
exit