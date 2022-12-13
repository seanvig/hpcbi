#!/bin/bash


echo "run deploy script"
ls -R

echo "define artifact dir"
ART_DIR=./artifacts
echo $ART_DIR
DEPLOY_DIR_LOG=/active/taylor_s/build/RPDEV/hpcbi/deploy
echo $DEPLOY_DIR_LOG

echo "define deployment dirs"
DEPLOY_DIR='hpcbi-devel'
if [[ $1 != '']]; then
  echo "Passed argument: $1"
  DEPLOY_DIR=$1
fi

DEPLOY_SERVER=svc_rsc_hpc_log@cybertron
DEPLOY_PATH=/home/svc_rsc_hpc_log/ShinyApps/$DEPLOY_DIR
echo $DEPLOY_SERVER
echo $DEPLOY_PATH



echo "clean out deploy_log_dir"
rm -rf $DEPLOY_DIR_LOG/*

echo "clean out deploy_dir"
sshpass -f ~/.ssh/rsc-log-passwd ssh $DEPLOY_SERVER "rm -r '$DEPLOY_PATH'/*"

# HTML_FILES=introToNGSData/*.html
# TEMPLATE_FILES=introToNGSData/*.template

echo "deploy artifacts"
cp -R $ART_DIR/* $DEPLOY_DIR_LOG/
sshpass -f ~/.ssh/rsc-log-passwd scp -r $ART_DIR/* $DEPLOY_SERVER:$DEPLOY_PATH/

# cp -R $ART_DIR/$HTML_FILES $DEPLOY_DIR/$HTML_FILES
# cp -R $ART_DIR/$TEMPLATE_FILES $DEPLOY_DIR/$TEMPLATE_FILES

# echo "change permissions and ownership of deployed files"
# chmod 775 $DEPLOY_DIR_LOG/$HTML_FILES
# chmod 775 $DEPLOY_DIR_LOG/$TEMPLATE_FILES
# if we can change group owner, it would be cleaner to use this
# chown svc_rsc_hpc_auto:rleQAS_SCRI-Sudo $DEPLOY_DIR_LOG/$HTML_FILES
# chown svc_rsc_hpc_auto:rleQAS_SCRI-Sudo $DEPLOY_DIR_LOG/$TEMPLATE_FILES
# chmod 775 $DEPLOY_DIR/$HTML_FILES
# chmod 775 $DEPLOY_DIR/$TEMPLATE_FILES
# chown svc_rsc_hpc_auto:rleQAS_SCRI-Sudo $DEPLOY_DIR/$HTML_FILES
# chown svc_rsc_hpc_auto:rleQAS_SCRI-Sudo $DEPLOY_DIR/$TEMPLATE_FILES

echo "FINISHED DEPLOYMENT"
exit