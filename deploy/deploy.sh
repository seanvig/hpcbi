#!/bin/bash


echo "run deploy script"
ls -R

echo "bamboo project variables"
echo $bamboo_test_server
echo $bamboo_web_server
echo $bamboo_log_root
echo $bamboo_build_server
echo $bamboo_svc_user
echo $bamboo_svc_pass
echo $bamboo_svc_nonsudo_user
echo $bamboo_svc_nonsudo_pass

echo "local variable assignment"
TEST_SERVER=$bamboo_test_server
WEB_SERVER=$bamboo_web_server
LOG_ROOT=$bamboo_log_root
BUILD_SERVER=$bamboo_build_server
SVC_USER=$bamboo_svc_user
SVC_PASS=$bamboo_svc_pass
SVC_NONSUDO_USER=$bamboo_svc_nonsudo_user
SVC_NONSUDO_PASS=$bamboo_svc_nonsudo_pass

echo "test_server = $TEST_SERVER"
echo "web_server = $WEB_SERVER"
echo "log_root = $LOG_ROOT"
echo "build_server = $BUILD_SERVER"
echo "svc_user = $SVC_USER"
echo "svc_pass = $SVC_PASS"
echo "svc_nonsudo_user = $SVC_NONSUDO_USER"
echo "svc_nonsudo_pass = $SVC_NONSUDO_PASS"

echo "define artifact dir"
ART_DIR=./artifacts
echo $ART_DIR
DEPLOY_DIR_LOG=$LOG_ROOT/RP/hpcbi/deploy
echo $DEPLOY_DIR_LOG

echo "define deployment dirs"
DEPLOY_DIR='hpcbi-devel'
if [ $1 != '' ]; then
  echo "Passed argument: $1"
  DEPLOY_DIR=$1
fi

DEPLOY_SERVER=$SVC_NONSUDO_USER@$BUILD_SERVER
DEPLOY_PATH=/home/$SVC_NONSUDO_USER/ShinyApps/$DEPLOY_DIR
echo $DEPLOY_SERVER
echo $DEPLOY_PATH



echo "clean out deploy_log_dir"
rm -rf $DEPLOY_DIR_LOG/*

echo "clean out deploy_dir"
sshpass -f $SVC_NONSUDO_PASS ssh $DEPLOY_SERVER "rm -r $DEPLOY_PATH/*"

# HTML_FILES=introToNGSData/*.html
# TEMPLATE_FILES=introToNGSData/*.template

echo "deploy package artifacts"
rsync -r $ART_DIR/* --exclude tests/ -f$DEPLOY_DIR_LOG/ || { echo 'package copy to log failed'; exit 1; }
sshpass -f $SVC_NONSUDO_PASS rsync -r $ART_DIR/* --exclude tests/ $DEPLOY_SERVER:$DEPLOY_PATH/ || { echo 'package copy failed'; exit 1; }


# cp -R $ART_DIR/$HTML_FILES $DEPLOY_DIR/$HTML_FILES
# cp -R $ART_DIR/$TEMPLATE_FILES $DEPLOY_DIR/$TEMPLATE_FILES

# echo "change permissions and ownership of deployed files"
# chmod 775 $DEPLOY_DIR_LOG/$HTML_FILES
# chmod 775 $DEPLOY_DIR_LOG/$TEMPLATE_FILES
# if we can change group owner, it would be cleaner to use this
# chown $SVC_USER:rleQAS_SCRI-Sudo $DEPLOY_DIR_LOG/$HTML_FILES
# chown $SVC_USER:rleQAS_SCRI-Sudo $DEPLOY_DIR_LOG/$TEMPLATE_FILES
# chmod 775 $DEPLOY_DIR/$HTML_FILES
# chmod 775 $DEPLOY_DIR/$TEMPLATE_FILES
# chown $SVC_USER:rleQAS_SCRI-Sudo $DEPLOY_DIR/$HTML_FILES
# chown $SVC_USER:rleQAS_SCRI-Sudo $DEPLOY_DIR/$TEMPLATE_FILES

echo "FINISHED DEPLOYMENT"
exit