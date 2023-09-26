# hpcbi 3.6.11
* Add LAN and Queue screens
* Add Jobs tab summarizing job statistics, including memory and cpu usage and queue time
* Select jobs from data table to display on resource summary tables
* Add ability to change time intervals for usage charts, including yearly, monthly, weekly, or billing periods
* Visualize cost per job, and accumulated costs by user, project, lan, department, queue
* Implement bracketed rate calculations
* Legacy logs parsed to include legacy user and account information in the User and PI fields respecitively
* Standardize screen views
* Optimize queries for faster performance
* Underlying code modularized for increased composibility and ease of maintenance
* "Utilization" changed to "Usage" for clarity
* Deployment scripts updated to seperate build, test, and deployment stages allowing for testless builds.

# hpcbi 3.0.0
* Migrate BEAR_CUB queries to GCP away from Netezza
* Add Investigator tab
* Fix bug causing getUtilization unit tests to fail


# hpcbi 2.1.0
* Parses iLab API to include hourly charges in the FTE recovery charts
* Isolate billing helper functions into their own files
* Improve how barcharts handle the "no groups" case

# hpcbi 2.0.0
* Updates to be compatible with dplyr_2.3.2
* Charts and figures now all filtered on end_datetm field of logs
* Can remove grouping on utilization charts
* Tooltips formatted in scientific notation

# hpcbi 1.4.0
* Filter utilization uses start_datetm instead of end_datetm and other backend query optimizations. Utilization top charts now are better reflective of true utilization landscape.
* Fix syntax bugs introduced by upgrade of dplyr
* Support grouping utilization by department

# hpcbi 1.3.1
* Utilization plots now compatible with plotly again
* Milestone labels now shown as plotly tooltips
* User tab date range now defaults to core start date through present
* Department top chart based off of LAN/PI department instead of user department
* Fix datatable background color

# hpcbi 1.3.0
* Added department tab, showing utilization and project/lan info associated with each department
* Utilization tab is cleaner, with controls for each chart moved inside the tabPanels
* Top charts and utilization plots now use the same date range control across all tabs
* Man pages created for all internal functions
* Old vignette rmd dropped

# hpcbi 1.2.1
* Bug fix for getUtilization to enable full date range to be shown.

# hpcbi 1.2.0
* Added user tab, showing user utilization and project/lan info assigned to each user
* Can calculate user charges for any time interval
* Implement new naming convention for modules and module functions
* Milestones have pretty labels and adopt the same time scale as the data
* Note, utilization charts are currently not compatible with plotly
* migrate to paidq, logging email and project

# hpcbi 1.1.0
* Added plots showing active users over time 
* Added tab tracking RSC grant support via etm
* Started building a proper vignette
* Fixed bug in getProjectUtilization function caused by multiple LANs being associated with a project
* Apply patch to avoid collision of bamboo working files and temp directory


# hpcbi 1.0.0
* Fully integrated with Bamboo for automated deployment

# hpcbi 0.4.0
*  Add start and end params to getUtilization
*  Create rshinyserver deployment
*  Add skeleton vignette.
*  Unit tests for utility helper functions
*  Unit tests for submodule server functions
*  Unit tests for db connection and utils_helpers
*  Change favicon
*  Draft plots for active users and departmental utilization
*  Add utility to get active and power users.
*  Change default range and milestones for utilization.
*  Implement projects tab into golem framework.
*  Add utilization tab into golem framework.
*  Intialize golem project
*  Stash existing files and start with clean workspace
*  Add roxygen tags to functions in utils.R
*  List dependencies in DESCRIPTION and remove `library()` calls from R scripts
*  create standalone function, autogenerate DESCRIPTION, remove calls to source()
*  files below /R

# hpcbi 0.0.0.9000

* Added a `NEWS.md` file to track changes to the package.
