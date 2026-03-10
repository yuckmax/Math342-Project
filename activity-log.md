# Activity Log
Wednesday, 2/18
- 3:38pm - Max - created activity log, just write what you did like at what time and day like this.

Thursday, 2/19
- 12:23pm - Cristobal - I'm in
- 2:48pm - Max - wrote walkability date. RDI dataset also can be filtered by years off the website, which is important because certain years have all states and certain ones don't.

Wednesday 3/4
- 5:19pm - Max, Cristobal - We made new column in a walkability csv in the notebook, it is "us-xx-##" of each state. We still need to edit obesity to remove leading 0's (not ending 0's), and then merge the rows in walkability for easy merging of walkability and obesity.

Thursday 3/5
- 3:21pm - Max, Cristobal - merged rows in walkability w/ groupby, made a new df ripe for merging. Still need to change column names to make sense, filter obesity to just be year=2022, change metro_nonmetro column to boolean, and then merge the two df's on "geoId" and "geoIdFixed," keeping all of and only obesity's rows. May need to change name of "geoIdFixed" or "geoId" to match for merging.

Saturday 3/7
- 2:57 - Max, Cristobal - finished up data cleanup, each row of numbers is found via median, and made R file
- 5:17 - Max, Cristobal - mucked about in R file, wrote at bottom next steps. Our R^2 is silly and bollocks.

Monday 3/9
- 5:04pm - Max, Cristobal - we did a bunch of R crap, we need to do residuals and pred on interactions_reduced_3, and then start writing
