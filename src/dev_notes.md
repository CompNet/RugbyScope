# DATA EXTRACTION
* If we just focus on pro clubs, the careers will be very incomplete, the sequences very short (not useful)
  * [x] include amateur/university clubs too
* Must be able to assess the completeness of the data, in order to get long enough sequences
  * [x] list and add all clubs from tier 1 nations
* Wikidata = manual vs. DBpedia = auto extraction of info box
  * src: https://stackoverflow.com/questions/33862336/how-to-extract-information-from-a-wikipedia-infobox
* DBpedia data:
  * Seems possible to get the players' career, but this requires "careerStation" to be filled on DBP
    * see for instance https://dbpedia.org/page/Alexandre_Lacazette
    * it is the case for footballers, but apparently not for rugby players
  * Other DBpedia problem: the live version does not seem to work anymore. Is the DB even updated nowadays?
* Retrieve WP infobox data  
  * Python lib to extract infobox data (seems old): https://github.com/siznax/wptools
  * New WP API "enterprise": 
    * https://enterprise.wikimedia.com/blog/structured-contents-wikipedia-infobox/ 
    * https://enterprise.wikimedia.com/docs/on-demand/#article-structured-contents-beta
  * There's also a way using Panda: https://gist.github.com/aculich/b34868c098d94d614515


# DATABASE
* **Note:** we should have kept stint order and loan indications (esp. to extract networks)
  some stints cannot be ordered based on dates alone, e.g. 2015-2015 at Xxxx and 2015-2015 at Yyyy.
* [x] Script to build the proper SQL database
* [ ] Loans:
  * [x] Write a better function to order stints, that takes loans and intermediary stints into account (see separate section below)
  * [ ] write an algo to split appropriately loans and such, and list the cases that could not be split properly, then fix them > for net extraction
* Complement data:
  * [x] Senior focus:
    * [x] Remove stints and parts of stints before 18 yo (without changing stats), using birthdate (this should be a distinct version of the DB)
    * [x] Handle cases where there are stints without dates and the first dated stints starts <18yo (could remove the non-dated stints)
  * [ ] Stints:
    * [ ] Complement missing types (2,623 cases)
  * [ ] Teams
    * [ ] Retrieve more WP data
  * [ ] Longer term:
    * [ ] Cross-ref with other data sources, to complement missing dates (esp. NA-NA in career start), see list below (all.rugby and so on)
    * [ ] Leverage an LLM to retrieve missing information from WP articles' body, and other textual sources
* [x] Check that B&I Lions stints don't last longer than 1 year > actually not relevant, historically
* [x] Check that pre-professionalism stints with ZA provinces are categorized as *regional* > not sure about that
* [ ] Some overlapping stints remain (same team, strictly overlapping dates)
* [x] Insert hard ID in `players.csv` table, so that they don't get a new number each time the SQL version is regenerated
  * [ ] Problem with current player ordering: must check that
  * [ ] Why not doing the same thing for `stints.csv`? (wait after having finished complementing stints)
  * [ ] Use this internal player id in stints table, instead of WD
  * [ ] Same for teams: use the internal id
* [ ] Uniformize certain field names in SQL tables: `lastname`, `firstname`, `altname`, `location_name`, `nation_name` => `name`
* [ ] Could easily add locations of French clubs (manually)
* [ ] Leverage B&I Lions + Barbarians websites to complement these stints
* [ ] Re-identify players searched manually
* [ ] Check Wakefield Trinity / Salford Red Devils stints (league clubs after some date)
* [ ] Check that all international players from tier-1 teams + barbarians and lions are present in the DB
* [ ] Check players with a single (non-club?) stint
* [ ] **Check players with not stint at all**
* [ ] Verifications:
  * [ ] In stints, check that the team WD and RS ids are in the correct order
  * [ ] Check that each team name matches its id (in stints)


# STATS & PLOTS
* Player stats
  * [ ] For larger position granularities, we could dis-aggregate: replace "Prop" by both types of prop, and so on
* DB update: plot old vs. new stats, especially data completeness (nbr of stints, active players/teams...)


# DATA AUGMENTATION FOR NET EXTRACTION
For net extraction, we need all the dates to be filled, and we can allow more approximation when estimating them.
* [ ] merge amateur/senior consecutive stints with the same team (as this distinction is not useful for network extraction)
* [ ] split overlapping stints: 
  * [ ] clubs/franchises: must be handled separalely: assume loans, but also look for specific situations like xxxx-2015 at X, then 2015-2015 at Y, then 2015-xxxx at X again
  * [ ] regions: parallel system, look for overlaps between regions rather than regions vs. clubs
  * [ ] invitational teams: no overlapping problem, completely distinct system
  * [ ] national teams: overlapping with youth teams is possible, handle them in parallel
  * alternatively: just ignore the issue, as it is quite unfrequent in practice
* [ ] missing start years:
    * [ ] first stint of the career: use the existing DB script, but without the existing constraints (cf. comments in script)
    * [ ] other stints: use end year of the preceding stint, if present. otherwise: average stint duration for this team? or for the considered player?
* [ ] missing end years:
    * [ ] last stint of the career: use an approximate age limit : 35 years? average career duration? 2026 for stints starting in 2024 and after?
    * [ ] other stints: leverage start year of the following stint, if present. otherwise: average stint duration for this team? or for the considered player?


# ALTERNATIVE DATABASES
These are the alternative databases, which could potentially be used to check the completeness of ours, and/or complement it:
* **All.Rugby:** https://all.rugby/
  * Seems to include transfers; looks incomplete but worth exploring
  * They state explicitly that it's not possible to use their data like we want
* **Archie's Rugby Union Database:** https://www.archiesrugbyuniondatabase.com/
  * Commercial, doesn't work very well, and test-focused
* **ESPN Scrum:** http://stats.espnscrum.com/statsguru/rugby/stats/index.html
  * Seems to be the best, but does not work anymore, and no dump found online
  * But the focus seems to be on international matches: "Our unrivalled record of international rugby, produced by statistician Stuart Farmer, includes every Test match ever played plus individual records for every player and thanks to the powerful Statsguru tool you are now able to analyse this wealth of information like never before."
  * Alt URL: https://www.espn.com/rugby/
* **It's Rugby:** https://www.itsrugby.co.uk/
  * Seems very good, but commercial
  * No legal notice on the website, though
  * Maybe we could ask them the authorization to retrieve their publicly accessible data?
  * Seems to have been (partially) scrapped here: https://www.kaggle.com/datasets/patricknaylor/its-rugby-player-data
* **Pick & Go:** https://www.lassen.co.nz/pickandgo.php
  * Only international matches (and Super Rugby), commercial access
* **Rugby Database:** https://www.rugbydatabase.co.nz/
  * Incomplete, but free access (focus on NZ though?)
  * But the info is incorrect for the few cases I checked (no Castres for Dupont, and he starts in 2020 instead of 2017 at Toulouse...)
* **RugbyPass:** https://www.rugbypass.com/
  * Seems very basic, no career steps
* **RugbyStats.com:** http://www.rugbydata.com/
  * This one seems dead
* **StatBunker's Rugby Stats:** 
  * Seems good enough, covers the major competitions
  * They also have the referees, maybe there's something to do with that...
  * Not up to date for certain competitions (ProD2 stops in 2022), seems English-oriented
  * No explicit info about data rights on the website
  * Do not see any contact info either
  * CEO: https://www.linkedin.com/in/stephen-mccormack-5929a02b/
  * LinkedIn: https://www.linkedin.com/in/statbunker-live-stats-52a016a6/?originalSubdomain=uk
  * Twitter: https://x.com/Statbunker
  * Site contact form: https://rugby.statbunker.com/usual/Feedback
  https://rugby.statbunker.com/players/getPlayerHistory?player_id=8586
* **Ultimate Rugby:** https://www.ultimaterugby.com
  * Not great, seems like a copy of WP data, eg. https://www.ultimaterugby.com/antoine-dupont
* **RugbyPy** / **Rugbydata**
  * https://github.com/seanyboi/rugbypy
  * https://github.com/seanyboi/rugbydata
  * This repo seems to be open source, could be integrated into RugbyScope (or interconnected with it)
