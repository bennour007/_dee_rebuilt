# The DEE hierarchy, as wired in the authors' workbook (V4, sheet "database").
# Everything else in the pipeline reads the structure from here.

pillars <- data.frame(
  code  = c("openness","competition","security","literacy","privacy","rights",
            "networking","matchmaking","finance","absorption","startup","scaleup"),
  name  = c("Digital Openness","Digital Competition","Digital Security","Digital Literacy",
            "Digital Privacy","Digital Rights","Networking","Matchmaking","Financial Facilitation",
            "Digital Absorption","Digital Startup Support","Digital Scaleup Support"),
  sub   = rep(c("DTI","DUC","DMSP","DTE"), each = 3))

# 64 indicators: which of the 90 sub-indicators feed each one
ind_sub <- c(as.list(1:12), list(13:14), as.list(15:24), list(25:27), as.list(28:31), list(32:33),
             list(34:35), list(36), list(37:38), list(39:40), list(41), list(42:43), list(44), list(45:46),
             list(47:48), as.list(49:51), list(52:53), list(54), list(55), list(56:57),
             as.list(58:60), list(61:62), list(63:64), list(65:66), list(67), list(68:69), list(70:71),
             list(72:73), list(74:75), list(76:77), list(78:79), list(80:81), list(82:83),
             list(84:85), list(86), list(87:88), list(89:90))
stopifnot(length(ind_sub) == 64, all(sort(unlist(ind_sub)) == 1:90))

# 24 variables: digital side first, entrepreneurship side second, in pillar order.
# The three supporting-agent variables average four agent groups, not indicators.
var_ind <- list(
  openness_inf = 3:4,    openness_inst = 1:2,
  competition_inf = 8:9, competition_inst = 5:7,
  security_inf = 12,     security_inst = 10:11,
  literacy_user = 13,    literacy_inst = 14:16,
  privacy_user = 17,     privacy_inst = 18:21,
  rights_user = 22:23,   rights_inst = 24,
  networking_user = 25:27,  networking_agent = 28:29,
  matchmaking_user = 30:31, matchmaking_agent = 32:33,
  finance_user = 34:36,     finance_agent = 37,
  absorption_inf = 38,   absorption_agent = list(39:40, 41:43, 44, 45),
  startup_inf = 46:48,   startup_agent = list(49:50, 51:52, 53, 54),
  scaleup_inf = 55:58,   scaleup_agent = list(59:60, 61:62, 63, 64))
stopifnot(length(var_ind) == 24, all(sort(unlist(var_ind)) == 1:64))
