# The facts that the text of the pages states about the data, checked against the
# data, so that the text follows them when they change. Each test finds its sentence
# by a pattern (see sentence()), and fails, saying so, if it has been reworded

testthat::local_edition(3)

# The codes of the member states named (in Hungarian) in `names`
country_codes <- function(names) {
  table <- project_code()$CountryTable
  codes <- table$geo[match(names, table$name)]
  if (anyNA(codes)) stop("Countries not in countries.csv: ", toString(names[is.na(codes)]))
  codes
}

# The names in a list as "A, B és C"
listed <- function(text) strsplit(text, ", | és ")[[1]]

# For each country and year of Eurostat's snapshot, whether it has data of main groups
# (`main`) and of subgroups (`sub`)
reporting <- function() cached("reporting", {
  eurostat_raw()[cofog != "TOTAL", .(main = any(!is.na(value[nchar(cofog) == 4])),
                                     sub = any(!is.na(value[nchar(cofog) == 6]))),
                 by = .(geo, year)]
})

test_that("fuggelek.qmd names the countries that published only their main groups", {
  m <- sentence(page_text("fuggelek.qmd"), paste0(
    "COFOG-kategóriát: (.+?) (\\d{4}) és (\\d{4}) között csak a főcsoportokat jelentette, ",
    "(.+?) kivételével a többi felsorolt országra ez még (\\d{4})-ben is igaz volt, ",
    "továbbá (\\S+) (\\d{4}) előtt egyáltalán nem jelentett adatot \\(de utána már az alcsoportokat is\\)"
  ), "on the countries that published only their main groups")
  countries <- country_codes(listed(m[1]))
  years <- seq(as.integer(m[2]), as.integer(m[3]))
  exceptions <- country_codes(listed(m[4]))
  later <- as.integer(m[5])
  silent <- country_codes(m[6])
  since <- as.integer(m[7])
  r <- reporting()
  only_main <- r[main & !sub]
  for (y in years) expect_setequal(only_main[year == y, geo], countries)
  expect_setequal(only_main[year == later, geo], setdiff(countries, exceptions))
  expect_setequal(unique(only_main$year), c(years, later))
  # And the one that published nothing before a year, but even its subgroups since
  expect_setequal(r[!main & !sub, unique(geo)], silent)
  expect_identical(r[geo == silent & (main | sub), min(year)], since)
  expect_true(all(r[geo == silent & year >= since, main & sub]))
  # So every other country-year has its main groups, and after those years its
  # subgroups too
  publishing <- r[!(geo == silent & year < since)]
  expect_true(all(publishing$main))
  expect_true(all(publishing[year > later, sub]))
})

test_that("fuggelek.qmd tells which years the budgets' documents cover, and from where", {
  text <- page_text("fuggelek.qmd")
  m <- sentence(text, "a szükséges táblák (\\d{4})-től voltak fellelhetőek, (\\d{4}) kivételével",
                "on the years of the tables")
  first <- as.integer(m[1])
  gap <- as.integer(m[2])
  cash <- raw_data()[geo == "HU" & type != "actual_cofog"]
  closing <- unique(snapshot("HunData")[doc_type == "Zarszamadas", doc_year])
  expect_identical(min(cash$year), first)
  expect_identical(min(closing), first)
  expect_false(gap %in% closing)
  expect_false(gap %in% cash[type == "original_plan", year])
  # But its actual spending is there, from the next year's closing accounts
  sentence(text, sprintf("a %d-es teljesítés azért szerepel mégis, mert az benne volt a %d-as zárszámadásban",
                         gap, gap + 1), "on the actual spending of the missing year")
  expect_true(gap %in% cash[type == "actual", year])
  expect_identical(hungarian_sources()[year == gap, doc_year], gap + 1L)
  m <- sentence(text, "A kivétel csak a (\\d{4}) és (\\d{4}) volt, hiszen ezekre az évekre még nincs zárszámadás",
                "on the years taken from the budget bills")
  expect_setequal(as.integer(m), hungarian_sources()[doc_type == "Tervezet", year])
  expect_false(any(as.integer(m) %in% closing))
  m <- sentence(text, "ez pár esetben az (F[0-9]{2}\\.[a-z]) csoportnál fordult elő",
                "on the missing values")
  expect_identical(unique(hungarian_expected()[is.na(source_value), huncode]), m[1])
})

test_that("fuggelek.qmd describes Eurostat's tables as data_prepare.R takes them", {
  text <- page_text("fuggelek.qmd")
  m <- sentence(text, "gov_10a_exp\\]\\([^)]*\\) táblája volt \\(kormányzati szektor, (\\w+), összes kormányzati kiadás elem, (\\w+)\\)",
                "on the accrual-based data")
  es <- snapshot("ESData")
  expect_identical(unique(es$sector), m[1])
  expect_identical(unique(es$na_item), m[2])
  m <- sentence(text, "prc_hicp_aind\\]\\([^)]*\\) tábla, minden elem, (\\w+), (\\d{4}) bázisú index, (\\w+)\\)",
                "on the consumer price index")
  infl <- snapshot("InflData")
  expect_identical(unique(infl$coicop), m[1])
  expect_identical(unique(infl$unit), m[3])
  base <- infl[as.integer(year(time)) == as.integer(m[2]) & !is.na(values), values]
  expect_length(base, length(member_states()))
  expect_equal(base, rep(100, length(base)), tolerance = 1e-9)
  m <- sentence(text, "termék, (\\w+), nemzeti valutában mért (\\d{4}) bázisú implicit árindex, (PD(\\d{2})_NAC)\\)",
                "on the GDP deflator")
  nama <- snapshot("NAMA10Data")
  expect_identical(m[1], "B1GQ")
  expect_identical(substr(m[2], 3, 4), m[4])
  base <- nama[unit == m[3] & as.integer(year(time)) == as.integer(m[2]) & !is.na(values), values]
  expect_gt(length(base), 0)
  expect_equal(base, rep(100, length(base)), tolerance = 1e-9)
  m <- sentence(text, "B1GQ helyett (\\w+)-mal", "on the deflator of the government's consumption")
  expect_true(m[1] %in% nama$na_item)
  m <- sentence(text, "piaci áron vett bruttó hazai termék, (\\w+), folyó áras nemzeti valutában, (\\w+)\\)",
                "on the GDP")
  expect_identical(m[1], "B1GQ")
  expect_true(m[2] %in% nama[na_item == m[1], unit])
  # The budget's forecasts of the GDP are in whole billions of forints
  sentence(text, "egész milliárd forintra voltak megadva", "on the precision of the GDP's forecasts")
  forecast <- unique(raw_data()[geo == "HU" & is.na(gdpEUR), gdp])
  expect_gt(length(forecast), 0)
  expect_true(all(forecast %% 1000 == 0))
})

test_that("fuggelek.qmd describes the pairing of the classifications as it is", {
  text <- page_text("fuggelek.qmd")
  bridge <- project_csv("BridgeData.csv")
  aggregates <- project_code()$aggregates
  sentence(text, "az egyetlen kivétel az államadósság, ami a COFOG-ban csoport, a magyar besorolásban főcsoport",
           "on the pair across levels")
  across <- bridge[(nchar(cofog) == 4) != (nchar(huncode) == 3)]
  expect_identical(nrow(across), 1L)
  expect_match(snapshot("HunData")[huncode == across$huncode, hunname][1], "[Áá]llamadósság")
  m <- sentence(text, "ilyen módon a (GF[0-9]{4}) csoportnak felel meg", "on F01.f.5")
  expect_true(m[1] %in% aggregates[["F01.f"]])
  m <- sentence(text, "a tábla szerint a (GF[0-9]{4})-nak nincsen magyar megfelelője", "on GF0903")
  expect_false(m[1] %in% c(bridge$cofog, names(aggregates), unlist(aggregates)))
  # Still, "there are amounts on this row, though very small", and the two kinds of
  # education are paired
  hu <- dcast(raw_data()[geo == "HU" & type == "actual_cofog" & cofog %in% c("GF09", m[1]),
                         .(year, cofog, value)], year ~ cofog, value.var = "value")
  expect_true(any(hu[[m[1]]] != 0))
  expect_true(all(abs(hu[[m[1]]]) < 0.01 * hu$GF09))
  expect_identical(bridge[cofog == "GF09", huncode], "F04")
  expect_match(snapshot("HunData")[huncode == "F04", hunname][1], "[Oo]ktatás")
  sentence(text, "a megjelentetett név a hazai volt", "on the names")
})

test_that("fuggelek.qmd lists the groups' members as countries.csv has them", {
  sentence(page_text("fuggelek.qmd"), "az EU15 \\(sem\\) tartalmazza az Egyesült Királyságot",
           "on the United Kingdom")
  expect_false(any(c("UK", "GB") %in% unlist(country_groups())))
  m <- sentence(page_text("kiadas.qmd"), paste0(
    "az egész Európai Uniót \\((\\w+)\\), a régi nyugati tagállamokat \\((\\w+)\\), ",
    "az újonnan csatlakozott keletieket \\((\\w+)\\) és a visegrádi négyeket \\((\\w+)\\)"
  ), "on the groups of countries")
  expect_setequal(m, group_codes())
})

test_that("index.qmd tells the years of the data as they are", {
  m <- sentence(page_text("index.qmd"),
                "A most felhasznált adatok (\\d{4})-től, illetve, bizonyos esetekben, (\\d{4})-től érhetőek el, egészen (\\d{4})-ig",
                "on the years of the data")
  rd <- raw_data()
  expect_identical(min(rd[geo == "HU" & type != "actual_cofog", year]), as.integer(m[1]))
  expect_identical(min(rd$year), as.integer(m[2]))
  expect_identical(max(rd$year), as.integer(m[3]))
})

test_that("the pages quote the same prices of bread, and calculate with them right", {
  index <- sentence(page_text("index.qmd"),
                    "\\((\\d{4})-ben (\\d+) forint volt átlagosan egy kilogramm fehér kenyér, (\\d{4})-ben (\\d+) forint\\)",
                    "on the bread in index.qmd")
  kiadas <- sentence(page_text("kiadas.qmd"), paste0(
    "fehér kenyér\\]\\([^)]*\\) kilogrammja (\\d+) forint volt átlagosan (\\d{4})-ben, valamint, hogy (\\d+) forint (\\d{4})-ben",
    ".*?\\$(\\d+)/(\\d+) = (\\d+),\\\\!(\\d+)\\$"
  ), "on the bread in kiadas.qmd")
  fuggelek <- sentence(page_text("fuggelek.qmd"), paste0(
    "a fehér kenyér kilogrammja (\\d+) forint volt átlagosan (\\d{4})-ben és (\\d+) forint (\\d{4})-ben, ",
    "így e kenyeres adat alapján a változószám \\$(\\d+)/(\\d+) = (\\d+),\\\\!(\\d+)\\$, ",
    "ez lesz ugyanis egyenértékű kenyérben: 1 (\\d{4})-ös forintból ugyanannyi kenyeret tudunk venni, ",
    "mint (\\d+),(\\d+) (\\d{4})-ös forintból"
  ), "on the bread in fuggelek.qmd")
  expect_identical(index[1], kiadas[2])
  expect_identical(index[2], kiadas[1])
  expect_identical(index[3], kiadas[4])
  expect_identical(index[4], kiadas[3])
  expect_identical(kiadas[5], kiadas[3])
  expect_identical(kiadas[6], kiadas[1])
  expect_equal(as.numeric(paste0(kiadas[7], ".", kiadas[8])),
               round(as.numeric(kiadas[3]) / as.numeric(kiadas[1]), nchar(kiadas[8])))
  # fuggelek.qmd names the later year first, and then says the ratio in words too,
  # from a forint of the earlier year to forints of the later one
  expect_identical(fuggelek[1:4], kiadas[c(3, 4, 1, 2)])
  expect_identical(fuggelek[5:8], kiadas[5:8])
  expect_identical(fuggelek[9:12], kiadas[c(2, 7, 8, 4)])
  # fuggelek.qmd goes on to calculate with these prices of bread, and with the prices
  # of oil that it quotes after them: each formula as the page writes it, with its
  # result whole or to one decimal (as 4,\!9, or 4,9 in the prose)
  text <- page_text("fuggelek.qmd")
  years <- fuggelek[c(4, 2)]
  number <- function(x, mark = ",\\!") {
    ifelse(x == round(x), sprintf("%.0f", x), sub(".", mark, sprintf("%.1f", x), fixed = TRUE))
  }
  oil <- sentence(text, paste0(
    "az étolaj litere (\\d{4})-ben átlagosan (\\d+) forint volt, (\\d{4})-ben (\\d+), ",
    "ezzel tehát a váltószám már nem (\\d+,\\d+), hanem mindössze \\$([^$]+)\\$"
  ), "on the oil in fuggelek.qmd")
  earlier <- as.integer(c(fuggelek[3], oil[2]))
  later <- as.integer(c(fuggelek[1], oil[4]))
  expect_identical(oil[c(1, 3)], years)
  expect_identical(oil[5], number(later[1] / earlier[1], ","))
  expect_identical(oil[6], sprintf("%d/%d = %s", later[2], earlier[2], number(later[2] / earlier[2])))
  m <- sentence(text, "az így kapott arányokat \\((\\d+,\\d+) és (\\d+,\\d+) stb\\.\\)",
                "on the ratios of the prices in fuggelek.qmd")
  expect_identical(m, number(later / earlier, ","))
  # The ratio of the prices' simple averages, which depends on their units: oil's per
  # liter, or per hectoliter
  m <- sentence(text, paste0(
    "a (\\d+) és a (\\d+) \\(ezek ugye a (\\d{4})-ös árak a kenyérre és az étolajra\\) könnyen átlagolható: ",
    "\\$([^$]+)\\$\\. Ugyanez (\\d{4})-ben \\$([^$]+)\\$, így az árszínvonal, legalábbis e két termék ",
    "vonatkozásában, \\$([^$]+)\\$.*?a (\\d+) ugyanis nem forint, hanem forint/kilogramm, ",
    "a (\\d+) pedig nem forint, hanem forint/liter"
  ), "on the averages of the prices in fuggelek.qmd")
  mean_of <- function(prices) sprintf("\\frac{%s}{2}", paste(prices, collapse = " + "))
  expect_identical(as.integer(m[c(1:2, 8:9)]), c(earlier, earlier))
  expect_identical(m[c(3, 5)], years)
  expect_identical(m[4], paste(mean_of(earlier), "=", number(mean(earlier))))
  expect_identical(m[6], paste(mean_of(later), "=", number(mean(later))))
  expect_identical(m[7], sprintf("%s/%s = %s", number(mean(later)), number(mean(earlier)),
                                 number(mean(later) / mean(earlier))))
  hectoliter <- function(prices) c(prices[1], 100L * prices[2])
  m <- sentence(text, paste0(
    "hanem hektoliterre adták volna meg, akkor az árszínvonal-változás \\$([^$]+)\\$",
    ".*?ott az eredmény nem változna a hektoliterben méréstől: \\$([^$]+)\\$ ugyanannyi, mint \\$([^$]+)\\$"
  ), "on the prices per hectoliter in fuggelek.qmd")
  expect_identical(m[1], sprintf("\\frac{%s}{%s} = %s", mean_of(hectoliter(later)), mean_of(hectoliter(earlier)),
                                 number(mean(hectoliter(later)) / mean(hectoliter(earlier)))))
  expect_identical(m[2:3], c(sprintf("%d/%d", hectoliter(later)[2], hectoliter(earlier)[2]),
                             sprintf("%d/%d", later[2], earlier[2])))
  # Its basket of bread and oil: its value in each year, and their ratio
  basket <- sentence(text, paste0(
    "kenyérből vegyünk (\\d+) kilogrammot, étolajból (\\d+) litert, akkor ennek az ára -- (\\d{4})-ben! -- ",
    "\\$([^$]+)\\$ forint, .*?Nézzük meg ugyanezt (\\d{4})-ben: \\$([^$]+)\\$, ",
    "így ezzel a módszerrel azt kapjuk, hogy az árszínvonal \\$([^$]+)\\$"
  ), "on the basket in fuggelek.qmd")
  amounts <- as.integer(basket[1:2])
  value <- c(sum(amounts * earlier), sum(amounts * later))
  ratio <- number(value[2] / value[1])
  at <- function(prices) paste(sprintf("%d \\cdot %d", amounts, prices), collapse = " + ")
  weights <- sprintf("%d \\cdot %d", amounts, earlier)
  ratios <- sprintf("\\frac{%d}{%d}", later, earlier)
  aggregate <- sprintf("\\frac{%s}{%s}", at(later), at(earlier))
  average <- sprintf("\\frac{%s}{%s}", paste(weights, "\\cdot", ratios, collapse = " + "), at(earlier))
  expect_identical(basket[c(3, 5)], years)
  expect_identical(basket[4], sprintf("%s = %d", at(earlier), value[1]))
  expect_identical(basket[6], sprintf("%s = %d", at(later), value[2]))
  expect_identical(basket[7], sprintf("%d/%d = %s", value[2], value[1], ratio))
  # The footnote on the basket, which writes its ratio as an average of the prices'
  note <- sentence(text, paste0(
    "Jegyezzük meg, hogy a (\\d+) -- és hasonlóan a (\\d+) -- kiszámítása nem átlagolás volt\\. ",
    "Elsőre tűnhet úgy mintha a (\\d+)-n[ae]k és a (\\d+)-n[ae]k vettük volna (\\d+) és (\\d+) súlyokkal ",
    ".*?Viszont a kapott végeredmény átírható így: \\$([^$]+)\\$",
    ".*?Statisztikai nyelven az előbbit \\(\\$([^$]+)\\$\\) az index ún\\. aggregát-formájának, ",
    "az utóbbit \\(\\$([^$]+)\\$, vagyis a \\$([^$]+)\\$ és \\$([^$]+)\\$ számok \\$([^$]+)\\$ és \\$([^$]+)\\$ súlyokkal"
  ), "on the footnote on the basket in fuggelek.qmd")
  expect_identical(as.integer(note[1:6]), c(value, earlier, amounts))
  expect_identical(note[7], paste(aggregate, "=", average, "=", ratio))
  expect_identical(note[8:13], c(aggregate, average, ratios, weights))
  # Why the simple average is wrong: it weighs the two prices alike, not by the
  # amounts of the basket
  m <- sentence(text, paste0(
    "a (\\d+) és a (\\d+) kiátlagolását azon az alapon is megkérdőjelezhetnénk",
    ".*?Ezért tegyünk bele (\\d+) kilogramm kenyeret, de csak (\\d+) liter étolajat"
  ), "on the weights of the prices in fuggelek.qmd")
  expect_identical(as.integer(m), c(earlier, amounts))
  # And the basket's price index, once more
  m <- sentence(text, paste0(
    "a korábban példaként hozott (\\d+) kilogramm kenyér és a (\\d+) liter étolaj ",
    "épp a fogyasztott mennyiség volt\\): \\$([^$]+)\\$"
  ), "on the price index of the basket in fuggelek.qmd")
  expect_identical(as.integer(m[1:2]), amounts)
  expect_identical(m[3], aggregate)
})

test_that("kiadas.qmd names the years that the data have", {
  text <- page_text("kiadas.qmd")
  m <- sentence(text, "az átszámítás (\\d{4})-ös forintra történt", "on the year of the real values")
  expect_identical(as.integer(m[1]), deflator_base_year())
  m <- sentence(text, "sajnos (\\d{4})-ra és (\\d{4})-re nem érhető el",
                "on the years without the deflator of the government's consumption")
  hu <- unique(raw_data()[geo == "HU", .(year, deflatorP3S13)])
  expect_setequal(hu[is.na(deflatorP3S13), year], as.integer(m))
})
