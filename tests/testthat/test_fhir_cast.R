
testthat::test_that(
	"fhir_cast produces correct output",{
		expect_snapshot_value({
			bundles <- fhir_unserialize(example_bundles3)
			d <- fhir_crack(
				bundles,
				design = fhir_table_description(
					resource = "Patient",
					brackets = c("[", "]")
				),
				verbose = 0)
			fhir_cast(d,brackets = c("[", "]"), sep = ":::", verbose = 0)
		},
		style = "json2"
		)
	}
)


testthat::test_that("fhir_cast finds indices after the first row", {
	brackets <- c("[", "]")
	sep <- ":::"
	bundle <- fhir_bundle_xml(xml2::read_xml('
		<Bundle xmlns="http://hl7.org/fhir">
			<type value="searchset"/>
			<entry><resource><Patient><id value="p1"/></Patient></resource></entry>
			<entry>
				<resource>
					<Patient>
						<id value="p2"/>
						<name><given value="Jane"/><given value="June"/></name>
					</Patient>
				</resource>
			</entry>
		</Bundle>
	'))
	bundles <- fhir_bundle_list(list(bundle))
	cols <- c("name.given" = "name/given")
	compact <- fhir_crack(bundles, fhir_table_description(
		"Patient", cols = cols, brackets = brackets, sep = sep
	), verbose = 0)
	wide <- fhir_crack(bundles, fhir_table_description(
		"Patient", cols = cols, brackets = brackets, format = "wide"
	), verbose = 0)

	expect_equal(fhir_cast(compact, brackets, sep, verbose = 0), wide)
	expect_error(
		fhir_cast(compact, c("<", ">"), sep, verbose = 0),
		"Cannot find ids with the specified brackets in the table.",
		fixed = TRUE
	)
})


testthat::test_that(
	"fhir_cast and crack to wide are identical",{
		#real data
		bundles <- fhir_unserialize(patient_bundles)
		d <- fhir_crack(
			bundles,
			design = fhir_table_description(
				resource = "Patient",
				brackets = c("[", "]")
			),
			data.table = T,
			verbose = 0)

		d2 <- fhir_crack(
			bundles,
			design = fhir_table_description(
				resource = "Patient",
				brackets = c("[", "]"),
				format = "wide"
			),
			data.table = T,
			verbose = 0)

		d3 <- fhir_cast(d,brackets = c("[", "]"), sep = ":::", verbose = 0)

		data.table::setcolorder(d3, neworder = names(d2))
		expect_equal(d2, d3)

		#example data
		bundles <- fhir_unserialize(patient_bundles)
		d <- fhir_crack(
			bundles,
			design = fhir_table_description(
				resource = "Patient",
				brackets = c("[", "]")
			),
			data.table = T,
			verbose = 0)

		d2 <- fhir_crack(
			bundles,
			design = fhir_table_description(
				resource = "Patient",
				brackets = c("[", "]"),
				format = "wide"
			),
			data.table = T,
			verbose = 0)

		d3 <- fhir_cast(d,brackets = c("[", "]"), sep = ":::", verbose = 0)

		data.table::setcolorder(d3, neworder = names(d2))
		expect_equal(d2, d3)
	}
)
