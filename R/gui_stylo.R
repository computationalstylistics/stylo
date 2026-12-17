




make_reporter = function(session = NULL) {

	if (!is.null(session)) {
		function(msg, type = "message") {
			showNotification(msg, type = type, duration = 3)
		}
	} else {
		function(msg, type = "message") {
			message(sprintf("[%s] %s", type, msg))
		}
	}
}





#############################################################
#
# the GUI module for LANGUAGE
#
#############################################################

language_ui = function(id, config) {
	ns = NS(id)

	tagList(
		#tags$h4("Input"),
		helpText("A few simple tokenizers are listed below. Pick 'Generic' for any language that is not listed. Please make sure your texts are in Unicode.", tags$a("(Read more)", href = "https://computationalstylistics.github.io/blog/stylo_and_languages/", target = "_blank")),

		selectInput(
			ns("corpus_lang"),
			label = "Language",
			choices = c(
				"Generic tokenizer" = "Other",
				"English" = "English",
				"English (contractions kept)" = "English.contr",
				"English (all kept)" = "English.all",
				"Latin" = "Latin",
				"Latin (u/v normalized)" = "Latin.corr",
				"Polish" = "Polish",
				"French" = "French",
				"German" = "German",
				"Hungarian" = "Hungarian",
				"Italian" = "Italian",
				"Dutch" = "Dutch",
				"Spanish" = "Spanish",
				"Chinese/Japanese/Korean" = "CJK"
				),
			selected = config$corpus.lang
			),
		checkboxInput(
			ns("encoding_native"),
			"Use native encoding (non UTF-8)",
			value = config$encoding != "UTF-8"
		)
	)
}


language_server = function(id, config, reset_trigger) {
	moduleServer(id, function(input, output, session) {

		observeEvent(reset_trigger(), {
			updateSelectInput(session, "corpus_lang",
				selected = config$corpus.lang)
			updateCheckboxInput(session, "encoding_native",
				value = config$encoding != "UTF-8")
		})


		reactive({
			list(
			     corpus.lang = input$corpus_lang,

			     # convert back to original stylo convention
			     encoding = if (isTRUE(input$encoding_native)) {
				     "native.enc"
			     } else {
				     "UTF-8"
			     }
			)
		})
	})
}







#############################################################
#
# the GUI module for FEATURES
#
#############################################################

features_ui = function(id, config) {
	ns = NS(id)

	tagList(
		#tags$h4("Features"),
		helpText("Different text units can be used as countable features. Here, please choose between words or characters. Word 1-grams splits the text into single words, and turns them into frequencies: this is the most intuivive, entry-level solution. This said, why not explorig other features, say character 3-grams?"),


		fluidRow(
			 column(
				width = 7,
				radioButtons(
					ns("feat_type"), "Units",
					choices = c(
						"Words" = "w",
						"Characters" = "c"
						),
					selected = config$analyzed.features,
					inline = TRUE
					)
				),

			 column(
				width = 4,
				numericInput(
					ns("ngram_size"),
					"n-gram size:",
					value = config$ngram.size,
					min = 1
					)
				)
			 ),


		checkboxInput(
			ns("preserve_case"), "Preserve case",
			value = config$preserve.case
			),

		hr(),

		# --- MFW SETTINGS ---
		tags$h5("Most Frequent Words (MFW)"),

		fluidRow(
			 column(4,
				numericInput(ns("mfw_min"), "Min",
					value = config$mfw.min)
				),
			 column(4,
				numericInput(ns("mfw_max"), "Max",
					value = config$mfw.max)
				),
			 column(4,
				numericInput(ns("mfw_incr"), "Increment", 
					value = config$mfw.incr)
				)
			 ),

		hr(),

		# --- CULLING ---
		tags$h5("Culling"),

		fluidRow(
			 column(4,
				numericInput(ns("cull_min"), "Min",
					value = config$culling.min)
				),
			 column(4,
				numericInput(ns("cull_max"), "Max",
					value = config$culling.max)
				),
			 column(4,
				numericInput(ns("cull_incr"), "Increment",
					value = config$culling.incr)
				)
			 ),

		hr(),

		# --- VARIOUS ---
		tags$h5("Miscellaneous"),
		fluidRow(

			column(4,
			       numericInput(ns("start_at"), "Start at rank",
					value = config$start.at)
				),
			column(4,
				numericInput(ns("mfw_cutoff"), "List cutoff",
					value = config$mfw.list.cutoff)
			),
			column(3,
				checkboxInput(ns("delete_pronouns"), "Delete pronouns",
					value = config$delete.pronouns)
			)
		)
	)
}

features_server = function(id, config, reset_trigger) {
	moduleServer(id, function(input, output, session) {


		observeEvent(reset_trigger(), {
			updateRadioButtons(session, "feat_type",
				selected = config$analyzed.features)
			updateNumericInput(session, "ngram_size",
				value = config$ngram.size)
			updateCheckboxInput(session, "preserve_case",
				value = config$preserve.case)
			updateNumericInput(session, "mfw_min",
				value = config$mfw.min)
			updateNumericInput(session, "mfw_max",
				value = config$mfw.max)
			updateNumericInput(session, "mfw_incr",
				value = config$mfw.incr)
			updateNumericInput(session, "start_at",
				value = config$start.at)
			updateNumericInput(session, "cull_min",
				value = config$culling.min)
			updateNumericInput(session, "cull_max",
				value = config$culling.max)
			updateNumericInput(session, "cull_incr",
				value = config$culling.incr)
			updateNumericInput(session, "mfw_cutoff",
				value = config$mfw.list.cutoff)
			updateCheckboxInput(session, "delete_pronouns",
				value = config$delete.pronouns)
		})

		reactive({
			list(
			     analyzed.features = input$feat_type,
			     ngram.size = input$ngram_size,
			     preserve.case = input$preserve_case,
			     mfw.min = input$mfw_min,
			     mfw.max = input$mfw_max,
			     mfw.incr = input$mfw_incr,
			     start.at = input$start_at,
			     culling.min = input$cull_min,
			     culling.max = input$cull_max,
			     culling.incr = input$cull_incr,
			     mfw.list.cutoff = input$mfw_cutoff,
			     delete.pronouns = input$delete_pronouns
			)
		})
	})
}






#############################################################
#
# the GUI module for STATISTICS
#
#############################################################

statistics_ui = function(id, config) {
	ns = NS(id)

	tagList(
		#tags$h4("Statistics"),

		helpText("While lots of documentation on cluster analysis, PCA and MDS can be found online, both bootstrap consensus methods are introduced specifically to compare text similarities. See ", tags$a("here", href = "https://computationalstylistics.github.io/projects/bootstrap-networks/", target = "_blank"), "for a brief overview."),
		
		# --- Analysis type ---
		radioButtons(
			ns("analysis_type"), "Method",
			choices = c(
				"Hierarchical Cluster Analysis" = "CA",
				"Multidimensional Scaling (MDS)" = "MDS",
				"Principal Components Analysis (PCA)" = "PCA",
				"Bootstrap Consensus Tree (BCT)" = "BCT",
				"Bootstrap Consensus Network (BCN)" = "BCN"
				),
			selected = config$analysis.type
			),


		conditionalPanel(
			condition = sprintf("input['%s'] != 'PCA'", ns("analysis_type")),

			selectInput(
				ns("distance_measure"),
				label = "Distance",
				choices = c(
					"Classic Delta" = "delta",
					"Cosine Delta (Würzburg)" = "wurzburg",
					"Eder's Delta" = "eder",
					"Eder's Simple" = "simple",
					"Entropy" = "entropy",
					"Manhattan" = "manhattan",
					"Canberra" = "canberra",
					"Euclidean" = "euclidean",
					"Cosine" = "cosine",
					"Min-Max" = "minmax"
					),
				selected = config$distance.measure
			)
		),

		conditionalPanel(
			condition = sprintf("input['%s'] == 'PCA'", ns("analysis_type")),

			checkboxInput(
				ns("pca_scaling"), "Scale the features",
				value = config$pca_scaling
				)
			),

		conditionalPanel(
			condition = sprintf("input['%s'] == 'BCT'", ns("analysis_type")),
			numericInput(
				ns("consensus_strength"),
				"Consensus strength",
				value = config$consensus.strength,
				min = 0, max = 1, step = 0.1
				)
			),

		conditionalPanel(
			condition = sprintf("input['%s'] == 'BCN'", ns("analysis_type")),

			helpText("Interactive preview on screen requires the package 'networkD3' to be installed."),
			checkboxInput(
				ns("network_preview"), "Interactive preview",
				value = config$network_preview
				)
			),

		#hr(),

		# --- Distance ---
		#tags$h5("Distance measure"),



	)
}


statistics_server = function(id, config, reset_trigger) {
	moduleServer(id, function(input, output, session) {


		observeEvent(reset_trigger(), {
			updateRadioButtons(session, "analysis_type",
				selected = config$analysis.type)
			updateNumericInput(session, "consensus_strength",
				value = config$consensus.strength)
			updateSelectInput(session, "distance_measure",
				selected = config$distance.measure)
			updateCheckboxInput(session, "pca_scaling",
				value = config$pca_scaling)
			updateCheckboxInput(session, "network_preview",
				value = config$network_preview)
			})


		reactive({
			list(
			     analysis.type = input$analysis_type,
			     consensus.strength = input$consensus_strength,
			     distance.measure = input$distance_measure,
			     pca_scaling = input$pca_scaling,
			     network_preview = input$network_preview
			)
		})
	})
}






#############################################################
#
# the GUI module for SAMPLING
#
#############################################################

sampling_ui = function(id, config) {
	ns = NS(id)

	tagList(
		#tags$h4("Sampling"),

		radioButtons(
			ns("sampling_mode"), NULL,
			choices = c(
				"No sampling" = "no.sampling",
				"Normal sampling" = "normal.sampling",
				"Random sampling" = "random.sampling"),
			selected = config$sampling
			),

		# --- Sample size (normal + random) ---
		conditionalPanel(
			condition = sprintf(
				"input['%s'] == 'normal.sampling' || input['%s'] == 'random.sampling'",
				ns("sampling_mode"), ns("sampling_mode")
				),
			numericInput(
				ns("sample_size"),
				"Sample size",
				value = config$sample.size,
				min = 1
			)
		),

		# --- Number of samples (random only) ---
		conditionalPanel(
			condition = sprintf(
				"input['%s'] == 'random.sampling'",
				ns("sampling_mode")
				),
			numericInput(
				ns("num_samples"),
				"Number of random samples",
				value = config$number.of.samples,
				min = 1
			)
		)
	)
}


sampling_server = function(id, config, reset_trigger) {
	moduleServer(id, function(input, output, session) {

		observeEvent(reset_trigger(), {
			updateRadioButtons(session, "sampling_mode",
				selected = config$sampling)
			updateNumericInput(session, "sample_size",
				value = config$sample.size)
			updateNumericInput(session, "num_samples",
				value = config$number.of.samples)
		})

		reactive({
			list(
			     sampling = input$sampling_mode,
			     sample.size = input$sample_size,
			     number.of.samples = input$num_samples
			)
		})
	})
}






#############################################################
#
# the GUI module for OUTPUT
#
#############################################################

output_ui = function(id, config) {
	ns = NS(id)

	tagList(
		#tags$h4("Output"),

		# --- GLOBAL APPEARANCE ---
		tags$h5("Appearance"),

		radioButtons(
			ns("colors"), "Color mode:",
			choices = c(
				"Color (original)" = "colors",
				"Color (modern)" = "colors_gdoc",
				"Grayscale" = "greyscale",
				"Black & White" = "black"
				),
			selected = config$colors.on.graphs,
			inline = TRUE
			),

		checkboxInput(
			ns("titles"),
			"Show title/subtitle on plots",
			value = config$titles.on.graphs
			),

		hr(),

		# --- EXPORT ---
		tags$h5("Export"),

		checkboxInput(
			ns("save_plot"),
			"Save plots to file",
			value = FALSE
			),

		conditionalPanel(
			condition = sprintf("input['%s']", 
					    ns("save_plot")),
			selectInput(
				ns("file_format"),
				"File format",
				choices = c("png", "jpg", "pdf", "svg"),
				selected = "png"
				),

			fluidRow(
				column(4,
				       numericInput(ns("plot_height"), "Height",
					value = config$plot.custom.height)
				       ),
				column(4,
				       numericInput(ns("plot_width"), "Width",
					value = config$plot.custom.width)
				       ),
				column(4,
				       numericInput(ns("font_size"), "Font size",
				value = config$plot.font.size)
					)
				),

				numericInput(
					ns("line_thickness"),
					"Line thickness",
					value = config$plot.line.thickness
				 )
				 ),

		hr(),

		# --- CONTENT ---
		tags$h5("Plot content"),

		radioButtons(
			ns("text_mode"), "Labels / points:",
			choices = c(
				"Labels" = "labels",
				"Points" = "points",
				"Both" = "both"
				),
			selected = config$text.id.on.graphs,
			inline = TRUE
			),
		fluidRow(
			column(6,
			       numericInput(ns("margins"), "Margins",
					value = config$add.to.margins)
			       ),
			column(6,
			       numericInput(ns("label_offset"), "Label offset",
				value = config$label.offset)
			)
			),

		tags$h5("PCA / MDS style"),

		radioButtons(
			ns("pca_flavour"), NULL,
			choices = c(
				"Classic" = "classic",
				"Loadings" = "loadings",
				"Technical" = "technical",
				"Symbols" = "symbols"
				),
			selected = config$pca.visual.flavour
			),

		hr(),

		# --- ADDITIONAL ---
		tags$h5("Additional options"),

		checkboxInput(
			ns("horizontal"),
			"Horizontal dendrogram",
			value = config$dendrogram.layout.horizontal
			),
	)
}


output_server = function(id, config, reset_trigger) {
	moduleServer(id, function(input, output, session) {


		observeEvent(reset_trigger(), {
			updateRadioButtons(session, "colors",
				selected = config$colors.on.graphs)
			updateCheckboxInput(session, "titles",
				value = config$titles.on.graphs)
			updateCheckboxInput(session, "save_plot",
				value = FALSE)
			updateSelectInput(session, "file_format",
				selected = "png")
			updateNumericInput(session, "plot_height",
				value = config$plot.custom.height)
			updateNumericInput(session, "plot_width",
				value = config$plot.custom.width)
			updateNumericInput(session, "font_size",
				value = config$plot.font.size)
			updateNumericInput(session, "line_thickness",
				value = config$plot.line.thickness)
			updateRadioButtons(session, "text_mode",
				selected = config$text.id.on.graphs)
			updateNumericInput(session, "margins",
				value = config$add.to.margins)
			updateNumericInput(session, "label_offset",
				value = config$label.offset)
			updateRadioButtons(session, "pca_flavour",
				selected = config$pca.visual.flavour)
			updateCheckboxInput(session, "horizontal",
				value = config$dendrogram.layout.horizontal)
			})


		reactive({

			# map format -> original flags
			write_flags = list(
				write.pdf.file = FALSE,
				write.jpg.file = FALSE,
				write.png.file = FALSE,
				write.svg.file = FALSE
			)

			if (isTRUE(input$save_plot)) {
				fmt = input$file_format
				write_flags[[paste0("write.", fmt, ".file")]] <- TRUE
			}

			c(
			  list(
			       colors.on.graphs = input$colors,
			       titles.on.graphs = input$titles,
			       plot.custom.height = input$plot_height,
			       plot.custom.width = input$plot_width,
			       plot.font.size = input$font_size,
			       plot.line.thickness = input$line_thickness,
			       text.id.on.graphs = input$text_mode,
			       add.to.margins = input$margins,
			       label.offset = input$label_offset,
			       pca.visual.flavour = input$pca_flavour,
			       dendrogram.layout.horizontal = input$horizontal
			       ),
			  write_flags
			)
		})
	})
}




#############################################################
#
# the GUI module for WORKSPACE
#
#############################################################

workspace_ui = function(id, config) {
	ns = NS(id)

	tagList(
		#tags$h4("Workspace"),

		# --- Loading existing files ---
		checkboxInput(
			      ns("reuse_existing_frequencies"),
			      "Use existing frequencies",
			      value = config$use.existing.freq.tables
			      ),
		conditionalPanel(
				 condition = sprintf(
						     "input['%s'] === true",
						     ns("reuse_existing_frequencies")
						     ),
				 textInput(
					   ns("reuse_freqs_filename"),
					   NULL,
					   value = config$reuse_freqs_filename %||% "",
					   placeholder = "coming_soon.txt",
					   width = "100%"
					   ),
				 ),
		checkboxInput(
			      ns("reuse_existing_features"),
			      "Use existing features",
			      value = config$use.existing.wordlist
			      ),
		conditionalPanel(
				 condition = sprintf(
						     "input['%s'] === true",
						     ns("reuse_existing_features")
						     ),
				 textInput(
					   ns("reuse_features_filename"),
					   NULL,
					   value = config$reuse_features_filename %||% "",
					   placeholder = "coming_soon.txt",
					   width = "100%"
					   ),
				 ),



		# --- File-saving toggles ---
		checkboxInput(
			      ns("save_analyzed_freqs"),
			      "Save frequency tables",
			      value = config$save.analyzed.freqs
			      ),
		conditionalPanel(
				 condition = sprintf(
						     "inpu:t['%s'] === true",
						     ns("save_analyzed_freqs")
						     ),
				 textInput(
					   ns("freqs_filename"),
					   NULL,
					   value = config$freqs_filename %||% "",
					   placeholder = "coming_soon.txt",
					   width = "100%"
					   ),
				 ),	checkboxInput(
			      ns("save_analyzed_features"),
			      "Save analyzed features",
			      value = config$save.analyzed.features
			      ),
		
		conditionalPanel(
				 condition = sprintf(
						     "input['%s'] === true",
						     ns("save_analyzed_features")
						     ),
				 textInput(
					   ns("features_filename"),
					   NULL,
					   value = config$features_filename %||% "",
					   placeholder = "coming_soon.txt",
					   width = "100%"
					   ),
				 ),

		checkboxInput(
			      ns("save_distance_tables"),
			      "Save distance tables",
			      value = config$save.distance.tables
			      ),
		conditionalPanel(
				 condition = sprintf(
						     "input['%s'] === true",
						     ns("save_distance_tables")
						     ),
				 textInput(
					   ns("distance_filename"),
					   NULL,
					   value = config$distance_filename %||% "",
					   placeholder = "coming_soon.txt",
					   width = "100%"
					   ),
				 ),


		# --- Config file ---
		checkboxInput(
			      ns("save_config"),
			      "Save config",
			      value = config$save_config
			      ),

		conditionalPanel(
				 condition = sprintf(
						     "input['%s'] === true",
						     ns("save_config")
						     ),
				 textInput(
					   ns("config_filename"),
					   NULL,
					   value = config$config_filename %||% "",
					   placeholder = "config_stylo.R",
					   width = "100%"
					   ),
				 checkboxInput(
					       ns("concise_config"),
					       "Zen-mode config",
					       value = config$concise_config
					       )
				 ),

		helpText("Setting your working directory should generally be conducted beforehand. Yet still, it is still possible to change your directory at this point, by using the options below."),

		br(), br(),

		textInput(
			  ns("working_dir"),
			  label = NULL,
			  placeholder = "Paste or type a folder path here",
			  value = getwd(),
			  width = "100%"
			  ),

		actionButton(
			     ns("set_wd"),
			     "Set working directory",
			     class = "btn-secondary",
			     width = "100%"
		),

		br(), br(),
		
		helpText("Whenever lost, revert to default settings by clicking the button below."),

		br(), br(),

		actionButton(
			     ns("reset_all"),
			     "Reset settings",
			     class = "btn-primary",
			     width = "100%"
		)
	)
}


workspace_server = function(id, config, reset_trigger, reporter) {
	moduleServer(id, function(input, output, session) {


		# working directory storage
		current_wd = reactiveVal(getwd())

		observeEvent(input$set_wd, {
				     new_dir = trimws(input$working_dir)

				     if (!dir.exists(new_dir)) {
					     reporter(
						      paste("Directory does not exist:", new_dir),
						      type = "error"
					     )
					     return(NULL)
				     }

				     tryCatch({
					     setwd(new_dir)
					     current_wd(normalizePath(new_dir))
					     reporter(
						      paste("Working directory set to:", normalizePath(new_dir))
					     )
				     }, error = function(e) {
					     reporter(
						      paste("Could not set working directory:", e$message),
						      type = "error"
					     )
				     })
		})


		observeEvent(reset_trigger(), {
			updateCheckboxInput(session, "reuse_existing_frequencies",
				value = config$use.existing.freq.tables)
			updateTextInput(session, "reuse_freqs_filename",
				value = config$reuse_freqs_filename %||% "")
			updateCheckboxInput(session, "reuse_existing_features",
				value = config$use.existing.wordlist)
			updateTextInput(session, "reuse_features_filename",
				value = config$reuse_features_filename %||% "")
			updateCheckboxInput(session, "save_analyzed_features",
				value = config$save.analyzed.features)
			updateTextInput(session, "features_filename",
				value = config$features_filename %||% "")
			updateCheckboxInput(session, "save_analyzed_freqs",
				value = config$save.analyzed.freqs)
			updateTextInput(session, "freqs_filename",
				value = config$freqs_filename %||% "")
			updateCheckboxInput(session, "save_distance_tables",
				value = config$save.distance.tables)
			updateTextInput(session, "distance_filename",
				value = config$distance_filename %||% "")
			updateCheckboxInput(session, "save_config",
				value = config$save_config)
			updateTextInput(session, "config_filename",
				value = config$config_filename %||% "")
			updateCheckboxInput(session, "concise_config",
				value = config$concise_config)
		})


		params = reactive({
			list(
			     use.existing.freq.tables = input$reuse_existing_frequencies,
			     reuse_freqs_filename = input$reuse_freqs_filename,
			     use.existing.wordlist = input$reuse_existing_features,
			     reuse_features_filename = input$reuse_features_filename,
			     save.analyzed.freqs = input$save_analyzed_freqs,
			     freqs_filename = input$freqs_filename,
			     save.analyzed.features = input$save_analyzed_features,
			     features_filename = input$features_filename,
			     save.distance.tables = input$save_distance_tables,
			     distance_filename = input$distance_filename,
			     save_config = input$save_config,
			     config_filename = input$config_filename,
			     concise_config = input$concise_config
			)
		})


		list(
		     params = params,
		     current_wd = current_wd
		)
	
	})
}




#############################################################
#
# the GUI main module, to put it all together
#
#############################################################

make_ui = function(config) {
	fluidPage(
		
		theme = bs_theme(version = 5),
		br(), br(),
		titlePanel("Stylo: conduct text analysis in style"),
		br(), br(),

		sidebarLayout(

			sidebarPanel(
				width = 4,
				helpText("You're welcome to push the 'Run' button at any time, but we encourage you to explore the options below. In some cases – perhaps in most cases – it is advisable to tweak the default options so that your settings are tailored to the corpus you are going to analyze. See below."),

				br(), br(),

				actionButton(
					"run_btn", 
					"Run", 
					class = "btn-success", 
					width = "100%"
					),

				br(), br(),

				accordion(
					  multiple = TRUE,
					  accordion_panel(
						"About",
						helpText("Set your parameters by unfolding the tabs below. Do you want to wipe out your choices? There is a reset button at the bottom. Do you want to save your settings? There's a dedicated checkbox. Other options are discussed on the project's website", tags$a("(Read more)", href = "https://computationalstylistics.github.io/blog/", target = "_blank")),
						),
					  accordion_panel(
						"Input",
						language_ui("lang_module", config)
						),
					  accordion_panel(
						"Features",
						features_ui("feat_module", config)
						),
					  accordion_panel(
						"Statistics",
						statistics_ui("stats_module", config)
						),
					  accordion_panel(
						"Sampling",
						sampling_ui("sampling_module", config)
						),
					  accordion_panel(
						"Output",
						output_ui("output_module", config)
						),
					  accordion_panel(
						"Workspace",
						workspace_ui("workspace_module", config)
						)
					  ),
				     br(), br(),
				),


			mainPanel(
				width = 8,
				tabsetPanel(
					tabPanel("Visualization",
						 #plotOutput("result_plot", click = "plot_click")
						 # handle both plots and interactive networks
						 uiOutput("result_visualization")
						 ),
					tabPanel("Features",
						 verbatimTextOutput("raw_data_features"),
						 textOutput("raw_data_features_comment")
						 ),
					tabPanel("Frequencies",
						 tableOutput("raw_data_frequencies"),
						 verbatimTextOutput("raw_data_frequencies"),
						 textOutput("raw_data_frequencies_comment")
						 ),
					tabPanel("Diagnostics",
						 verbatimTextOutput("debug_params")
					)
				)
			)
		)
	)
}






make_server = function(config_default_values) {
	function(input, output, session) {

		# reporter
		reporter = make_reporter(session)


		# here reset, rather than in its module (it is intentional)
		## reset_trigger = reactive(input$reset_all)
		reset_trigger = reactive(input[["workspace_module-reset_all"]])

		# modules
		lang_params = language_server(
			"lang_module",
			config_default_values,
			reset_trigger
		)
		feat_params = features_server(
			"feat_module",
			config_default_values,
			reset_trigger
		)
		stats_params = statistics_server(
			"stats_module",
			config_default_values,
			reset_trigger
		)
		sampling_params = sampling_server(
			"sampling_module",
			config_default_values,
			reset_trigger
		)
		output_params = output_server(
			"output_module",
			config_default_values,
			reset_trigger
		)
		# that one is slightly different: it needs to work globally
		workspace = workspace_server(
			"workspace_module",
			config_default_values,
			reset_trigger,
			reporter
		)
		workspace_params = workspace$params
		current_wd = workspace$current_wd



		# result storage
		computed_data = reactiveVal(NULL)

		observeEvent(input$run_btn, {
			reporter("Executing computation...")

			active_params = Reduce(
				modifyList,
				list(
				     config_default_values,
				     lang_params(),
				     feat_params(),
				     stats_params(),
				     sampling_params(),
				     output_params(),
				     workspace_params()
				)
			)

			# change the working directory
			setwd(current_wd())

			# inject reporter to use it later
			# active_params$reporter <- reporter

			results = tryCatch({
				do.call(run_stylo, active_params)
			}, error = function(e) {
				reporter(paste("Error:", e$message), type = "error")
				return(NULL)
			})

			computed_data(results)

			reporter("Computation finished.")

		})



		# populate the FEATURES tab on main screen
		output$raw_data_features = renderPrint({
			req(computed_data()$features)

			if(length(computed_data()$features) < 100) {
				print(computed_data()$features)
			} else {
				print(computed_data()$features[1:100])
				output$raw_data_features_comment = renderText({
					"Showing the first 100 features."
				})
			}
		})


		# populate the FREQUENCIES tab on main screen
		output$raw_data_frequencies = renderPrint({
			req(computed_data())
			raw_data = computed_data()$table.with.all.freqs

			if(length(raw_data[1, ]) > 10) {
				raw_data = raw_data[, 1:10]
			}
			if(length(raw_data[, 1]) > 30) {
				raw_data = raw_data[1:30, ]
			}
			print(round(raw_data, 3))
			output$raw_data_frequencies_comment = renderText({
				"Showing a fragment of the frequency table."
			})
		})


		# populate the DIAGNOSTICS tab on main screen
		output$debug_params = renderPrint({
			req(lang_params(),
			feat_params(),
			stats_params(),
			sampling_params(),
			output_params(),
			workspace_params()
			)
		
			diagnostic_params = c(
				lang_params(),
				feat_params(),
				stats_params(),
				sampling_params(),
				output_params(),
				workspace_params()
			)
			str(diagnostic_params)
		})



		# choose the appropriate output container
		output$result_visualization = renderUI({
			req(computed_data())

			if(stats_params()$network_preview == TRUE &
			   requireNamespace("networkD3", quietly = TRUE) == TRUE &
			   is.null(computed_data()$network_obj) == FALSE) {
				#
				networkD3::forceNetworkOutput(
					"result_network",
					width = "100%",
					height = "700px"
				)
			} else {
				plotOutput(
					"result_plot",
					width = "100%"#,
					#height = "700px"
				)
			}
		})

		# regular plots
		output$result_plot = renderPlot({
			req(computed_data())
			req(computed_data()$plot_obj)
			plot(computed_data())
		}, height = function() session$clientData$output_result_plot_width)


		# interactive BCN network
		if(requireNamespace("networkD3", quietly = TRUE)) {
			output$result_network = networkD3::renderForceNetwork({
				req(computed_data())
				req(computed_data()$network_obj)
				visualize_network(computed_data()$network_obj)
			})
		}


		## populate the VISUALIZATION tab on main screen
		#output$result_plot = renderPlot({
		#	req(computed_data())
		#	par(pty = "s")  # </- this is probably not needed
		#	#plot(computed_data()$plot_obj)
		#	plot(computed_data())
		#}, height = function() session$clientData$output_result_plot_width)

	}
}


