 
test_that("event_register() registers an event", {
  p <- plotly_build(plot_ly(x = 1))
  
  expect_false("plotly_selecting" %in% p$x$shinyEvents)
  
  p <- event_register(p, "plotly_selecting")
  
  expect_true("plotly_selecting" %in% p$x$shinyEvents)
})

test_that("event_unregister() de-registers an event", {
  p <- plotly_build(plot_ly(x = 1))
  
  expect_true("plotly_selected" %in% p$x$shinyEvents)
  
  p <- event_unregister(p, "plotly_selected")
  
  expect_false("plotly_selected" %in% p$x$shinyEvents)
})

test_that("event_data shiny app works", {
  skip_shinytest_tests()
  
  appdir <- system.file(package = "plotly", "examples", "shiny", "event_data")
  shiny::runTests(appdir)
})

test_that("whole-trace highlights can share the original legend item", {
  skip_shinytest_tests()

  test_app <- function() {
    library(plotly)
    df <- data.frame(
      x = 1:6, y = c(1, 3, 2, 4, 5, 6),
      series = rep(c("Alpha", "Beta"), each = 3),
      id = paste0("row", 1:6)
    )
    draw <- function(group, key, selected = attrs_selected()) {
      data <- highlight_key(df, key, group = group)
      plot_ly(data, x = ~x, y = ~y, color = ~series, type = "scatter", mode = "markers") %>%
        highlight(on = "plotly_click", selected = selected)
    }
    shiny::shinyApp(
      shiny::fluidPage(
        plotlyOutput("whole"), plotlyOutput("partial"),
        plotlyOutput("explicit"), plotlyOutput("hidden")
      ),
      function(input, output) {
        output$whole <- renderPlotly(draw("whole", ~series))
        output$partial <- renderPlotly(draw("partial", ~id))
        output$explicit <- renderPlotly(draw("explicit", ~series, attrs_selected(showlegend = TRUE)))
        output$hidden <- renderPlotly(layout(draw("hidden", ~series), showlegend = FALSE))
      }
    )
  }

  app <- shinytest2::AppDriver$new(test_app)
  on.exit(app$stop(), add = TRUE)
  app$wait_for_js("['whole', 'partial', 'explicit', 'hidden'].every(id => document.getElementById(id)._fullData?.length === 2)")
  app$run_js("window.selections = ['whole', 'partial', 'explicit', 'hidden'].map(id => new crosstalk.SelectionHandle(id));
    selections[0].set(['Alpha']); selections[1].set(['row1']); selections[2].set(['Alpha']); selections[3].set(['Alpha']);")
  app$wait_for_js("['whole', 'partial', 'explicit', 'hidden'].every(id => document.getElementById(id)._fullData.length === 3)")

  legend_count <- function(id) {
    app$get_js(sprintf("document.querySelectorAll('#%s .legendtext').length", id))
  }
  expect_equal(legend_count("whole"), 2)
  expect_equal(legend_count("partial"), 3)
  expect_equal(legend_count("explicit"), 3)
  expect_equal(legend_count("hidden"), 0)
  app$run_js("Plotly.relayout(document.getElementById('hidden'), {showlegend: true})")
  app$wait_for_js("document.getElementById('hidden')._fullLayout.showlegend === true")
  expect_equal(legend_count("hidden"), 2)
  expect_true(app$get_js("(() => {
    const traces = document.getElementById('whole')._fullData;
    return Boolean(traces[0].legendgroup) && traces[0].legendgroup === traces[2].legendgroup;
  })()"))

  app$run_js("selections[0].set(null)")
  app$wait_for_js("document.getElementById('whole')._fullData.length === 2")
  expect_identical(app$get_js("document.getElementById('whole')._fullData[0].legendgroup"), "")

  app$run_js("window.filter = new crosstalk.FilterHandle('whole'); filter.set(['Alpha', 'Beta']);")
  app$run_js("selections[0].set(['Alpha'])")
  app$wait_for_js("document.getElementById('whole')._fullData.length === 3")
  app$run_js("filter.clear()")
  app$wait_for_js("document.getElementById('whole')._fullData.length === 2")
  expect_identical(app$get_js("document.getElementById('whole')._fullData[0].legendgroup"), "")
})
