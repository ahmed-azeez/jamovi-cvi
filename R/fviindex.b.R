
fviIndexClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "fviIndexClass",
    inherit = fviIndexBase,
    private = list(
        .init = function() .vi_init(self, "fvi"),
        .run = function() .vi_run(self, "fvi", checkpoint = function() private$.checkpoint()),
        .plotItems = function(image, ggtheme, theme, ...) .vi_render(image, ggtheme),
        .plotDonut = function(image, ggtheme, theme, ...) .vi_render(image, ggtheme),
        .plotRaters = function(image, ggtheme, theme, ...) .vi_render(image, ggtheme),
        .plotDist = function(image, ggtheme, theme, ...) .vi_render(image, ggtheme)
    )
)
