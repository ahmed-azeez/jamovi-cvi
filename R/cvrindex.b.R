
cvrIndexClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "cvrIndexClass",
    inherit = cvrIndexBase,
    private = list(
        .init = function() .vi_init(self, "cvr"),
        .run = function() .vi_run(self, "cvr", checkpoint = function() private$.checkpoint()),
        .plotItems = function(image, ggtheme, theme, ...) .vi_render(image, ggtheme),
        .plotDonut = function(image, ggtheme, theme, ...) .vi_render(image, ggtheme),
        .plotRaters = function(image, ggtheme, theme, ...) .vi_render(image, ggtheme),
        .plotDist = function(image, ggtheme, theme, ...) .vi_render(image, ggtheme)
    )
)
