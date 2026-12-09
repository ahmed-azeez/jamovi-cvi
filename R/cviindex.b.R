
cviIndexClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "cviIndexClass",
    inherit = cviIndexBase,
    private = list(
        .init = function() .vi_init(self, "cvi"),
        .run = function() .vi_run(self, "cvi", checkpoint = function() private$.checkpoint()),
        .plotItems = function(image, ggtheme, theme, ...) .vi_render(image, ggtheme),
        .plotDonut = function(image, ggtheme, theme, ...) .vi_render(image, ggtheme),
        .plotRaters = function(image, ggtheme, theme, ...) .vi_render(image, ggtheme),
        .plotDist = function(image, ggtheme, theme, ...) .vi_render(image, ggtheme)
    )
)
