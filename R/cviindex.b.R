
cviIndexClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "cviIndexClass",
    inherit = cviIndexBase,
    private = list(
        .run = function() .vi_run(self, "cvi"),
        .plotItems = function(image, ...) .vi_render(image),
        .plotDonut = function(image, ...) .vi_render(image),
        .plotRaters = function(image, ...) .vi_render(image),
        .plotDist = function(image, ...) .vi_render(image)
    )
)
