"""Policy controlling which C++ base-class method sets are flattened into
their subclasses on the emitter side.

Elixir and Erlang have no inheritance, so a subclass's emitted module must
explicitly re-export any inherited method the user might want to call
through a subclass instance. This list (plus the regex predicates in
`class_info.py`) hand-picks the classes where flattening is wanted on
ergonomic grounds: cases where users routinely hold a `Derived` value and
expect `Derived.method/N` to resolve.

When OpenCV adds a new class whose users will want this behavior, add its
unqualified name here.
"""

BASE_CLASSES_TO_CHECK = [
    "AlignExposures",
    "BackgroundSubtractor",
    "DenseOpticalFlow",
    "GeneralizedHough",
    "GraphicalCodeDetector",
    "HistogramCostExtractor",
    "MergeExposures",
    "ShapeDistanceExtractor",
    "ShapeTransformer",
    "SparseOpticalFlow",
    "Tonemap",
    "Tracker",
    "aruco_Board",
    "detail_Blender",
    "detail_BlocksCompensator",
    "detail_BundleAdjusterBase",
    "detail_Estimator",
    "detail_ExposureCompensator",
    "detail_PairwiseSeamFinder",
    "detail_SeamFinder",
    "detail_Timelapser",
    "img_hash_ImgHashBase",
    "legacy_Tracker",
    "linemod_Modality",
    "ml_StatModel",
    "phase_unwrapping_PhaseUnwrapping",
    "quality_QualityBase",
    "rapid_Tracker",
    "reg_Map",
    "reg_Mapper",
    "saliency_MotionSaliency",
    "saliency_Objectness",
    "saliency_Saliency",
    "saliency_StaticSaliency",
    "structured_light_StructuredLightPattern",
    "xfeatures2d_BOWTrainer",
    "ximgproc_DisparityFilter",
    "ximgproc_SparseMatchInterpolator",
    "ximgproc_segmentation_SelectiveSearchSegmentationStrategy",
    "xphoto_WhiteBalancer",
]
