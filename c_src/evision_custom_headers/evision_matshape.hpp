#ifdef HAVE_OPENCV_CORE

template<>
bool evision_to(ErlNifEnv *env, ERL_NIF_TERM obj, cv::MatShape& dst, const ArgInfo& info)
{
    if (evision::nif::check_nil(env, obj)) {
        if (info.outputarg) return true;
        return info.has_default;
    }

    cv::MatShape * dst_ = nullptr;
    if (evision_MatShape_getp(env, obj, dst_)) {
        dst = *dst_;
        return true;
    }

    if (enif_is_list(env, obj)) {
        unsigned int len = 0;
        if (!enif_get_list_length(env, obj, &len)) {
            return false;
        }
        if (len >= static_cast<unsigned int>(cv::MatShape::MAX_DIMS)) {
            failmsg(env, "MatShape argument '%s' has %u dims (max %d)", info.name, len, (int)cv::MatShape::MAX_DIMS - 1);
            return false;
        }
        std::vector<int> dims;
        dims.reserve(len);
        ERL_NIF_TERM head, tail = obj;
        while (enif_get_list_cell(env, tail, &head, &tail)) {
            int dim = 0;
            if (!enif_get_int(env, head, &dim)) {
                return false;
            }
            dims.push_back(dim);
        }
        dst = cv::MatShape(dims);
        return true;
    }

    failmsg(env, "Expected cv::MatShape or list of integers for argument '%s'", info.name);
    return false;
}

template<>
ERL_NIF_TERM evision_from(ErlNifEnv *env, const cv::MatShape& shape)
{
    if (shape.dims < 0) {
        return enif_make_list(env, 0);
    }
    return evision_from(env, shape.vec());
}

#endif  // HAVE_OPENCV_CORE
