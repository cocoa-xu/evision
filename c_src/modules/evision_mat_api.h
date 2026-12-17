#ifndef EVISION_MAT_API_H
#define EVISION_MAT_API_H
#pragma once

#include <erl_nif.h>
#include "../evision_consts.h"
#include "../evision_mat_allocator.hpp"

static ERL_NIF_TERM __evision_get_mat_type(ErlNifEnv *env, int type) {
    uint8_t depth = type & CV_MAT_DEPTH_MASK;

    switch ( depth ) {
        case CV_8U:  return enif_make_tuple2(env, kAtomU, enif_make_uint64(env, 8));
        case CV_8S:  return enif_make_tuple2(env, kAtomS, enif_make_uint64(env, 8));
        case CV_16U: return enif_make_tuple2(env, kAtomU, enif_make_uint64(env, 16));
        case CV_16S: return enif_make_tuple2(env, kAtomS, enif_make_uint64(env, 16));
        case CV_32S: return enif_make_tuple2(env, kAtomS, enif_make_uint64(env, 32));
        case CV_32F: return enif_make_tuple2(env, kAtomF, enif_make_uint64(env, 32));
        case CV_64F: return enif_make_tuple2(env, kAtomF, enif_make_uint64(env, 64));
        case CV_16F: return enif_make_tuple2(env, kAtomF, enif_make_uint64(env, 16));
        case CV_64S: return enif_make_tuple2(env, kAtomS, enif_make_uint64(env, 64));
        case CV_32U: return enif_make_tuple2(env, kAtomU, enif_make_uint64(env, 32));
        case CV_64U: return enif_make_tuple2(env, kAtomU, enif_make_uint64(env, 64));
        case CV_16BF: return enif_make_tuple2(env, kAtomBF, enif_make_uint64(env, 16));
        case CV_Bool: return enif_make_tuple2(env, kAtomBool, enif_make_uint64(env, 8));
        case CV_8F_E4M3FN: return enif_make_tuple2(env, kAtomF8E4M3FN, enif_make_uint64(env, 8));
        case CV_8F_E4M3FNUZ: return enif_make_tuple2(env, kAtomF8E4M3FNUZ, enif_make_uint64(env, 8));
        default:     return enif_make_tuple2(env, kAtomUser, enif_make_uint64(env, depth));
    }
}

static ERL_NIF_TERM _evision_get_mat_type(ErlNifEnv *env, const cv::Mat& img) {
    int type = img.type();
    return __evision_get_mat_type(env, type);
}

static ERL_NIF_TERM _evision_get_mat_shape(ErlNifEnv *env, const cv::Mat& img) {
    cv::MatSize size = img.size;
    int channels = img.channels();
    int dims = img.dims;
    int include_channels = 0;
    if (img.channels() != 1) {
        dims += 1;
        include_channels = 1;
    }
    ERL_NIF_TERM* shape = (ERL_NIF_TERM *)enif_alloc(sizeof(ERL_NIF_TERM) * dims);

    for (int i = 0; i < img.dims; i++) {
        shape[i] = enif_make_int(env, size[i]);
    }
    if (include_channels) {
        shape[dims - 1] = enif_make_int(env, channels);
    }
#ifdef GLEAM_EVISION
    ERL_NIF_TERM ret = enif_make_list_from_array(env, shape, dims);
#else
    ERL_NIF_TERM ret = enif_make_tuple_from_array(env, shape, dims);
#endif
    enif_free(shape);
    return ret;
}

static ERL_NIF_TERM _evision_make_mat_resource_into_map(ErlNifEnv *env, const cv::Mat& m, ERL_NIF_TERM res_term, ERL_NIF_TERM ref_data) {
    const size_t num_items = 8;
    size_t item_index = 0;

    ERL_NIF_TERM keys[num_items];
    ERL_NIF_TERM values[num_items];

    keys[item_index] = kAtomChannels;
    values[item_index] = enif_make_int(env, m.channels());
    item_index++;

    keys[item_index] = kAtomDims;
    values[item_index] = enif_make_int(env, m.dims);
    item_index++;

    keys[item_index] = kAtomType;
    values[item_index] = _evision_get_mat_type(env, m);
    item_index++;

    keys[item_index] = kAtomRawType;
    values[item_index] = enif_make_int(env, m.type());
    item_index++;

    keys[item_index] = kAtomShape;
    values[item_index] = _evision_get_mat_shape(env, m);
    item_index++;

    keys[item_index] = kAtomRef;
    values[item_index] = res_term;
    item_index++;

    keys[item_index] = kAtomRefData;
    values[item_index] = ref_data;
    item_index++;

    keys[item_index] = kAtomClass;
    values[item_index] = kAtomEvisionMatModule;
    item_index++;

    ERL_NIF_TERM map;
    if (enif_make_map_from_arrays(env, keys, values, item_index, &map)) {
        return map;
    } else {
        return evision::nif::error(env, "error when making map from arrays");
    }
}

static ERL_NIF_TERM _evision_make_mat_resource_into_map(ErlNifEnv *env, const cv::Mat& m, ERL_NIF_TERM res_term) {
    return _evision_make_mat_resource_into_map(env, m, res_term, evision_mat_ref_data(env, m));
}

#endif  // EVISION_MAT_API_H
