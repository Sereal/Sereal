/* The native encoder in srl_encoder.c, registered by _csereal.c. */
#ifndef SRL_ENCODER_H
#define SRL_ENCODER_H

#include <Python.h>

PyObject *csereal_encode(PyObject *module, PyObject *const *args, Py_ssize_t nargs);
PyObject *csereal_setup_encoder(PyObject *module, PyObject *args);
int csereal_encoder_init(void);

#endif
