#include <stddef.h>
#include <stdint.h>
#include <R.h>

#include "topotoolbox.h"
#include "topotoolboxr.h"

void wrap_flow_object(int *edge_countR, // output
                      int *sourceR, // output
                      int *targetR, // output
                      int *flatsR, // input
                      float *filled_demR, // input
                      float *original_demR, // input
                      int *dimsR ){ // input

                        // Set recurring arguments
                        ptrdiff_t dims[2] = {dimsR[0], dimsR[1]}; // Transformation to ptrdiff_t
                        unsigned int order = 1; // Row-major ordering for flow_routing_d8_... functions

                        // gwdt_computecosts
                        // 1. Allocate intermediate memory
                        float *costs = R_Calloc(dims[0] * dims[1], float);
                        ptrdiff_t *conncomps = R_Calloc(dims[0] * dims[1], ptrdiff_t);

                        // 2. Cost computation using libtopotoolbox
                        gwdt_computecosts(costs,
                                          conncomps,
                                          flatsR,
                                          original_demR,
                                          filled_demR,
                                          dims);

                        // 3. Free intermediate array
                        R_Free(conncomps); // Only required in cost computation

                        // gwdt
                        // 1. Allocate intermediate memory
                        float *dist = R_Calloc(dims[0] * dims[1], float);
                        ptrdiff_t *prev = R_Calloc(dims[0] * dims[1], ptrdiff_t);
                        ptrdiff_t *heap = R_Calloc(dims[0] * dims[1], ptrdiff_t);
                        ptrdiff_t *back = R_Calloc(dims[0] * dims[1], ptrdiff_t);
                        
                        // 3. Distance computation using libtopotoolbox
                        gwdt(dist, prev, costs, flatsR, heap, back, dims);
                        
                        // 3. Free intermediate memory
                        R_Free(costs); // result of gwdt_computecosts, no longer required
                        R_Free(prev);
                        R_Free(heap);
                        R_Free(back);

                        // flow_routing_d8_carve
                        // 1. Allocate memory for intermediate results
                        ptrdiff_t *node = R_Calloc(dims[0] * dims[1], ptrdiff_t);
                        uint8_t *direction = R_Calloc(dims[0] * dims[1], uint8_t);
                        
                        // 2. Flow routing computation using libtopotoolbox
                        flow_routing_d8_carve(node, direction, filled_demR, dist, flatsR, dims, order);

                        // 3. Free intermediate memory
                        R_Free(dist); // result of gwdt, no longer required

                        // flow_routing_d8_edgelist
                        // 1. Allocate memory for final results
                        ptrdiff_t *source = R_Calloc(dims[0] * dims[1], ptrdiff_t);
                        ptrdiff_t *target = R_Calloc(dims[0] * dims[1], ptrdiff_t);
                        
                        // 2. Flow routing computation using libtopotoolbox
                        int edge_count = (int)flow_routing_d8_edgelist(source, target, node, direction, dims, order);
                        *edge_countR = edge_count;
                        
                        // 3. Write source and target into arrays passed back to R
                        for (ptrdiff_t idx = 0; idx < dims[0] * dims[1]; idx++) {
                            sourceR[idx] = (int)source[idx];
                            targetR[idx] = (int)target[idx];
                        }
                        
                        // 4. Free all memory
                        R_Free(source);
                        R_Free(target);
                        R_Free(node);
                        R_Free(direction);
                      }