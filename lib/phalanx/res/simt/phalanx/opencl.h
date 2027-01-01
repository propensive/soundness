// The part of OpenCL 1.2 which a `simt` loop needs: a device and its queue, programs and
// kernels, buffers, and the run of a kernel. Parsed by xenophile's `CHeader.Dialect` at compile
// time; each call is materialized as a Panama downcall. The handles are opaque pointers, and
// none of these functions takes a callback which is used.
int clGetPlatformIDs(unsigned int entries, void* platforms, unsigned int* count);
int clGetDeviceIDs(void* platform, unsigned long type, unsigned int entries, void* devices,
    unsigned int* count);
void* clCreateContext(const void* properties, unsigned int count, const void* devices,
    void* notify, void* data, int* status);
void* clCreateCommandQueue(void* context, void* device, unsigned long properties, int* status);
void* clCreateProgramWithSource(void* context, unsigned int count, const void* strings,
    const void* lengths, int* status);
int clBuildProgram(void* program, unsigned int count, const void* devices, const char* options,
    void* notify, void* data);
int clGetProgramBuildInfo(void* program, void* device, unsigned int name, size_t size,
    void* value, void* returned);
void* clCreateKernel(void* program, const char* name, int* status);
void* clCreateBuffer(void* context, unsigned long flags, size_t size, void* host, int* status);
int clSetKernelArg(void* kernel, unsigned int index, size_t size, const void* value);
int clEnqueueNDRangeKernel(void* queue, void* kernel, unsigned int dimensions,
    const void* offset, const void* global, const void* local, unsigned int waits,
    const void* awaited, void* event);
void* clEnqueueMapBuffer(void* queue, void* buffer, unsigned int blocking, unsigned long flags,
    size_t offset, size_t size, unsigned int waits, const void* awaited, void* event,
    int* status);
int clEnqueueUnmapMemObject(void* queue, void* buffer, void* mapped, unsigned int waits,
    const void* awaited, void* event);
int clFinish(void* queue);
int clReleaseMemObject(void* buffer);
int clReleaseKernel(void* kernel);
int clReleaseProgram(void* program);
int clReleaseCommandQueue(void* queue);
int clReleaseContext(void* context);
