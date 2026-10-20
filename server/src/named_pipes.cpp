#define SECURITY_WIN32

#include <Rcpp.h>
#include <windows.h>
#include <sddl.h>
#include <security.h>
#include <lmcons.h>
#include <string>

static void close_handle(HANDLE* h) {
    if (h && *h != INVALID_HANDLE_VALUE) {
        CloseHandle(*h);
    }

    delete h;
}
using HandleXPtr = Rcpp::XPtr<HANDLE, Rcpp::PreserveStorage, close_handle>;

static HANDLE get_handle(SEXP sxp) {
    return *HandleXPtr(sxp);
}

static std::wstring utf8_to_wstring(const std::string& input) {
    if (input.empty()) {
        return std::wstring();
    }

    int required = MultiByteToWideChar(
        CP_UTF8,
        MB_ERR_INVALID_CHARS,
        input.data(),
        static_cast<int>(input.size()),
        nullptr,
        0
    );

    if (required <= 0) {
        Rcpp::stop("UTF-8 conversion failed (error %lu)", GetLastError());
    }

    std::wstring output(required, L'\0');

    MultiByteToWideChar(
        CP_UTF8,
        MB_ERR_INVALID_CHARS,
        input.data(),
        static_cast<int>(input.size()),
        output.data(),
        required
    );

    return output;
}

// CreateNamedPipe
// [[Rcpp::export]]
SEXP np_create(const std::string& name, const std::string& sddl) {
    SECURITY_ATTRIBUTES sa, *psa = NULL;

    if (!sddl.empty()) {
        PSECURITY_DESCRIPTOR sd = NULL;

        if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(
                utf8_to_wstring(sddl).c_str(), SDDL_REVISION_1, &sd, NULL)) {
            Rcpp::stop("SDDL invalid (error %lu)", GetLastError());
        }

        sa.nLength = sizeof(sa);
        sa.lpSecurityDescriptor = sd;
        sa.bInheritHandle = FALSE;
        psa = &sa;
    }

    HANDLE h = CreateNamedPipeW(
        utf8_to_wstring(name).c_str(),
        PIPE_ACCESS_DUPLEX,
        PIPE_TYPE_BYTE | PIPE_READMODE_BYTE | PIPE_WAIT | PIPE_REJECT_REMOTE_CLIENTS,
        PIPE_UNLIMITED_INSTANCES,
        1 << 20, // nOutBufferSize
        1 << 20,  // nInBufferSize
        0,       // DefaultTimeOut
        psa 
    );

    if (psa) LocalFree(psa->lpSecurityDescriptor);
    if (h == INVALID_HANDLE_VALUE) {
        Rcpp::stop("CreatedNamedPipe failed (error %lu)", GetLastError());
    }

    return(HandleXPtr(new HANDLE(h)));
}


// ConnectNamedPipe
// [[Rcpp::export]]
void np_connect(SEXP sxp) {
    HANDLE h = get_handle(sxp);
    BOOL ok = ConnectNamedPipe(h, NULL);
    if (!ok && GetLastError() != ERROR_PIPE_CONNECTED) {
        Rcpp::stop("ConnectNamedPipe failed (error %lu)", GetLastError());
    }
}


// Read bytes
// [[Rcpp::export]]
Rcpp::RawVector np_read(SEXP sxp, R_xlen_t n) {
    HANDLE h = get_handle(sxp);
    Rcpp::RawVector buf(n);
    R_xlen_t done = 0;
    DWORD got = 0;
    char* dst = reinterpret_cast<char*>(RAW(buf));

    while (done < n) {
        if (!ReadFile(h, dst + done, (DWORD)(n- done), &got, NULL) || got == 0) {
            Rcpp::stop("ReadFile failed (error %lu, %d/%d bytes)", GetLastError(), (int)done, (int)n);
        }
        done += got;
    }

    return buf;
}


// Write bytes
// [[Rcpp::export]]
void np_write(SEXP sxp, Rcpp::RawVector data) {
    HANDLE h = get_handle(sxp);
    R_xlen_t n = data.size();
    R_xlen_t done = 0;
    DWORD put = 0;
    const char* src = reinterpret_cast<const char*>(RAW(data));

    while(done < n) {
        if (!WriteFile(h, src + done, (DWORD)(n - done), &put, NULL)) {
            Rcpp::stop("WriteFile failed (error %lu)", GetLastError());
        }
        done += put;
    }
}

// [[Rcpp::export]]
void np_flush(SEXP sxp) {
    if (!FlushFileBuffers(get_handle(sxp))) {
        Rcpp::stop("FlushFileBuffers failed (error %lu)", GetLastError());
    }
}

// [[Rcpp::export]]
void np_impersonate(SEXP sxp) {
    if (!ImpersonateNamedPipeClient(get_handle(sxp))) {
        Rcpp::stop("ImpersonateNamedPipeClient failed (error %lu)", GetLastError());
    }
}

// [[Rcpp::export]]
void np_revert() {
    RevertToSelf();
}

// [[Rcpp::export]]
std::string np_get_username() {
    wchar_t buf[UNLEN + 1 + DNLEN + 1 + 2];
    ULONG len = sizeof(buf) / sizeof(wchar_t);

    if (!GetUserNameExW(NameSamCompatible, buf, &len)) {
        Rcpp::stop("GetUserNameEx failed (error %lu)", GetLastError());
    }

    int blen = WideCharToMultiByte(CP_UTF8, 0, buf, len, NULL, 0, NULL, NULL);
    std::string out(blen, '\0');
    WideCharToMultiByte(CP_UTF8, 0, buf, len, &out[0], blen, NULL, NULL);
    return out;
}

// [[Rcpp::export]]
void np_disconnect(SEXP sxp) {
    DisconnectNamedPipe(get_handle(sxp));
}

// [[Rcpp::export]]
void np_close(SEXP sxp) {
  HANDLE* ph = HandleXPtr(sxp).get();
  if (ph && *ph != INVALID_HANDLE_VALUE) {
    CloseHandle(*ph);
    *ph = INVALID_HANDLE_VALUE;
  }
}