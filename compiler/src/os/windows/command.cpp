#include "os/command.h"

#include <array>
#include <functional>
#include <iostream>
#include <mutex>
#include <thread>

#include "windows.h"

bool execute_command_list(std::ostream &outstream, std::ostream &errorStream, const std::string &command,
                          std::vector<std::string> args)
{
    STARTUPINFOA si{};
    si.cb = sizeof(si);
    PROCESS_INFORMATION pi{};
    HANDLE cout_r = nullptr, cout_w = nullptr;
    HANDLE cerr_r = nullptr, cerr_w = nullptr;
    SECURITY_ATTRIBUTES sec_a{};
    sec_a.nLength = sizeof(sec_a);
    sec_a.bInheritHandle = TRUE;

    if (!CreatePipe(&cout_r, &cout_w, &sec_a, 0) ||
        !CreatePipe(&cerr_r, &cerr_w, &sec_a, 0))
    {
        const DWORD error = GetLastError();
        if (cout_r) CloseHandle(cout_r);
        if (cout_w) CloseHandle(cout_w);
        if (cerr_r) CloseHandle(cerr_r);
        if (cerr_w) CloseHandle(cerr_w);
        errorStream << "CreatePipe failed (" << error << ").\n";
        return false;
    }

    if (!SetHandleInformation(cout_r, HANDLE_FLAG_INHERIT, 0) ||
        !SetHandleInformation(cerr_r, HANDLE_FLAG_INHERIT, 0))
    {
        const DWORD error = GetLastError();
        CloseHandle(cout_r);
        CloseHandle(cout_w);
        CloseHandle(cerr_r);
        CloseHandle(cerr_w);
        errorStream << "SetHandleInformation failed (" << error << ").\n";
        return false;
    }

    si.hStdOutput = cout_w;
    si.hStdError = cerr_w;
    si.dwFlags |= STARTF_USESTDHANDLES;
    std::string commandLine = command;
    size_t commandLineSize = commandLine.size();
    for (const auto &arg : args)
    {
        commandLineSize += 1 + arg.size();
    }
    commandLine.reserve(commandLineSize);
    for (const auto &arg : args)
    {
        commandLine += ' ';
        commandLine += arg;
    }

    if (!CreateProcessA(nullptr, commandLine.data(), nullptr, nullptr, TRUE,
                        NORMAL_PRIORITY_CLASS | CREATE_NO_WINDOW | CREATE_NEW_PROCESS_GROUP,
                        nullptr, nullptr, &si, &pi))
    {
        const DWORD error = GetLastError();
        CloseHandle(cout_r);
        CloseHandle(cout_w);
        CloseHandle(cerr_r);
        CloseHandle(cerr_w);
        errorStream << "CreateProcess failed (" << error << ").\n";
        return false;
    }

    CloseHandle(cout_w);
    CloseHandle(cerr_w);

    std::mutex streamMutex;
    DWORD stdoutReadError = ERROR_SUCCESS;
    DWORD stderrReadError = ERROR_SUCCESS;
    const auto drainPipe = [&streamMutex](HANDLE pipe, std::ostream &stream, DWORD &readError) {
        std::array<char, 65536> buffer{};
        DWORD bytesRead = 0;
        for (;;)
        {
            if (!ReadFile(pipe, buffer.data(), static_cast<DWORD>(buffer.size()), &bytesRead, nullptr))
            {
                readError = GetLastError();
                break;
            }
            if (bytesRead == 0)
            {
                readError = ERROR_SUCCESS;
                break;
            }
            std::lock_guard<std::mutex> lock(streamMutex);
            stream.write(buffer.data(), bytesRead);
        }
        {
            std::lock_guard<std::mutex> lock(streamMutex);
            stream.flush();
        }
        CloseHandle(pipe);
    };

    std::thread stdoutReader(drainPipe, cout_r, std::ref(outstream), std::ref(stdoutReadError));
    std::thread stderrReader(drainPipe, cerr_r, std::ref(errorStream), std::ref(stderrReadError));

    WaitForSingleObject(pi.hProcess, INFINITE);

    DWORD exit_code = 1;
    const BOOL gotExitCode = GetExitCodeProcess(pi.hProcess, &exit_code);
    const DWORD exitCodeError = gotExitCode ? ERROR_SUCCESS : GetLastError();

    CloseHandle(pi.hProcess);
    CloseHandle(pi.hThread);
    stdoutReader.join();
    stderrReader.join();

    if (!gotExitCode)
        errorStream << "GetExitCodeProcess() failure: " << exitCodeError << "\n";
    else if (exit_code != 0)
        std::cerr << "Process terminated with exit code " << exit_code << "\n";
    if (stdoutReadError != ERROR_BROKEN_PIPE && stdoutReadError != ERROR_SUCCESS)
        errorStream << "Reading stdout failed (" << stdoutReadError << ").\n";
    if (stderrReadError != ERROR_BROKEN_PIPE && stderrReadError != ERROR_SUCCESS)
        errorStream << "Reading stderr failed (" << stderrReadError << ").\n";

    return exit_code == 0;
}
