"""A Jupyter kernel driving an nsp process started with 'nsp -nw -nb -texmacs'.

Protocol (emitted by nsp in -texmacs mode), see src/interp/reader_rl.c,
Parse.c and nsp_io.c:
  \002verbatim:TEXT          normal output, up to the next \002
  \002channel:prompt\005-nsp->\005   prompt (nsp waits for a line)
  \002channel:error\005TEXT\005      error message
  \002channel:status\005ok|error|interrupted\005  end of a top level statement
  \002latex:TEXT\005         latex output
A cell is sent as a single line exec("file",display=%t); so that exactly one
status is produced for a cell.
"""
import base64, glob, hashlib, os, re, select, shutil, signal, subprocess, tempfile, time
from ipykernel.kernelbase import Kernel
from . import __version__

ANSI = re.compile(r'\x1b\[[0-9;]*[A-Za-z]')
STX, ETX = '\x02', '\x05'


def _die_with_parent():
    """child preexec: receive SIGTERM when the kernel process dies (Linux)."""
    try:
        import ctypes
        ctypes.CDLL('libc.so.6', use_errno=True).prctl(1, signal.SIGTERM)  # PR_SET_PDEATHSIG
    except Exception:
        pass


class NspProcess:
    """nsp child process and decoder of its output."""

    def __init__(self):
        nsp = os.environ.get('NSP_BIN') or shutil.which('nsp')
        if not nsp:
            raise RuntimeError('nsp executable not found (set NSP_BIN)')
        env = dict(os.environ)
        cmd = [nsp, '-nw', '-nb', '-texmacs']
        self.broadway = None
        self.notice = None      # message to show once in the notebook
        self.private_rt = None  # private XDG_RUNTIME_DIR if there is none
        if not env.get('NSP_KERNEL_WINDOWS'):
            # nsp needs a display to build its figures (they are exported in
            # the notebook). To avoid graphic windows on the desktop we give
            # it a private GTK Broadway display, which shows nothing locally.
            # DISPLAY and WAYLAND_DISPLAY must be removed (the Wayland
            # socket is found by default even without WAYLAND_DISPLAY), and
            # the script bin/nsp is bypassed since it sets DISPLAY again.
            env.pop('DISPLAY', None)
            env.pop('WAYLAND_DISPLAY', None)
            cmd = self._scilex_command(nsp, env) or cmd
            self._start_broadway(nsp, env)
        self.p = subprocess.Popen(cmd,
                                  stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                  stderr=subprocess.PIPE, bufsize=0, env=env,
                                  start_new_session=True,
                                  preexec_fn=_die_with_parent)
        self.buf = ''
        self.mode = 'skip'   # current output mode: skip (banner) or text
        self.dec = __import__('codecs').getincrementaldecoder('utf-8')('replace')

    @staticmethod
    def _gtk_major(scilex):
        """major version (3 or 4) of the gtk used by the scilex binary, or None"""
        try:
            out = subprocess.run(['ldd', scilex], capture_output=True,
                                 text=True, timeout=10).stdout
        except (OSError, subprocess.SubprocessError):
            return None
        m = set(re.findall(r'libgtk-([34])\.so', out))
        return int(m.pop()) if len(m) == 1 else None

    def _start_broadway(self, nsp, env):
        """start a private broadway display (gtk4-broadwayd or broadwayd
        according to the gtk used by nsp) and set env to use it. If it is not
        possible graphic windows will be opened on the desktop and self.notice
        says why."""
        import time
        scilex = os.path.join(os.path.dirname(os.path.realpath(nsp)), 'scilex')
        major = self._gtk_major(scilex)
        daemon = {4: 'gtk4-broadwayd', 3: 'broadwayd'}.get(major)
        bw = shutil.which(daemon) if daemon else None
        if not bw:
            if not daemon:
                why = 'the gtk version of nsp could not be found'
            else:
                why = '%s is not installed (package %s)' % (daemon,
                        'libgtk-4-bin' if major == 4 else 'libgtk-3-bin')
            self.notice = ('nsp kernel: ' + why + ': the figures will be '
                           'shown in graphic windows (and in the notebook).')
            return
        import socket
        rt = env.get('XDG_RUNTIME_DIR')
        if not rt or not os.path.isdir(rt) or not os.access(rt, os.W_OK):
            # no session (container, server...): the broadway sockets are put
            # in a private runtime directory (mkdtemp gives mode 0700).
            rt = self.private_rt = tempfile.mkdtemp(prefix='nspkernel-run')
            env['XDG_RUNTIME_DIR'] = rt
        for n in range(50, 150):
            sock = os.path.join(rt, 'broadway%d.socket' % n)
            if not os.path.exists(sock):
                break
            # a socket left by a dead kernel can be reused
            try:
                c = socket.socket(socket.AF_UNIX); c.connect(sock); c.close()
            except ConnectionRefusedError:
                os.unlink(sock)
                break
            except OSError:
                pass
        else:
            return
        http = os.path.join(rt, 'nspkernel-broadway%d-http.socket' % n)
        if os.path.exists(http):
            os.unlink(http)
        self.broadway = subprocess.Popen(
            [bw, '-u', http, ':%d' % n], stdin=subprocess.DEVNULL, env=env,
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
            start_new_session=True, preexec_fn=_die_with_parent)
        self.broadway_files = [sock, http]
        for _ in range(100):
            if os.path.exists(sock): break
            time.sleep(0.05)
        env['GDK_BACKEND'] = 'broadway'
        env['BROADWAY_DISPLAY'] = ':%d' % n

    @staticmethod
    def _scilex_command(nsp, env):
        """command running scilex without the bin/nsp script, which gives
        the value of SCI (set in env). None if it cannot be found."""
        try:
            with open(nsp) as f:
                m = re.search(r'^\s*SCI="([^"]+)"', f.read(4000), re.M)
        except (OSError, UnicodeDecodeError):
            return None
        scilex = os.path.join(os.path.dirname(os.path.realpath(nsp)), 'scilex')
        if not m or not os.access(scilex, os.X_OK):
            return None
        env.setdefault('SCI', m.group(1))
        return [scilex, '-nw', '-nb', '-texmacs']

    def send(self, line):
        try:
            self.p.stdin.write((line + '\n').encode())
        except (BrokenPipeError, OSError):
            pass    # nsp is dead: the caller will see the end of its output

    def interrupt(self):
        try:
            os.killpg(self.p.pid, signal.SIGINT)
        except ProcessLookupError:
            pass

    def kill(self):
        try:
            os.killpg(self.p.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        if self.broadway is not None:
            try:
                os.killpg(self.broadway.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            self.broadway.wait()
            for f in self.broadway_files:
                try: os.unlink(f)
                except OSError: pass
            self.broadway = None
        if self.private_rt is not None:
            shutil.rmtree(self.private_rt, ignore_errors=True)
            self.private_rt = None

    def events(self, timeout=None):
        """Read available data and return the list of decoded events:
        ('text', s) ('error', s) ('status', s) ('prompt', s) ('latex', s)
        ('stderr', s) ('eof', None). Returns [] if nothing available."""
        r, _, _ = select.select([self.p.stdout, self.p.stderr], [], [], timeout)
        evs = []
        for f in r:
            data = os.read(f.fileno(), 65536)
            if f is self.p.stderr:
                if data:
                    evs.append(('stderr', data.decode('utf-8', 'replace')))
            elif not data:
                evs.append(('eof', None))
            else:
                self.buf += self.dec.decode(data)
                evs += self._parse()
        return evs

    def _parse(self):
        evs = []
        b = self.buf
        while True:
            i = b.find(STX)
            if i < 0:
                # plain text: keep it (a block may be incomplete) only if skip
                if self.mode == 'text' and b:
                    evs.append(('text', b)); b = ''
                break
            if i > 0 and self.mode == 'text':
                evs.append(('text', b[:i]))
            b = b[i:]
            # b starts with STX: need the complete header
            body = b[1:]
            if body.startswith('verbatim:'):
                self.mode = 'text'; b = body[len('verbatim:'):]
                # nsp emits "\002verbatim: " : drop one separating space
                if b.startswith(' '): b = b[1:]
                continue
            if body.startswith('channel:'):
                j = body.find(ETX)
                if j < 0: break
                name = body[len('channel:'):j]
                k = body.find(ETX, j + 1)
                if k < 0: break
                evs.append((name, body[j + 1:k]))
                b = body[k + 1:]
                continue
            j = body.find(ETX)
            if j < 0: break
            head = body[:j]
            if head.startswith('latex:'):
                evs.append(('latex', head[len('latex:'):]))
            b = body[j + 1:]
        self.buf = b
        return evs


class NspKernel(Kernel):
    implementation = 'nsp'
    implementation_version = __version__
    language_info = {
        'name': 'nsp',
        'mimetype': 'text/x-nsp',
        'file_extension': '.sce',
        'codemirror_mode': 'octave',
        'pygments_lexer': 'octave',
    }
    banner = 'nsp kernel'

    def __init__(self, **kw):
        super().__init__(**kw)
        self.tmp = tempfile.mkdtemp(prefix='nspkernel')
        self.figs = {}          # figure id -> md5 of the last exported png
        self.startup_error = None
        self.nsp = None
        try:
            self.nsp = NspProcess()
            self._wait_prompt()
            self._define_export()
        except Exception as e:       # reported in the first cell
            self.startup_error = str(e)
            if self.nsp is not None: self.nsp.kill()

    # -- helpers -----------------------------------------------------------
    def _wait_prompt(self):
        t0 = time.time()
        while time.time() - t0 < 60:
            for k, v in self.nsp.events(1):
                if k == 'prompt': return
                if k == 'eof': raise RuntimeError('nsp exited at startup')
        raise RuntimeError('nsp did not give a prompt after 60 s')

    def _run_line(self, line, timeout=None):
        """send one line to nsp and wait for its status and the next prompt.
        Returns None if nothing came back before timeout (seconds)."""
        self.nsp.send(line)
        status, got_prompt = None, False
        t0 = time.time()
        while not (status and got_prompt):
            if timeout and time.time() - t0 > timeout:
                return None
            for k, v in self.nsp.events(0.5):
                if k == 'status': status = v
                elif k == 'prompt': got_prompt = True
                elif k == 'eof': return 'error'
        return status

    def _define_export(self):
        f = os.path.join(self.tmp, 'export.sce')
        with open(f, 'w') as fd:
            fd.write('function nspk_export_figs(dir)\n'
                     '  for i=winsid(), xs2png(i,sprintf("%s/fig%d.png",dir,i)); end\n'
                     'endfunction\n')
        if self._run_line('exec("%s");' % f, timeout=20) is None:
            raise RuntimeError(
                'this nsp does not support the kernel protocol (no status '
                'after an instruction in "nsp -nw -texmacs" mode): '
                'a more recent version of nsp is needed')

    def _send_figures(self):
        """export the open figures in png and send the new or modified ones."""
        d = os.path.join(self.tmp, 'figs')
        shutil.rmtree(d, ignore_errors=True); os.makedirs(d)
        self._run_line('nspk_export_figs("%s");' % d)
        seen = {}
        for fn in sorted(glob.glob(os.path.join(d, 'fig*.png'))):
            num = int(os.path.basename(fn)[3:-4])
            data = open(fn, 'rb').read()
            seen[num] = hashlib.md5(data).hexdigest()
            if self.figs.get(num) != seen[num]:
                self.send_response(self.iopub_socket, 'display_data', {
                    'data': {'image/png': base64.b64encode(data).decode(),
                             'text/plain': '<nsp figure %d>' % num},
                    'metadata': {}})
        self.figs = seen

    def _stream(self, name, text):
        text = ANSI.sub('', text)
        if text:
            self.send_response(self.iopub_socket, 'stream',
                               {'name': name, 'text': text})

    # -- kernel API --------------------------------------------------------
    def do_execute(self, code, silent, store_history=True,
                   user_expressions=None, allow_stdin=False, **kw):
        if self.startup_error:
            if not silent:
                self.send_response(self.iopub_socket, 'error', {
                    'ename': 'NspStartupError', 'evalue': self.startup_error,
                    'traceback': ['nsp kernel: ' + self.startup_error]})
            return {'status': 'error', 'execution_count': self.execution_count,
                    'ename': 'NspStartupError', 'evalue': self.startup_error,
                    'traceback': ['nsp kernel: ' + self.startup_error]}
        if self.nsp.p.poll() is not None:
            self.nsp.kill()
            self.nsp = NspProcess(); self._wait_prompt(); self._define_export()
            self.figs = {}
        if self.nsp.notice:
            self._stream('stderr', self.nsp.notice + '\n')
            self.nsp.notice = None
        fname = os.path.join(self.tmp, 'cell.sce')
        with open(fname, 'w') as f:
            f.write(code + '\n')
        self.nsp.send('exec("%s",display=%%t);' % fname)
        status, err, got_prompt = None, [], False
        while not (status and got_prompt):
            try:
                evs = self.nsp.events(0.5)
            except KeyboardInterrupt:
                self.nsp.interrupt(); continue
            for k, v in evs:
                if k == 'text' and not silent: self._stream('stdout', v)
                elif k == 'stderr' and not silent: self._stream('stderr', v)
                elif k == 'latex' and not silent:
                    self.send_response(self.iopub_socket, 'display_data',
                        {'data': {'text/latex': '$$' + v + '$$'}, 'metadata': {}})
                elif k == 'error': err.append(ANSI.sub('', v))
                elif k == 'status': status = v
                elif k == 'prompt': got_prompt = True
                elif k == 'eof':
                    status = status or 'error'; got_prompt = True
                    err.append('nsp process died')
        if not silent:
            self._send_figures()
        if status == 'ok':
            return {'status': 'ok', 'execution_count': self.execution_count,
                    'payload': [], 'user_expressions': {}}
        text = self._clean_error(''.join(err)) or status
        ename = 'Interrupted' if status == 'interrupted' else 'NspError'
        evalue = next((l.strip() for l in text.split('\n') if l.strip()), status)
        if not silent:
            self.send_response(self.iopub_socket, 'error',
                {'ename': ename, 'evalue': evalue, 'traceback': text.split('\n')})
        return {'status': 'error', 'execution_count': self.execution_count,
                'ename': ename, 'evalue': evalue, 'traceback': text.split('\n')}

    def _clean_error(self, text):
        """remove the references to the temporary cell file."""
        lines = []
        for l in text.rstrip('\n').split('\n'):
            if l.startswith('\t-error->exec(') and self.tmp in l:
                continue
            lines.append(l.replace(' of file ' + os.path.join(self.tmp, 'cell.sce'),
                                   ' of the cell'))
        return '\n'.join(lines)

    def do_interrupt(self):
        self.nsp.interrupt()

    def do_shutdown(self, restart):
        if self.nsp is not None:
            self.nsp.send('quit')
            self.nsp.kill()
        shutil.rmtree(self.tmp, ignore_errors=True)
        return {'status': 'ok', 'restart': restart}
