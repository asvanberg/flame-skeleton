// Used by nodemon to compile the sources
import { spawn } from 'cross-spawn';

spawn.sync("spago", ["build"], {stdio: "inherit"});
