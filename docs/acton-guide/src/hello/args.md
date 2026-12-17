# Program Arguments

Program arguments are available as `env.argv`. The first element is the executable's path, and the second is the first program argument. With `acton run` or `runacton`, the executable is in a private temporary directory.

We can rewrite our program to print a user supplied name to greet rather than the world.

Source:
```python
actor main(env):
    action def __startup__():
        print("Hello " + env.argv[1] + "!")
        env.exit(0)
```

Compile and run with an argument:
```sh
acton run hello.act Johan
```

Output:
```sh
Hello Johan!
```

Put compiler options before the source file, for example `acton run --fast hello.act Johan`. Arguments after the source file are passed unchanged to the program. Quote arguments containing spaces: `acton run hello.act "Johan Nordlander"`.

With a [shebang](shebang.md), use `./hello.act Johan` or `./hello Johan` if the source is extensionless.
