program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, j, a, b, p, q, r, s: int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, a, b);
	readln(p, q, r, s);

	for i := p to q do begin
		for j := r to s do
			if i+j = a+b then
				write('#')
			else if i-j = a-b then
				write('#')
			else
				write('.');
		writeln;
	end;
end.
