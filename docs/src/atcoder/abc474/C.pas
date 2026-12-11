program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	n, q, i, j, a: int32;
	p: array [1 .. 2*NN] of int32;
	pos: array [1 .. NN] of int32;
	seen: array [1 .. 2*NN] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, q);

	for a := 1 to n+q do seen[a] := false;

	for i := 1 to n do begin
		read(a);
		p[i] := a;
		pos[a] := i;
		seen[a] := true;
	end;
	readln;

	for j := 1 to q do begin
		readln(a);
		seen[pos[a]] := false;
		p[n+j] := a;
		pos[a] := n+j;
		seen[pos[a]] := true;
	end;

	j := 1;
	for i := 1 to n do begin
		while not seen[j] do inc(j);
		write(p[j]);
		if i < n then write(' ');
		inc(j);
	end;
	writeln;
end.
