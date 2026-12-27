program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	h, w, i, j: int32;
	a: array of array of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(h, w);

	setlength(a, h);
	for i := 0 to h-1 do begin
		setlength(a[i], w);
		for j := 0 to w-1 do read(a[i, j]);
		readln;
	end;

	for j := 0 to w-1 do begin
		for i := 0 to h-2 do write(a[i, j], ' ');
		writeln(a[h-1, j]);
	end;
end.
