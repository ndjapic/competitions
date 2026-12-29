program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	h, w, i, j, a: int32;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(h, w);
	setlength(s, w);

	for i := 1 to h do begin
		for j := 1 to w do begin
			read(a);
			if a = 0 then
				s[j] := '.'
			else
				s[j] := chr(64 + a);
		end;
		writeln(s);
	end;
end.
