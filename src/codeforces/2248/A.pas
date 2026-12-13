program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci: int8;
	ch: char;
	a, b: boolean;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(s);

		a := false;
		b := false;

		for ch in s do
			case ch of

				'0': if a then
					write('0')
				else
					a := true;

				'1': if b then
					write('1')
				else
					b := true;

			end;

		writeln;

	end;
end.
